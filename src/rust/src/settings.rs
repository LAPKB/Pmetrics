use anyhow::{anyhow, bail, Context, Result as AnyResult};
use extendr_api::{Conversions, List, Robj};
use pmcore::prelude::*;
use std::collections::HashMap;

/// The parsed configuration required to run a non-parametric fit.
///
/// This replaces the old `pmcore::Settings` type. The new PMcore API composes a
/// fit from independent pieces (prior, error models, algorithm) instead of a
/// single settings object, and output-related options (`idelta`, `tad`, output
/// directory) are supplied directly to [`NonParametricResult::write_outputs`].
pub(crate) struct RunConfig {
    /// The prior distribution (support points) that seeds the algorithm. It also
    /// carries the parameter space, so no separate parameter declaration is needed.
    pub prior: Theta,
    /// The assay error models, one per output equation.
    pub error_models: AssayErrorModels,
    /// The configured algorithm to run.
    pub algorithm: NonParametricAlgorithm,
    /// Interval used to densify the prediction grid when writing outputs.
    pub idelta: f64,
    /// Additional time after the last event to simulate when writing outputs.
    pub tad: f64,
    /// Directory to which output artifacts are written.
    pub output_path: String,
}

/// Helper: get a field from the settings hashmap or return an error.
fn get_field<'a>(map: &'a HashMap<&str, Robj>, key: &str) -> AnyResult<&'a Robj> {
    map.get(key)
        .ok_or_else(|| anyhow!("Missing required setting '{}'", key))
}

/// Helper: get a field as a List or error.
fn get_list(map: &HashMap<&str, Robj>, key: &str) -> AnyResult<List> {
    get_field(map, key)?
        .as_list()
        .ok_or_else(|| anyhow!("Setting '{}' is not a list", key))
}

/// Helper: get a field as a string or error.
fn get_str(map: &HashMap<&str, Robj>, key: &str) -> AnyResult<String> {
    get_field(map, key)?
        .as_str()
        .ok_or_else(|| anyhow!("Setting '{}' is not a string", key))
        .map(|s| s.to_string())
}

/// Helper: coerce a length-1 R numeric to f64, accepting doubles *and* integers.
///
/// `Robj::as_real` returns `None` for an integer vector, so reading a setting
/// with it alone makes an ordinary R literal such as `2L` look absent.
fn as_scalar_f64(value: &Robj) -> Option<f64> {
    value
        .as_real()
        .or_else(|| value.as_integer().map(f64::from))
}

/// Helper: coerce an R numeric vector to `Vec<f64>`, accepting doubles and integers.
fn as_f64_vec(value: &Robj) -> Option<Vec<f64>> {
    value.as_real_vector().or_else(|| {
        value
            .as_integer_vector()
            .map(|values| values.into_iter().map(f64::from).collect())
    })
}

/// Helper: get a field as a real (f64), with an optional default if it cannot be coerced.
fn get_real_or(map: &HashMap<&str, Robj>, key: &str, default: f64) -> AnyResult<f64> {
    Ok(as_scalar_f64(get_field(map, key)?).unwrap_or(default))
}

/// Whether the fit should show its progress bar and INFO/WARN logs. The
/// optional `progress` setting is `FALSE` when R's `fit(quiet = TRUE)`.
pub(crate) fn show_progress(map: &HashMap<&str, Robj>) -> bool {
    map.get("progress")
        .and_then(|value| value.as_bool())
        .unwrap_or(true)
}

/// The same flag read straight from the settings list passed in from R.
pub(crate) fn show_progress_list(settings: &List) -> bool {
    HashMap::<&str, Robj>::try_from(settings)
        .map(|map| show_progress(&map))
        .unwrap_or(true)
}

pub(crate) fn settings(
    settings: List,
    params: &[String],
    outputs: &[String],
    output_path: &str,
) -> Result<RunConfig> {
    let settings: HashMap<&str, Robj> = HashMap::try_from(&settings)
        .map_err(|e| anyhow!("Failed to convert settings list to map: {}", e))?;

    let ranges = get_list(&settings, "ranges")?;
    let ranges = robj_to_hashmap(ranges)?;
    let parameters = parse_parameters(ranges, params)?;

    let max_cycles = get_real_or(&settings, "max_cycles", 100.0)? as usize;
    let ind_points = get_real_or(&settings, "points", 2028.0)? as usize;
    let seed = get_real_or(&settings, "seed", 22.0)? as usize;

    let progress = show_progress(&settings);

    let algorithm = get_str(&settings, "algorithm")?;
    let algorithm: NonParametricAlgorithm = match algorithm.to_lowercase().as_str() {
        "npag" => NpagConfig::new()
            .max_cycles(max_cycles)
            .progress(progress)
            .into(),
        "npod" => NpodConfig::new()
            .max_cycles(max_cycles)
            .progress(progress)
            .into(),
        // Posterior probabilities are computed by a single-pass Bayesian
        // reweighting of the (fixed) prior support points, which is exactly what
        // the NPMAP algorithm does.
        "postprob" | "npmap" => NpmapConfig::new().into(),
        _ => return Err(anyhow!("Algorithm {} not supported", algorithm)),
    };

    let error_models_raw = get_list(&settings, "error_models")?;
    // Each error model names the output equation (`outeq`) it applies to, using
    // the same label the model declares in its `outputs` list.
    let mut ems = AssayErrorModels::new();

    for (i, (_, em)) in error_models_raw.iter().enumerate() {
        let em_list = em
            .as_list()
            .ok_or_else(|| anyhow!("error_models[{}] is not a list", i + 1))?;
        let em: HashMap<&str, Robj> = HashMap::try_from(&em_list)
            .map_err(|e| anyhow!("Failed to parse error_models[{}]: {}", i + 1, e))?;

        // A present-but-unreadable label must fail loudly, because silently
        // falling back to positional order misbinds the models.
        let label = get_field(&em, "outeq")?
            .as_str()
            .ok_or_else(|| {
                anyhow!(
                    "error_models[{}].outeq must be a single output label, got a value \
                     that is not a length-1 string",
                    i + 1
                )
            })?
            .to_string();
        let outeq = outputs
            .iter()
            .position(|output| output.eq_ignore_ascii_case(&label))
            .ok_or_else(|| {
                anyhow!(
                    "error_models[{}].outeq is '{}', but the model declares outputs {:?}",
                    i + 1,
                    label,
                    outputs
                )
            })?;

        let gamlam = as_scalar_f64(get_field(&em, "initial")?).ok_or_else(|| {
            anyhow!(
                "error_models for outeq {} initial is not a single number",
                label
            )
        })?;
        let type_vec = get_field(&em, "type")?.as_string_vector().ok_or_else(|| {
            anyhow!(
                "error_models for outeq {} type is not a character vector",
                label
            )
        })?;
        let err_type = type_vec
            .first()
            .ok_or_else(|| anyhow!("error_models for outeq {} type is empty", label))?;
        let fixed = get_field(&em, "fixed")?
            .as_logical()
            .ok_or_else(|| anyhow!("error_models for outeq {} fixed is not logical", label))?;
        let coeff = as_f64_vec(get_field(&em, "coeff")?).ok_or_else(|| {
            anyhow!(
                "error_models for outeq {} coeff is not a numeric vector",
                label
            )
        })?;
        if coeff.len() < 4 {
            bail!(
                "error_models for outeq {} coeff must have at least 4 values, got {}",
                label,
                coeff.len()
            );
        }

        let poly = ErrorPoly::new(coeff[0], coeff[1], coeff[2], coeff[3]);
        let model = match err_type.as_str() {
            "additive" => {
                if fixed.to_bool() {
                    AssayErrorModel::additive_fixed(poly, gamlam)
                } else {
                    AssayErrorModel::additive(poly, gamlam)
                }
            }
            "proportional" => {
                if fixed.to_bool() {
                    AssayErrorModel::proportional_fixed(poly, gamlam)
                } else {
                    AssayErrorModel::proportional(poly, gamlam)
                }
            }
            err => bail!("Invalid Error type: {}", err),
        };
        // Add by dense output slot rather than by label: a label-keyed model is kept
        // unbound by pharmsol, which leaves the collection pmcore iterates over empty,
        // so gamma/lambda is never optimized nor written to cycles.csv.
        ems = ems.add(outeq, model)?;
    }

    // Slots are only allocated up to the highest `outeq` seen, so a missing
    // trailing error model would otherwise leave outputs silently unmodelled.
    if ems.len() != outputs.len() {
        bail!(
            "the model declares {} output equation{}, but error models cover only {}; \
             each output equation needs exactly one error model",
            outputs.len(),
            if outputs.len() == 1 { "" } else { "s" },
            ems.len()
        );
    }

    let prior = get_str(&settings, "prior")?;
    let prior = match prior.as_str() {
        "sobol" => Theta::sobol_with_seed(&parameters, ind_points, seed)
            .context("Failed to build Sobol prior")?,
        "prior.csv" => {
            let (theta, _weights) = Theta::from_file("prior.csv", &parameters)
                .context("Failed to read prior from prior.csv")?;
            theta
        }
        _ => return Err(anyhow!("Prior {} not supported", prior)),
    };

    let idelta = get_real_or(&settings, "idelta", 0.01)?;
    let tad = get_real_or(&settings, "tad", 0.0)?;

    Ok(RunConfig {
        prior,
        error_models: ems,
        algorithm,
        idelta,
        tad,
        output_path: output_path.to_string(),
    })
}

fn robj_to_hashmap(list: List) -> AnyResult<HashMap<String, (f64, f64)>> {
    let mut map: HashMap<String, (f64, f64)> = HashMap::new();
    for (name, value) in list.iter() {
        let ranges = value
            .as_real_slice()
            .ok_or_else(|| anyhow!("Range for parameter '{}' is not numeric", name))?;
        if ranges.len() < 2 {
            bail!(
                "Range for parameter '{}' must have at least 2 values, got {}",
                name,
                ranges.len()
            );
        }
        map.insert(name.to_owned(), (ranges[0], ranges[1]));
    }
    Ok(map)
}

fn parse_parameters(
    ranges: HashMap<String, (f64, f64)>,
    params: &[String],
) -> Result<ParameterSpace<BoundedParameter>> {
    let mut parameters = ParameterSpace::bounded();
    for param in params.iter() {
        let (min, max) = match ranges.get(param) {
            Some(range) => range,
            None => {
                return Err(anyhow::anyhow!(
                    "Parameter {} not found in ranges {:?}",
                    param,
                    &ranges
                ));
            }
        };
        parameters = parameters.add(param.to_string(), *min, *max);
    }

    Ok(parameters)
}
