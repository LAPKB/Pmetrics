# Checks that a data set agrees with a model before it reaches the backend.
#
# The backend resolves dose routes, outputs and covariates by label. When the
# data and the model disagree it fails with a raw panic that names internal
# indices, so `PM_model$fit()` and `PM_model$sim()` run these checks first.
# The model side comes from the compiled DSL metadata, so the same checks work
# for ODE, analytical and `from_dsl` models.

.pm_model_info_cache <- new.env(parent = emptyenv())

# Metadata (routes, route kinds, outputs, covariates, parameters) of a model,
# read from its rendered DSL. Cached by DSL text and solver.
pm_model_info <- function(model) {
  if (is.null(model$dsl)) model$compile(quiet = TRUE)
  solver <- model$model_list$solver
  key <- rlang::hash(list(model$dsl, solver))
  info <- .pm_model_info_cache[[key]]
  if (is.null(info)) {
    info <- model_metadata(model$dsl, solver)
    assign(key, info, envir = .pm_model_info_cache)
  }
  info
}

# Escape braces so a value can be pasted into a cli format string.
pm_cli_escape <- function(x) gsub("([{}])", "\\1\\1", as.character(x))

pm_cli_labels <- function(x) {
  paste(paste0("`", pm_cli_escape(x), "`"), collapse = ", ")
}

# Problems with the INPUT/OUTEQ columns of `data` (standard data) for `model`.
# Returns a character vector of cli-formatted messages; empty if none.
pm_data_route_problems <- function(model, data, info = pm_model_info(model)) {
  msg <- character(0)
  data <- as.data.frame(data)
  r_model <- !isTRUE(model$model_list$from_dsl)
  blank <- function(x) is.na(x) | trimws(as.character(x)) %in% c("", ".")

  dose_rows <- data$evid %in% c(1, 4)
  obs_rows <- data$evid %in% 0

  # rows the backend cannot place at all
  no_input <- dose_rows & blank(data$input)
  if (any(no_input)) {
    msg <- c(msg, paste0(
      "Dose rows without an {.code INPUT} value (subject(s) ",
      pm_cli_labels(unique(data$id[no_input])), ")."
    ))
  }
  no_outeq <- obs_rows & blank(data$outeq)
  if (any(no_outeq)) {
    msg <- c(msg, paste0(
      "Observation rows without an {.code OUTEQ} value (subject(s) ",
      pm_cli_labels(unique(data$id[no_outeq])), ")."
    ))
  }

  # dose routes and their kinds
  model_routes <- pm_input_label(info$routes)
  model_kinds <- info$route_kinds
  dur <- suppressWarnings(as.numeric(data$dur))
  for (kind in c("bolus", "infusion")) {
    is_kind <- if (kind == "bolus") !is.na(dur) & dur == 0 else !is.na(dur) & dur > 0
    rows <- dose_rows & !blank(data$input) & is_kind
    if (!any(rows)) next
    data_labels <- unique(as.character(data$input[rows]))
    # a route declared without a kind accepts both bolus and infusion doses
    have <- model_routes[is.na(model_kinds) | model_kinds %in% c(kind, "")]
    missing <- data_labels[!pm_input_label(data_labels) %in% have]
    if (length(missing) == 0) next

    Kind <- if (kind == "bolus") "Bolus" else "Infusion"
    hint <- if (!r_model) {
      ""
    } else if (kind == "bolus") {
      " Use {.code b[j]} or {.code bolus[j]}, for example, to represent bolus inputs in the equations."
    } else {
      " Use {.code r[j]} or {.code rateiv[j]}, for example, to represent infusion inputs in the equations."
    }
    where <- if (r_model) "the model equations" else "the model"
    msg <- c(msg, paste0(
      Kind, " input(s) ", pm_cli_labels(missing), " ",
      if (length(missing) == 1) "is" else "are",
      " missing from ", where, ".", hint
    ))
    # explain the likely cause for each missing label
    for (lab in missing) {
      norm <- pm_input_label(lab)
      if (norm %in% model_routes) {
        other <- unique(model_kinds[model_routes == norm])
        msg <- c(msg, paste0(
          "Input ", pm_cli_labels(lab), " is declared in the model only as ",
          paste(other, collapse = "/"), ", but the data give ",
          if (kind == "bolus") "bolus doses ({.code DUR} = 0)" else "infusions ({.code DUR} > 0)",
          "."
        ))
      } else {
        case_match <- unique(info$routes[tolower(model_routes) == tolower(norm)])
        if (length(case_match) > 0) {
          msg <- c(msg, paste0(
            "Input labels are case-sensitive: the data use ", pm_cli_labels(lab),
            " but the model declares ", pm_cli_labels(case_match), "."
          ))
        }
      }
    }
  }

  # output labels
  obs_labels <- unique(as.character(data$outeq[obs_rows & !blank(data$outeq)]))
  model_outputs <- pm_output_label(info$outputs)
  unknown <- obs_labels[!pm_output_label(obs_labels) %in% model_outputs]
  if (length(unknown) > 0) {
    msg <- c(msg, paste0(
      "Output(s) ", pm_cli_labels(unknown), " in the data ",
      if (length(unknown) == 1) "is" else "are",
      " not defined by the model (model outputs: ", pm_cli_labels(info$outputs), ")."
    ))
    for (lab in unknown) {
      case_match <- unique(info$outputs[tolower(model_outputs) == tolower(pm_output_label(lab))])
      if (length(case_match) > 0) {
        msg <- c(msg, paste0(
          "Output labels are case-sensitive: the data use ", pm_cli_labels(lab),
          " but the model declares ", pm_cli_labels(case_match), "."
        ))
      }
    }
  }

  msg
}

# Problems with model covariates for `data` (standard data or PM_data).
# The backend reads data covariate columns in lower case, so a model
# covariate that is not lower case can never be bound.
pm_data_covariate_problems <- function(model, data, info = pm_model_info(model)) {
  msg <- character(0)
  model_cov <- as.character(info$covariates)
  if (length(model_cov) == 0) {
    return(msg)
  }
  not_lower <- model_cov[model_cov != tolower(model_cov)]
  if (length(not_lower) > 0) {
    msg <- c(msg, paste0(
      "Model covariate(s) ", pm_cli_labels(not_lower),
      " must be written in lower case: data covariate columns are matched in lower case,",
      " so ", if (length(not_lower) == 1) "this covariate" else "these covariates",
      " would never be set. Rename to ", pm_cli_labels(tolower(not_lower)), " in the model."
    ))
  }
  data_cov <- getCov(data)$covnames
  data_cov <- tolower(sub("!$", "", data_cov[!is.na(data_cov)]))
  missing_cov <- model_cov[!tolower(model_cov) %in% data_cov]
  if (length(missing_cov) > 0) {
    msg <- c(msg, paste0(
      pm_cli_labels(missing_cov), " ",
      if (length(missing_cov) == 1) "is" else "are", " missing from the data."
    ))
  }
  msg
}

# Reorder the columns of a named parameter matrix to the model's parameter
# order. Unnamed matrices are returned unchanged (positional).
pm_order_theta <- function(theta, model) {
  cn <- colnames(theta)
  if (is.null(cn) || all(is.na(cn) | cn == "")) {
    return(theta)
  }
  par_names <- names(model$model_list$pri)
  if (is.null(par_names)) par_names <- model$model_list$parameters
  idx <- match(cn, par_names)
  # case-insensitive fallback, only where it is unambiguous
  lower_pars <- tolower(par_names)
  for (i in which(is.na(idx))) {
    hit <- which(lower_pars == tolower(cn[i]))
    if (length(hit) == 1 && !hit %in% idx) idx[i] <- hit
  }
  if (anyNA(idx) || anyDuplicated(idx) || length(idx) != length(par_names)) {
    unknown <- cn[is.na(idx)]
    cli::cli_abort(c(
      "x" = "Parameter column names do not match the model parameters.",
      if (length(unknown) > 0) c("i" = "Unknown: {.val {unknown}}."),
      "i" = "Model parameters: {.val {par_names}}."
    ))
  }
  out <- theta[, order(idx), drop = FALSE]
  colnames(out) <- par_names
  out
}

# Largest gap, over subjects, between the end of the last dose (including
# ADDL repeats and infusion duration) and the last observation. Used so the
# backend's idelta grid (last dose + tad) reaches the last observation.
pm_tad_to_last_obs <- function(data) {
  data <- as.data.frame(data)
  if (nrow(data) == 0) {
    return(0)
  }
  num <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x[is.na(x)] <- 0
    x
  }
  time <- num(data$time)
  dose_end <- time + pmax(num(data$addl), 0) * num(data$ii) + num(data$dur)
  is_dose <- data$evid %in% c(1, 4)
  is_obs <- data$evid %in% 0
  gaps <- vapply(split(seq_len(nrow(data)), data$id), function(rows) {
    d <- rows[is_dose[rows]]
    o <- rows[is_obs[rows]]
    if (length(d) == 0 || length(o) == 0) {
      return(0)
    }
    max(time[o]) - max(dose_end[d])
  }, numeric(1))
  max(0, gaps)
}
