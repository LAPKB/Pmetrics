# make new map() method that calls fit with algorithm = "POSTPROB" and other modifications as noted in fit()
# add map() to PM_result also, which call the method on the PM_model object

# Use menu item Code -> Jump To... for rapid navigation
# Keyboard Option+Command+O (Mac) or Alt+O (Windows) to fold all

# R6 ----------------------------------------------------------------------


#' @title
#' Defines the PM_model class
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' PM_model objects contain the variables, covariates, equations and
#' error models necessary to run a population analysis.
#'
#' @details
#' PM_model objects are one of two fundamental objects in Pmetrics, along with
#' [PM_data()] objects. Defining a PM_model allows for fitting it to the data
#' via the `$fit()` method to conduct a
#' population analysis, i.e. estimating the probability distribution of model equation
#' paramter values in the population. The PM_model object is created using the
#' a model building app (coming soon), by defining a list
#' directly in R, or by reading a model text file. When reading a model text file,
#' the list code is generated and copied to the clipboard for pasting in to scripts.
#' Model files will be deprecated in future versions of Pmetrics.
#'
#' Use `PM_model$from_dsl()` to create a model directly from pharmsol DSL text.
#' The DSL defines the model structure. The `pri` and `err` arguments provide
#' the Pmetrics parameter ranges and error models.
#'
#' @section Create a model from DSL:
#' ```
#' PM_model$from_dsl(
#'   dsl,
#'   pri,
#'   err,
#'   solver = NULL,
#'   quiet = FALSE
#' )
#' ```
#'
#' `dsl` is one character string containing the model source. Route and output
#' labels declared in the DSL are the labels Pmetrics expects in the data's
#' `INPUT` and `OUTEQ` columns, matched by exact name. A numeric identifier is
#' a plain label, so `INPUT = 1` matches a route declared as `1` and
#' `OUTEQ = cp` matches an output declared as `cp`.
#'
#' **Some notes on the example at the end of this help page:**
#'
#' * It's a complete example of a three compartment model with delayed absorption.
#' * We show the method of defining the model first and embedding the `PM_model$new()` within
#' a `dontrun` block to avoid automatic compilation.
#' * Since this model can also be solved analytically with algebra, we could have used
#'  `eqn = function(){three_comp_bolus}`.
#' @examples
#'
#' mod_list <- list(
#'   pri = list(
#'     CL = ab(10, 200),
#'     V0 = ab(0, 100),
#'     ka = ab(0, 3),
#'     k23 = ab(0, 5),
#'     k32 = ab(0, 5),
#'     lag1 = ab(0, 2)
#'   ),
#'   cov = list(
#'     wt = interp()
#'   ),
#'   sec = function() {
#'     V <- V0 * (wt / 70)
#'     ke <- CL / V # define here to make eqn simpler
#'   },
#'   eqn = function() {
#'     dx[1] <- b[1] - ka * x[1]
#'     dx[2] <- rateiv[1] + ka * x[1] - (ke + k23) * x[2] + k32 * x[3]
#'     dx[3] <- k23 * x[2] - k32 * x[3]
#'     dx[4] <- x[1] / V
#'   },
#'   lag = function() {
#'     lag[1] <- lag1
#'   },
#'   out = function() {
#'     y[1] <- x[1] / V
#'     y[2] <- x[4] # AUC, not fitted to any data
#'   },
#'   err = list(
#'     proportional(2, c(0.1, 0.15, 0, 0)), # applies to y[1]
#'     additive(1, c(0, 0, 0, 0), fixed = TRUE, outeq = 2) # y[2] needs one too
#'   )
#' )
#'
#' \dontrun{
#' mod <- PM_model$new(mod_list)
#' }
#'
#' @export
PM_model <- R6::R6Class(
  "PM_model",
  public = list(
    #' @field model_list A list containing the model components built by translating
    #' the original arguments into Rust
    model_list = NULL,
    #' @field arg_list A list containing the original arguments passed to the model
    arg_list = NULL,
    #' @field binary_path Deprecated. Retained as `NULL` for backward compatibility;
    #' models are no longer compiled to a binary. See the `dsl` field.
    binary_path = NULL,
    #' @field dsl The model definition rendered as pharmsol DSL source, used by the
    #' Rust backend to JIT-compile the model at run time.
    dsl = NULL,
    #' @description
    #' This is the method to create a new `PM_model` object.
    #'
    #' The first argument allows creation of a model from a variety of pre-existing
    #' sources, and if used, all the subsequent arguments will be ignored. If a model
    #' is defined on the fly, the arguments form the building blocks. Blocks are of two types:
    #'
    #' * **Lists** define *primary parameters*, *covariates*,
    #' and *error models*. These
    #' portions of the model have specific and defined creator functions and no additional
    #' R code is permissible. They take this form:
    #'     ```
    #'     block_name = list(
    #'       var1 = creator(),
    #'       var2 = creator()
    #'     )
    #'     ```
    #'     Note the comma separating the creator functions, "`c(`" to open the vector and "`)`" to close the vector.
    #'     Names are case-insensitive and are converted to lowercase for Rust.
    #'     Input and output labels (see `eqn` and `out`) are the exception: they
    #'     keep their case, because they must match the data exactly.
    #' * **Functions** define the other parts of the model, including *secondary (global)
    #' equations*, *model equations* (e.g. ODEs), *lag time*, *bioavailability*, *initial conditions*,
    #' and *outputs*. These parts of the model are defined as R functions without arguments,
    #' but whose body contains any permissible R code.
    #'     ```
    #'     block_name = function() {
    #'
    #'      # any valid R code
    #'      # can use primary or secondary parameters and covariates
    #'      # lines are not separated by commas
    #'
    #'     }
    #'     ```
    #'     Note the absence of arguments between the "`()`", the opening curly brace "`{`" to start
    #'     the function body and the closing curly brace "`}`" to end the body.
    #'     Again, all R code will be converted to lowercase prior to translation into Rust,
    #'     except input and output labels such as `CP` in `y[CP]`, which keep their case.
    #'
    #' **Important:** All models must have `pri`, `eqn`, `out`, and `err` blocks.
    #'
    #' @param x An optional argument, but if specified, all the subsequent
    #' arguments will be ignored. `x` creates a `PM_model` from
    #' existing appropriate input, which can be one of the following:
    #'
    #' * Quoted name of a model text file in the
    #' working directory which will be read and passed to Rust engine. **Note:** Model
    #' text files are being deprecated in future versions of Pmetrics.
    #'
    #' * List that defines the model directly in R. This will be in the same format as if
    #' all the subsequent arguments were used. For example:
    #'     ```
    #'     mod_list <- list(
    #'      pri = list(...),
    #'      eqn = function(){...},
    #'      out = function(){...},
    #'      err = c(...)
    #'     )
    #'     mod <- PM_model$new(mod_list)
    #'     ```
    #' * `PM_model` object, which will simply rebuild it, e.g. carrying on the
    #' prior example: `PM_model$new(mod)`
    #'
    #' See the user manual [PM_manual()] for more help on directly defining models in R.
    #' @param pri The first of the arguments used if `x` is not specified. This is
    #' a named list of primary parameters, which are the model parameters that
    #' are estimated in the population analysis. They are specified
    #' by one of two creator functions: [ab()] or [msd()]. For example,
    #' ```
    #' pri = list(
    #'   Ke = ab(0, 5),
    #'   V = msd(100, 10)
    #' )
    #' ```
    #' The [ab()] creator specifies the
    #' initial range `[a, b]` of the parameter, while the [msd()] creator specifies
    #' the initial mean and standard deviation of the parameter.
    #' @param cov A list whose names are some or all of the covariates in the data file.
    #' Unlike prior versions of Pmetrics, as of 3.0.0, they do not have to be listed in the same order
    #' as in the data file, and they do not need to be all present.
    #' **Only those covariates you wish to use in model equations or analyze for relationships to model parameters need to be declared here.**
    #' Values for each element in the covariate vector are the [interp()] creator function to declare
    #' how each covariate is interpolated between entries in the data. The default argument
    #' for [interp()] is "lm" which means that values will be linearly interpolated
    #' between entries, like the R linear model function [stats::lm()]. The alternative is "none",
    #' which holds the covariate value the same as the previous entry until it changes,
    #' i.e., a carry-forward strategy.
    #'
    #' For example:
    #' ```
    #' cov = list(
    #'   wt = interp(), # will be linear by default
    #'   visit = interp("none")
    #' )
    #' ```
    #' Note that `wt = interp()` is equivalent to `wt = interp("lm")`, since "lm" is the default.
    #' @param sec A function defining the secondary (global) equations in the model. Values
    #' are not estimated for these equations but they are available to every other block in the model.
    #' For example:
    #' ```
    #' sec = function() {
    #'   V = V0 * (wt/70)
    #' }
    #' ```
    #' Note that the function
    #' must be defined with no arguments between the parentheses,
    #' and the body **must be in R syntax**. Any number of lines and R code, e.g.
    #' `if` - `else` statements, etc. are permissible.
    #' @param eqn A function defining the model equations. The function must have no arguments.
    #' The body of the function may contain three kinds of equations, written in R syntax.
    #'
    #' * **Implicit equations** referenced by calling the name of a Pmetrics model library object
    #' detailed in [model_lib()]. The Pmetrics model library contains a number of template models
    #' solved analytically (algebraically) and may include user-defined models. For example, to use
    #' a two-compartment model with intavenous input:
    #'     ```
    #'     eqn = function(){
    #'      two_comp_iv
    #'     }
    #'     ```
    #'     Required parameters for library models are listed for each model and must be
    #'     included in model blocks exactly as named. For example, in a one-compartment model
    #'     `Ke` is a required parameter. Thus, if `Ke` is a function of a covariate called "crcl",
    #'     here is a code snippet illustrating the inclusion of the required parameter.
    #'     ```
    #'     mod <- PM_model$new(
    #'       pri = list(
    #'         ke0 = ab(0, 5),
    #'         v = ab(0, 100)
    #'       ),
    #'       cov = list(
    #'         crcl = interp()
    #'       ),
    #'       eqn = function(){
    #'         one_comp
    #'         ke = ke0 * crcl # the required parameter, ke, is defined
    #'       },
    #'       ... # more model blocks, including out, err
    #'     )
    #'     ```
    #' * **Explicit equations** are ordinary differential equations that directly define a model.
    #' Use the following notation in equations:
    #'   - `dx[i]` for the change in amount with respect to time (i.e., \eqn{dx/dt}),
    #' where `i` is the compartment label,
    #'   - `x[i]` for the compartment amount. The compartment label `i` is a number
    #' such as `x[2]` or a bare name such as `x[gut]`, and the two can be mixed.
    #' `x[2]` is the compartment labelled `"2"`. A name must not also be a
    #' parameter, covariate or variable. Simulation output reports compartments
    #' by these labels (the `comp` column). Analytical models have numbered
    #' compartments only.
    #'
    #'     For example,
    #'     ```
    #'     eqn = function() {
    #'      dx[gut] = -ka * x[gut] + B[oral]
    #'      dx[central] = ka * x[gut] + R[iv] - ke * x[central]
    #'     }
    #'     ```
    #'   - `rateiv[j]` or `R[j]` for the infusion rate of input `j`, where `j` is
    #' the input label: a number such as `1` or a bare name such as `iv`. It is
    #' matched exactly, including case, against the `input` column of the data,
    #' and a name must not also be a parameter, covariate or variable. An infusion may be a standalone additive term
    #' or one exact product or quotient with a scale, such as `R[1] * iv_scale`
    #' or `R[1] / 2`. The scale is
    #' evaluated continuously in the differential equation.
    #'   - `B[j]` or `bolus[j]` for a bolus input. A bolus may be a standalone
    #' additive term or one exact product or quotient with a scale, such as
    #' `B[1] * v` or `B[1] / v`.
    #' The scale is applied to the bolus dose and does not affect an infusion with
    #' the same input label. For example, `B[oral]` is a bolus given with
    #' `input = oral` in the data.
    #'
    #'     For example,
    #'     ```
    #'     eqn = function() {
    #'      dx[1] = B[1] * fa1 - ka * x[1]
    #'      dx[2] = rateiv[1] * iv_scale + ka * x[1] - ke * x[2]
    #'     }
    #'     ```
    #' * **Expressions** are ordinary R arithmetic. Conditions may appear anywhere,
    #' not only as a whole equation: `2 * if (wt > 70) v1 else v2` and
    #' `if (a > 0) (if (b > 0) 1 else 2) else 3` both work. `ifelse(cond, a, b)`,
    #' `pmin`, `pmax`, and `max`/`min` with any number of arguments are accepted;
    #' `log(x, base)`, `trunc`, `sign` and `round(x, digits)` follow R's rules
    #' (including R's round-half-to-even). Functions R provides but the DSL does
    #' not - such as `pnorm`, `log1p` or `gamma` - are reported when the model is
    #' defined, naming the call and the supported alternatives.
    #' * **Additional equations** in R code can be defined in this block, which are similar to
    #' the `sec` block, but will only be available within the `eqn` block as opposed
    #' to global availability when defined in `sec`. They can be added to either
    #' @param lag A function defining the lag time (delayed absorption) for the bolus input.
    #' The function must have no arguments,
    #' and the equations must be defined
    #' in R syntax The equations must be defined in the form of
    #' `lag[i] = par`, where `lag[i]` is the lag for input label `i` (a number,
    #' or a name such as `lag[oral]`; see `eqn`) and
    #' `par` is the lag parameter used in the `pri` block.
    #'
    #' For example, if
    #' `antacid` is a covariate in the data file, and `lag1` is a primary parameter,
    #' this code could be used to model delayed absorption if an antacid is present.
    #' ```
    #' lag = function() {
    #'   lag[1] = if(antacid == 1) lag1 else 0
    #' }
    #' ```
    #' As for `eqn`, additional equations in R code can be defined in this block,
    #' but will only be available within the `lag` block.
    #' @param fa A function defining the bioavailability (fraction absorbed) equations,
    #' similar to `lag`. The `lag` and `fa` blocks also apply to analytical bolus
    #' models; they are not valid for analytical infusion-only models. Analytical
    #' models have a single dose input, labelled `1`, so only `lag[1]` and `fa[1]`
    #' apply to them.
    #'
    #' Effect functions for combination drug action are also available, anywhere an
    #' expression is allowed. They compute an effect from supplied coefficients and
    #' do not fit those coefficients:
    #'
    #'   - `estimate_effect_2(u, v, alpha, h1, h2)` for two sites, and
    #'   - `estimate_effect_3(a, b, c, alpha12, alpha13, alpha23, alpha123, h1, h2, h3)`
    #' for three.
    #'
    #' `u` and `v` are normalised exposures (concentration divided by the site's
    #' `e50`), `alpha` is the interaction coefficient and `h1`/`h2` are the Hill
    #' exponents. The interaction term is computed internally as
    #' \eqn{w = \alpha \cdot u \cdot v}; the retired six-argument `get_e2(a, b, w, h1,
    #' h2, alpha_s)` call must be rewritten as `estimate_effect_2(a, b, alpha_s, h1,
    #' h2)`. These functions are evaluated at run time, on every derivative or
    #' output evaluation, and cannot be used in the `pri` block.
    #'
    #' Example:
    #' ```
    #' fa = function() {
    #'   fa[1] = if(antacid == 1) fa1 else 1
    #' }
    #' ```
    #' As for `eqn`, additional equations in R code can be defined in this block,
    #' but will only be available within the `fa` block.
    #' @param ini A function defining the initial conditions for a compartment
    #' in the model. Structure is similar to `lag` and `fa`.
    #'
    #' Example:
    #' ```
    #' ini = function() {
    #'   x[2] = init2 * V
    #' }
    #' ```
    #' This sets the initial amount of drug in compartment 2 to the value
    #' of a covariate `init2` multiplied by the volume of the compartment,
    #' `V`, assuming `V` is either a primary parameter or defined in the
    #' `sec` block. Initial conditions are evaluated before the first event of
    #' every occasion, including occasions started by an `EVID = 4` row.
    #'
    #' As for `eqn`, additional equations in R code can be defined in this block,
    #' but will only be available within the `ini` block.
    #' @param out A function defining the output equations, which are the predictions
    #' from the model. The function must have no arguments,
    #' and the equations for predictions must be defined
    #' in R syntax.
    #'
    #' Use the following notation in equations:
    #'
    #' * `y[i]` for the predicted value of output `i`. The label `i` is a number
    #' such as `y[1]` or a bare name such as `y[cp]`, and it matches observations
    #' with `outeq = i` in the data. Labels are matched exactly, including case,
    #' so `y[cp]` does not match `outeq = CP`, and `y[1]` does not match
    #' `outeq = 01`. A name must not also be a parameter, covariate or variable.
    #' Not every output needs observations (see **Note** below).
    #' * `x[j]` for the compartment amount, where `j` is the compartment number.
    #'
    #' As with all function blocks, secondary equations are permitted,
    #' but will be specific to the `out` block.
    #'
    #' For example,
    #' ```
    #' out = function() {
    #'   V = V0 * wt # only needed if not included in sec block
    #'   y[1] = x[1]/V
    #'   #Vp and Vm must be defined in pri or sec blocks
    #'   y[2] = x[2]/Vp
    #'   y[3] = x[3]/Vm
    #' }
    #' ```
    #' This assumes `V`, `Vp`, and `Vm` are either primary parameters or defined in the
    #' `sec` block.
    #'
    #' Outputs can be named instead. With `y[cp] = x[1]/V`, the data use
    #' `outeq = cp` and the error model is `proportional(2, c(0.1, 0.15, 0, 0), outeq = "cp")`.
    #'
    #' **Note** that as of Pmetrics 3.0.0, you can have more output equations
    #' than values for `outeq` in the data. This is not possible with prior
    #' versions of Pmetrics. Outputs without corresponding observations
    #' are not used in the fitting, but do generate predictions.
    #' For example, this snippet is part of a model that calculates AUC:
    #' ```
    #' eqn = function(){
    #'   dx[1] = b[1] - ka * x[1]
    #'   dx[2] = rateiv[1] + ka * x[1] - ke * x[2]
    #'   dx[3] = x[2] - x[3]
    #'   dx[4] = x[1] / v
    #' },
    #' out = function(){
    #'   y[1] = x[1]/v
    #'   y[2] = x[4]
    #' },
    #' err = list(
    #'  proportional(2, c(0.1, 0.15, 0, 0)),
    #'  additive(1, c(0, 0, 0, 0), fixed = TRUE, outeq = 2)
    #' )
    #' ```
    #' If the data only contain observations for `y[1]`, i.e. the concentration
    #' of drug in the plasma compartment with `outeq = 1`, the model will
    #' use that information to optimize the parameter values, but will also
    #' generate predictions for `y[2]`, which is the AUC of the drug in compartment 1,
    #' even though there is no `outeq = 2` in the data.
    #' AUC (`y[2]`) is not fitted to any observations; it is a calculation based on
    #' the model state, given the optimized parameter values. Every output still
    #' needs an error model, so `y[2]` has one, fixed because no data inform it.
    #'
    #' @param err A list of error models, exactly one for each output equation
    #' in the `out` block, including outputs with no observations in the data
    #' (such as an AUC). An output without observations still needs an error
    #' model, but its values do not affect the fit.
    #' Each error model is defined by the [proportional()] creator or
    #' the [additive()] creator, relative to the observation error.
    #' For example, if there are three output equations corresponding to three
    #' sources of observations in the data, the error models
    #' could be defined as:
    #' ```
    #' err = list(
    #'   proportional(2, c(0.1, 0.15, 0, 0)),
    #'   proportional(3, c(0.05, 0.1, 0, 0), outeq = 2),
    #'   additive(1, c(0.2, 0.25, 0, 0), outeq = 3)
    #' )
    #' ```
    #' This defines the first two output equations to have proportional error
    #' with initial values of 2 and 3, respectively, and the third output equation
    #' to have additive error with initial value of 1. Each output is measured by
    #' a different assay with different error characteristics. Each error model applies
    #' to the output named by its `outeq`, not to its position in the list. `outeq`
    #' defaults to `1`, so it can be left out only for an output labelled `1`. For a
    #' named output, give the name, e.g. `proportional(2, c(0.1, 0.15, 0, 0), outeq = "cp")`
    #' for `y[cp]`. Alternatively, name the list elements by output label, e.g.
    #' `err = list(cp = proportional(2, c(0.1, 0.15, 0, 0)))`. If an element has
    #' both a name and an explicit `outeq`, they must name the same output.
    #
    #' @param solver Optional ODE solver for user-defined ODE models.
    #' Supported values are "BDF", "TRBDF2", "ESDIRK34", and "TSIT45".
    #' This is ignored for analytical library models.
    #' @param ... Not currently used.
    #' @param .dsl Internal DSL source used by `PM_model$from_dsl()`.
    initialize = function(x = NULL,
                          pri = NULL,
                          cov = NULL,
                          sec = NULL,
                          eqn = NULL,
                          lag = NULL,
                          fa = NULL,
                          ini = NULL,
                          out = NULL,
                          err = NULL,
                          solver = NULL,
                          ...,
                          .dsl = NULL) {
      if (!is.null(.dsl)) {
        extra_args <- list(...)
        quiet <- isTRUE(extra_args$quiet)
        private$from_dsl(.dsl, pri, err, solver, quiet)
        return(invisible(self))
      }

      # Store the original function arguments
      self$arg_list <- list(
        # x = x,
        pri = pri,
        cov = cov,
        sec = sec,
        eqn = eqn,
        lag = lag,
        fa = fa,
        ini = ini,
        out = out,
        err = err,
        solver = solver
      )

      if (!is.null(x)) {
        model_sections <- c("pri", "cov", "sec", "eqn", "lag", "fa", "ini", "out", "err", "solver")
        if (is.character(x) && length(x) == 1) { # x is a filename
          if (!file.exists(x)) {
            cli::cli_abort(c(
              "x" = "File {.file {x}} does not exist.",
              "i" = "Current directory: {getwd()}"
            ))
          }
          self$arg_list <- private$R6fromFile(x) # read file and populate fields
          # cli::cli_inform(c("i" = "{.strong Note:} Model files will be deprecated in future versions of Pmetrics."))
          self$copy() # copy to clipboard
        } else if (is.list(x)) { # x is a list in R
          purrr::walk(model_sections, \(s) {
            if (s %in% names(x)) {
              self$arg_list[[s]] <- x[[s]]
            }
          })
        } else if (inherits(x, "PM_model")) { # x is a PM_model object
          if (isTRUE(x$model_list$from_dsl)) {
            self$arg_list <- x$arg_list
            self$model_list <- x$model_list
            self$dsl <- x$dsl
            private$upgrade_legacy_labels(quiet = isTRUE(list(...)$quiet))
            return(invisible(self))
          }

          if (!"arg_list" %in% names(x)) {
            cli::cli_abort(c(
              "x" = "You have supplied an older {.code PM_model} format.",
              "i" = "Please see for {.help Pmetrics::PM_model()} to remake it."
            ))
          }

          purrr::walk(model_sections, \(s) {
            if (s %in% names(x$arg_list)) {
              self$arg_list[[s]] <- x$arg_list[[s]]
            }
          })
          self$arg_list$x <- NULL
          # `dsl` is rendered from `arg_list`, so it is never inherited. A
          # PM_model saved before a DSL change would otherwise replay stale
          # source instead of rendering the model it defines.
          self$dsl <- NULL
        } else {
          cli::cli_abort(c(
            "x" = "Non supported input for {.arg x}: {typeof(x)}",
            "i" = "It must be a filename, list, or current {.code PM_model} object."
          ))
        }
      }

      self$arg_list$err <- pm_bind_err_names(self$arg_list$err)

      msg <- NULL

      # A single error model may be passed on its own; treat it as a list of one.
      if (inherits(self$arg_list$err, "PM_err")) {
        self$arg_list$err <- list(self$arg_list$err)
      }

      # check for reserved variable names
      conflict_vars <- reserved_name_conflicts(self$arg_list)
      if (length(conflict_vars) > 0) {
        msg <- "The following {?is a/are} reserved name{?s} and cannot be used as {?a variable or covariate/variables or covariates} in the model: {.var {conflict_vars}}."
      }

      # Primary parameters must be provided
      if (is.null(self$arg_list$pri)) {
        msg <- c(msg, "Primary parameters are missing.")
      }


      # Either an ODE-based model or an analytical model must be provided in eqn
      if (is.null(self$arg_list$eqn)) {
        msg <- c(msg, "No equations or template provided. Please provide either a template (see {.help model_lib}) or differential equations.")
      }


      # Get model template name if present (NA if absent) and set type
      model_template <- get_found_model(self$arg_list$eqn) # function defined in mod_lib.R, returns 0 if not found, -1 if error

      # A library template replaces the whole eqn block, so it must stand alone.
      if (length(model_template) > 1 && length(fun_statements(self$arg_list$eqn)) > 1) {
        msg <- c(
          msg,
          paste(
            "The model template {.code {model_template$name}} must be the only statement in {.arg eqn}; other statements would be ignored.",
            "Move derived values (e.g. {.code ke <- cl / v}) to {.arg sec}, or write the full differential equations instead of the template."
          )
        )
      }
      if (identical(model_template, 0)) {
        upper_template <- find_case_mismatched_template(self$arg_list$eqn)
        if (!is.na(upper_template)) {
          msg <- c(
            msg,
            "Model template names are lower case: did you mean {.code {upper_template}}? See {.help model_lib}."
          )
        }
      }

      # change logic; need to accomodate library models that are ODEs
      if (length(model_template) > 1 && model_template$analytical) {
        type <- "Analytical"
      } else {
        if (model_template == -1) {
          # length was 1, value 0
          msg <- c(msg, "A maximum of one model template can be included in a model.")
        }

        # length was 1, value 0
        type <- "ODE"
      }

      if (type == "ODE") {
        has_dynamic_indices <- any(c(
          has_nonliteral_index(self$arg_list$eqn, c("x", "dx", "b", "bolus", "r", "rateiv")),
          has_nonliteral_index(self$arg_list$out, c("x", "y")),
          if (!is.null(self$arg_list$ini)) has_nonliteral_index(self$arg_list$ini, "x") else FALSE,
          if (!is.null(self$arg_list$lag)) has_nonliteral_index(self$arg_list$lag, "lag") else FALSE,
          if (!is.null(self$arg_list$fa)) has_nonliteral_index(self$arg_list$fa, "fa") else FALSE
        ))

        if (has_dynamic_indices) {
          msg <- c(
            msg,
            "ODE models must use literal compartment, input, and output indices so the model dimensions can be inferred."
          )
        }
      }

      if (!is.null(self$arg_list$solver)) {
        if (type != "ODE") {
          msg <- c(msg, "{.arg solver} is only supported for ODE models.")
        } else {
          validate_ode_solver(self$arg_list$solver)
        }
      }

      template_n_eqn <- if (type == "Analytical") {
        length(model_template$compartments)
      } else {
        NA_integer_
      }
      template_n_drug <- if (type == "Analytical") {
        max(
          get_max_index(model_template$arg_list$eqn, c("b", "bolus", "r", "rateiv")),
          if (!is.null(model_template$arg_list$lag)) get_max_index(model_template$arg_list$lag, "lag") else 0L,
          if (!is.null(model_template$arg_list$fa)) get_max_index(model_template$arg_list$fa, "fa") else 0L,
          if (!is.null(self$arg_list$lag)) get_max_index(self$arg_list$lag, "lag") else 0L,
          if (!is.null(self$arg_list$fa)) get_max_index(self$arg_list$fa, "fa") else 0L
        )
      } else {
        NA_integer_
      }

      # Number of equations and backend slot sizes
      n_eqn <- if (type == "Analytical") {
        template_n_eqn
      } else {
        get_assignments(self$arg_list$eqn, "dx")
      }
      n_eqn_slots <- if (type == "Analytical") {
        index_vector_size(template_n_eqn)
      } else {
        NA_integer_
      }
      # Outputs are identified by label (`y[1]`, `y[cp]`), in declaration order.
      outputs <- out_block_labels(self$arg_list$out)
      n_out <- length(outputs)
      n_out_slots <- if (type == "Analytical") n_out else NA_integer_
      n_drug <- if (type == "Analytical") {
        template_n_drug
      } else {
        NA_integer_
      }
      n_drug_slots <- if (type == "Analytical") {
        index_vector_size(template_n_drug)
      } else {
        NA_integer_
      }

      ## Get the names of the parameters
      parameters <- tolower(names(self$arg_list$pri))
      covariates <- tolower(names(self$arg_list$cov))
      ## check to make sure required parameters present if Analytical
      if (type == "Analytical") {
        # look in pri, sec, eqn, lag, fa, ini, out blocks for required parameters;
        # only those the template's equations use are required (a volume used
        # only by the library's default output is not)
        required_parameters <- intersect(
          tolower(names(model_template$arg_list$pri)),
          tolower(all.names(body(model_template$arg_list$eqn)))
        )
        pri_list <- map_lgl(required_parameters, \(x){
          if (x %in% parameters) {
            return(TRUE)
          } else {
            return(FALSE)
          }
        })

        if (length(covariates) > 0) {
          cov_list <- map_lgl(required_parameters, \(x){
            if (x %in% covariates) {
              return(TRUE)
            } else {
              return(FALSE)
            }
          })
        } else {
          cov_list <- rep(FALSE, length(required_parameters))
        }

        if (!is.null(self$arg_list$sec)) {
          sec_list <- map_lgl(required_parameters, \(x){
            any(stringr::str_detect(tolower(func_to_char(self$arg_list$sec)), x))
          })
        } else {
          sec_list <- rep(FALSE, length(required_parameters))
        }

        eqn_list <- map_lgl(required_parameters, \(x){
          any(
            stringr::str_detect(
              stringr::str_remove_all(tolower(func_to_char(self$arg_list$eqn)), "\\s+"), # string
              paste0(x, "(?=(<-|=))")
            ) # pattern
          )
        })

        if (!is.null(self$arg_list$lag)) {
          lag_list <- map_lgl(required_parameters, \(x){
            any(
              stringr::str_detect(
                stringr::str_remove_all(tolower(func_to_char(self$arg_list$lag)), "\\s+"), # string
                paste0(x, "(?=(<-|=))")
              ) # pattern
            )
          })
        } else {
          lag_list <- rep(FALSE, length(required_parameters))
        }

        if (!is.null(self$arg_list$fa)) {
          fa_list <- map_lgl(required_parameters, \(x){
            any(
              stringr::str_detect(
                stringr::str_remove_all(tolower(func_to_char(self$arg_list$fa)), "\\s+"), # string
                paste0(x, "(?=(<-|=))")
              ) # pattern
            )
          })
        } else {
          fa_list <- rep(FALSE, length(required_parameters))
        }

        if (!is.null(self$arg_list$ini)) {
          ini_list <- map_lgl(required_parameters, \(x){
            any(
              stringr::str_detect(
                stringr::str_remove_all(tolower(func_to_char(self$arg_list$ini)), "\\s+"), # string
                paste0(x, "(?=(<-|=))")
              ) # pattern
            )
          })
        } else {
          ini_list <- rep(FALSE, length(required_parameters))
        }

        out_list <- map_lgl(required_parameters, \(x){
          any(
            stringr::str_detect(
              stringr::str_remove_all(tolower(func_to_char(self$arg_list$out)), "\\s+"), # string
              paste0(x, "(?=(<-|=))")
            ) # pattern
          )
        })

        all_lists <- bind_rows(
          tibble::tibble(
            parameter = required_parameters,
            pri = pri_list,
            cov = cov_list,
            sec = sec_list,
            eqn = eqn_list,
            lag = lag_list,
            fa = fa_list,
            ini = ini_list,
            out = out_list
          )
        ) |> mutate(ok = purrr::pmap_lgl(across(pri:out), any))


        if (any(!all_lists$ok)) {
          missing <- all_lists$parameter[!all_lists$ok]
          msg <- c(
            msg,
            paste(
              "The {.code {model_template$name}} model template requires {.var {missing}}, which {?is/are} not defined.",
              "Define {?it/them} in {.code pri} or {.code sec} (see {.help model_lib} for the template parameters)."
            )
          )
        }
      } # end parameter checks for Analytical model

      # err
      if (is.null(self$arg_list$err)) {
        msg <- c(msg, "Error model is missing and required.")
      }
      if (length(self$arg_list$err) != n_out) {
        msg <- c(msg, "There must be one error model for each output equation.")
      }
      # A bare label such as `y[cp]` must not reuse a variable name.
      label_conflicts <- label_name_conflicts(
        self$arg_list,
        pm_template_aliases(if (identical(type, "Analytical")) model_template$name else NULL),
        pm_template_states(if (identical(type, "Analytical")) model_template$name else NULL)
      )
      msg <- c(msg, label_conflicts)
      # Validate the output each error model is declared for. R-defined models
      # declare outputs as `y[label]`, and error models name that label.
      if (!is.null(self$arg_list$err) && length(self$arg_list$err) > 0) {
        model_outputs <- outputs
        is_err <- vapply(self$arg_list$err, inherits, logical(1), "PM_err")
        if (!all(is_err)) {
          msg <- c(msg, "Each error model must be created with {.fn additive} or {.fn proportional}.")
        } else {
          err_outeqs <- pm_err_labels(self$arg_list$err)
          if (any(!err_outeqs %in% model_outputs)) {
            unknown <- setdiff(err_outeqs, model_outputs)
            msg <- c(msg, "Error model {.arg outeq} {.val {unknown}} {?does/do} not match any model output ({.val {model_outputs}}).")
          } else if (anyDuplicated(err_outeqs) > 0) {
            msg <- c(msg, "Each output equation may have only one error model; duplicate {.arg outeq} values were found.")
          }
        }
      }
      err <- self$arg_list$err

      # name
      name <- if (type == "Analytical") {
        model_template$name
      } else {
        "user"
      }

      # Abort if errors, before any part of the model is stored, so a failed
      # $new() never returns a half-built object.
      if (length(msg) > 0) {
        n_msg <- length(msg)
        cli::cli_abort(
          c(
            "x" = "{.strong PM_model$new() aborted due to {n_msg} error{?s}:}",
            stats::setNames(msg, rep("*", n_msg))
          ),
          call = NULL
        )
      }

      # build the model list of model components. The model equations are kept
      # as the original R functions in `arg_list`; only structural metadata and
      # counts are stored here (used for validation and output parsing).
      model_list <- list(
        pri = self$arg_list$pri,
        n_eqn = n_eqn,
        n_eqn_slots = n_eqn_slots,
        n_drug = n_drug,
        n_drug_slots = n_drug_slots,
        n_out = n_out,
        n_out_slots = n_out_slots,
        outputs = outputs,
        parameters = parameters,
        covariates = covariates,
        err = err,
        solver = self$arg_list$solver,
        name = name
      )
      # make everything lower case if a character vector
      self$model_list <- purrr::map(model_list, \(x) {
        if (is.character(x)) {
          tolower(x)
        } else {
          x
        }
      })

      # this one needs to be capital
      self$model_list$type <- type
      # Labels are matched by exact name, so their case is kept.
      self$model_list$outputs <- outputs
      # Compartment labels (`x[2]` -> "2", `x[gut]` -> "gut"), in the order
      # the DSL declares the states; simulation output reports them by label.
      self$model_list$states <- if (type == "Analytical") {
        as.character(seq_len(n_eqn))
      } else {
        model_state_labels(self$arg_list)
      }
      # Marks a model built with exact INPUT/OUTEQ labels (Pmetrics >= 3.3).
      self$model_list$label_scheme <- "exact"




      extra_args <- list(...)


      if ("quiet" %in% names(extra_args) && extra_args$quiet) {
        quiet <- TRUE
      } else {
        quiet <- FALSE
      }

      if (!is.null(purrr::pluck(extra_args, "compile"))) {
        if (extra_args$compile) {
          self$compile(quiet)
        }
      } else { # default is to compile
        self$compile(quiet = quiet)
      }
    },

    #' @description
    #' Print the model summary.
    #' @details
    #' This method prints a summary of the model.
    #' @param ... Not used.
    print = function(...) {
      cli::cli_div(theme = list(
        span.eqs = list(color = navy())
      ))

      cli::cli_h1("Model summary")

      cli::cli_h3(text = "Primary Parameters")
      # pars = self$model_list$parameters
      # cli::cli_text("{.eqs {pars}}")

      self$arg_list$pri |>
        purrr::imap(\(x, y) cli::cli_text("{.strong {y}}: [{.strong {x$min}}, {.strong {x$max}}], {.emph ~N({round(x$mean,2)}}, {.emph {round(x$sd,2)})}")) |>
        invisible() # to suppress NULL


      if (length(self$model_list$covariates) > 0) {
        cli::cli_h3(text = "Covariates")

        cov_list <- paste0(
          self$model_list$covariates,
          ifelse(self$arg_list$cov == 1, "", " (no interpolation)")
        )

        cli::cli_text("{.eqs {cov_list}}")
      }

      if (!is.null(self$arg_list$sec)) {
        cli::cli_h3(text = "Secondary (Global) Equations")
        eqs <- func_to_char(self$arg_list$sec) # function in PMutitlities
        for (i in eqs) {
          cli::cli_text("{.eqs {i}}")
        }
      }

      if (!is.null(self$arg_list$tem)) {
        cli::cli_h3(text = "Analytical Model")
        cli::cli_text("{.eqs {self$arg_list$tem$name}})")
      }

      if (!is.null(self$arg_list$eqn)) {
        cli::cli_h3(text = "Primary Equations")
        eqs <- func_to_char(self$arg_list$eqn) # function in PMutitlities
        for (i in eqs) {
          cli::cli_text("{.eqs {i}}")
        }
      }

      if (!is.null(self$arg_list$lag)) {
        cli::cli_h3(text = "Lag Time")
        eqs <- func_to_char(self$arg_list$lag) # function in PMutitlities
        for (i in eqs) {
          cli::cli_text("{.eqs {i}}")
        }
      }

      if (!is.null(self$arg_list$fa)) {
        cli::cli_h3(text = "Bioavailability (Fraction Absorbed)")
        eqs <- func_to_char(self$arg_list$fa) # function in PMutitlities
        for (i in eqs) {
          cli::cli_text("{.eqs {i}}")
        }
      }

      if (!is.null(self$arg_list$ini)) {
        cli::cli_h3(text = "Initial Conditions")
        eqs <- func_to_char(self$arg_list$ini) # function in PMutitlities
        for (i in eqs) {
          cli::cli_text("{.eqs {i}}")
        }
      }

      cli::cli_h3(text = "Outputs")
      if (isTRUE(self$model_list$from_dsl)) {
        cli::cli_text("{.eqs {self$model_list$outputs}}")
      } else {
        outs <- func_to_char(self$arg_list$out)
        for (i in outs) {
          cli::cli_text("{.eqs {i}}")
        }
      }

      cli::cli_h3(text = "Error Model")
      err_list <- self$model_list$err
      for (k in seq_along(err_list)) {
        i <- err_list[[k]]
        err_out <- i$outeq
        if (length(err_out) != 1 || is.na(err_out) || !nzchar(as.character(err_out))) {
          err_out <- k
        }
        if (i$fixed) {
          cli::cli_text("Output {.val {err_out}}: {.strong {tools::toTitleCase(i$type)}}, with fixed value of {.val {i$initial}} and coefficients {.val {i$coeff}}.")
        } else {
          cli::cli_text("Output {.val {err_out}}: {.strong {tools::toTitleCase(i$type)}}, with initial value of {.val {i$initial}} and coefficients {.val {i$coeff}}.")
        }
      }
      cli::cli_end()

      invisible(self)
    },
    #' @description
    #' Plot the model.
    #' @details
    #' This method plots the model using the
    #' [plot.PM_model()] function.
    #' @param ... Additional arguments passed to the plot function.
    plot = function(...) {
      if (isTRUE(self$model_list$from_dsl)) {
        dsl_model_plot_abort()
      }
      tryCatch(
        plot.PM_model(self, ...),
        error = function(e) {
          cat(crayon::red("Error:"), e$message, "\n")
        }
      )
    },
    #' @description
    #' This is the main method to run a population analysis.
    #' @details
    #' As of Pmetrics 3.0.0, models contain compiled code to fit
    #' the model equations to the data, optimizing the parameter
    #' value probability distributions in the population to
    #' maximize their likelihood, or more precisely, minimize
    #' the objective function, which is -2*log-likelihood.
    #'
    #' The `$fit()` method is the means of running that compiled
    #' code to conduct to fitting procedure. At a minimum, it requires
    #' a [PM_data] object, which can be created with
    #' `PM_data$new()`. There are a number of additional arguments
    #' to control the fitting procedure, such as the number of cycles
    #' to run, the initial number of support points,
    #' and the algorithm to use, among others.
    #'
    #' The `$fit()` method is the descendant of the legacy
    #' [NPrun] function, which is maintained as a wrapper to `$fit()`
    #' for backwards compatibility.
    #'
    #' @param data Either the name of a  [PM_data]
    #' object in memory or the quoted filename (with or without a path) of a Pmetrics
    #' data file. If the path is not specified, the file is assumed to be in the current working directory,
    #' unless the `path` argument below is also specified as a global option for the fit.
    #' The file will be used to create a [PM_data]
    #' object on the fly. However, if created on the fly, this object
    #' will not be available to other
    #' methods or other instances of `$fit()`.
    #' @param path Optional full path or relative path from current working directory
    #' to the folder where `data` and `model` are located if specified as filenames without
    #' their own paths,
    #' and where the output will be saved. Default is the current working directory.
    #' @param run Specify the run number of the output folder.  Default if missing is the next available number.
    #' @param include Vector of subject id values in the data file to include in the analysis.
    #' The default (missing) is all.
    #' @param exclude A vector of subject IDs to exclude in the analysis, e.g. `c(4,6:14,16:20)`
    #    #' @param ode Ordinary Differential Equation solver log tolerance or stiffness.
    #    Default is -4, i.e. 0.0001.  Higher values will result in faster
    #    #' runs, but parameter estimates may not be as accurate.
    #    #' @param tol Tolerance for convergence of NPAG.  Smaller numbers make it harder to converge.
    #    #' Default value is 0.01.
    #    #' @param salt Vector of salt fractions for each drug in the data file, default is 1 for each drug.  This is not the same as bioavailability.
    #' @param cycles Number of cycles to run. Default is 100.
    #' @param prior The distribution for the initial support points, which can be
    #' one of several options.
    #' * The default is "sobol", which is a semi-random distribution. This is the distribution
    #' typically used when fitting a new model to the data. An example of this is
    #' on our [website](https://www.lapk.org/images/sobol_3d_plot.html).
    #'
    #' The following all specify non-random, informative prior distributions. They
    #' are useful for either continuing a previous
    #' run which did not converge or for fitting a model to new data, whether to simply
    #' calculate Bayesian posteriors with `cycles = 0` or to revise the model to a new
    #' covergence with the new data.
    #' * The name of a suitable [PM_result] object from a prior run loaded with [PM_load].
    #' This starts from the non-uniform, informative distribution obtained at the end of a prior NPAG run.
    #' Example: `run1 <- PM_load(1); fit1$run(prior = run1)`.
    #'
    #' * A character string with the filename of a csv file containing a prior distribution with
    #' format as for 'theta.csv' in the output folder of a prior run: column headers are parameter
    #' names, and rows are the support point values. A final column with probabilities
    #' for each support point is not necessary, but if present will be ignored, as these
    #' probabilities are calculated by the engine. Note that the parameter names must match the
    #' names of the primary variables in the model. Example: `fit1$run(prior = "mytheta.csv")`.
    #' * The number of a previous run with `theta.csv` in the output folder which will be read
    #' as for the filename option above. Example: `fit1$run(prior = 2)`.
    #' * A data frame obtained from reading an approriate file, such that the data frame
    #' is in the required format described in the filename option above. Example:
    #' `mytheta <- read_csv("mytheta.csv"); fit1$run(prior = mytheta)`.
    #'
    #' @param points The number of initial support points if one of
    #' the semi-random, uniform distributions are selected in the `prior` argument
    #' above. Default is 100. The initial points are
    #' spread through the hyperspace defined by the random parameter ranges
    #' and begin the search for the optimal
    #' parameter value distribution (support points) in the population.
    #' If there are fewer than 2 points per unit range for any parameter,
    #' Pmetrics will suggest the minimum number of points that should be tried.
    #' The greater the initial number of points, the less chance of
    #' missing the globally maximally likely parameter value distribution,
    #' but the slower the run.
    #'
    #' @param idelta How often to generate posterior predictions in units of time.
    #' Default is 0.1, which means a prediction is generated every 0.1 hours (6 minutes)
    #' if the unit of time is hours. Predictions are made at this interval until the time
    #' of the last event (dose or observation) or until `tad` if that value is greater
    #' than the time of the last dose or observation in the data.
    #'
    #' @param tad Length of time after the last dose event to add additional predictions
    #' at frequency `idelta`.  Default is 0, which means no additional predictions
    #' beyond the last dose, assuming the dose is the last event. . If the
    #' last observation in the data is after `tad`, then a prediction will be generated at
    #' time = `tad` after the last dose
    #'
    #' @param seed Seed used if `prior = "sobol"`. Ignored otherwise.
    #' @param intern Run NPAG in the R console without a batch script.  Default is TRUE.
    #    #' @param quiet Boolean operator controlling whether a model summary report is given.  Default is `TRUE`.
    #' @param overwrite Boolean operator to overwrite existing run result folders.  Default is `FALSE`.
    #    #' @param nocheck Suppress the automatic checking of the data file with [PM_data].  Default is `FALSE`.
    #    #' @param parallel Run NPAG in parallel.  Default is `NA`, which will be set to `TRUE` for models that use
    #    #' differential equations, and `FALSE` for analytical/explicit models.  The majority of the benefit for parallelization comes
    #    #' in the first cycle, with a speed-up of approximately 80\% of the number of available cores on your machine, e.g. an 8-core machine
    #    #' will speed up the first cycle by 0.8 * 8 = 6.4-fold.  Subsequent cycles approach about 50\%, e.g. 4-fold increase on an 8-core
    #    #' machine.  Overall speed up for a run will therefore depend on the number of cycles run and the number of cores.
    #' @param algorithm The algorithm to use for the run.  Default is "NPAG" for the **N**on-**P**arametric **A**daptive **G**rid. Alternatives: "NPOD".
    #' @param report If missing, the default Pmetrics report mode specified by
    #' [getPMoptions] is used. Otherwise, choose `"app"`, `"plotly"`,
    #' `"ggplot"`, or `"none"`.
    #' @param quiet Boolean operator to suppress messages during the run.  Default is `FALSE`.
    #' @return A successful run will result in creation of a new folder in the working
    #' directory with the results inside the folder.
    #'
    #' @author Michael Neely
    #' @export
    fit = function(data = NULL,
                   path = ".",
                   run = NULL,
                   include = NULL,
                   exclude = NULL,
                   cycles = 100,
                   prior = "sobol",
                   points = 100,
                   idelta = 0.1,
                   tad = 0,
                   seed = 23,
                   overwrite = FALSE,
                   algorithm = "NPAG", # POSTPROB for posteriors, select when cycles = 0, allow for "NPOD"
                   report = getPMoptions("report_template"),
                   quiet = FALSE) {
      msg <- NULL # status message at end of run
      run_error <- 0

      private$upgrade_legacy_labels(quiet = quiet)

      path <- stringr::str_replace(path, "/$", "") # remove trailing /

      if (is.null(data)) {
        msg <- c(msg, " {.arg data} must be specified.")
        run_error <- run_error + 1
      }

      if (is.null(self$model_list)) {
        msg <- c(msg, "Model is malformed.")
        run_error <- run_error + 1
      }

      if (is.character(data)) {
        # create PM_data object from file
        data <- PM_data$new(normalizePath(file.path(path, data), mustWork = FALSE))
      }

      if (!inherits(data, "PM_data")) {
        data <- tryCatch(
          {
            PM_data$new(data)
          },
          error = function(e) {
            -1
          }
        )

        if (!inherits(data, "PM_data")) {
          msg <- c(msg, "{.arg data} must be a {.cls PM_data} object or an appropriate data frame.")
          run_error <- run_error + 1
        }
      }

      #### checks

      # cycles
      # if programmer is a crazy Norwegian....
      if (cycles < 0) {
        msg <- c(msg, "Error: {.arg cycles} must be 0 or greater.")
        run_error <- run_error + 1
      }

      #### Prior: normalise fitted objects to their support points ####
      if (inherits(prior, "PM_result")) {
        prior <- prior$final
      }
      if (inherits(prior, "PM_final")) {
        prior <- prior$data
      }
      if (inherits(prior, "PM_final_data")) {
        prior <- prior$popPoints
      }
      if (is.matrix(prior)) {
        prior <- as.data.frame(prior)
      }
      prior_is_sobol <- is.character(prior) && length(prior) == 1 && identical(tolower(prior), "sobol")

      #### Algorithm ####
      algorithm <- toupper(algorithm)
      if (cycles == 0) {
        if (prior_is_sobol) {
          msg <- c(msg, "Cannot use {.code prior = 'sobol'} with {.code cycles = 0}.")
          run_error <- run_error + 1
        }
        algorithm <- "POSTPROB"
      } else {
        if (!(algorithm %in% c("NPAG", "NPOD"))) {
          msg <- c(msg, "Unsupported algorithm. Supported algorithms are 'NPAG' and 'NPOD'.")
          run_error <- run_error + 1
        }
      }
      if (algorithm == "POSTPROB" && cycles > 0) {
        msg <- c(msg, "Warning: {.code algorithm = 'POSTPROB'} is used with {.code cycles = 0}. {.code cycles} set to 0.")
        cycles <- 0
      }


      #### Include or exclude subjects ####
      if (is.null(include)) {
        include <- unique(data$standard_data$id)
      }
      if (is.null(exclude)) {
        exclude <- NA
      }
      data_filtered <- data$standard_data |> includeExclude(include, exclude)

      # INPUT and OUTEQ labels, and the route kind of each dose, of the
      # subjects being fitted; the backend would only report a 0-based index.
      label_problems <- pm_data_label_problems(self, data_filtered)
      if (length(label_problems) > 0) {
        cli::cli_abort(c(
          "x" = "The data do not match the model:",
          stats::setNames(label_problems, rep("*", length(label_problems)))
        ), call = NULL)
      }

      if (nrow(data_filtered) == 0) {
        msg <- c(msg, "No subjects remained after filtering.")
        run_error <- run_error + 1
      }

      # covariates against the model, for the subjects that will be fitted
      # (excluded subjects never reach the backend)
      if (run_error == 0) {
        model_info <- pm_model_info(self)
        data_problems <- pm_data_covariate_problems(self, data_filtered, model_info)
        if (length(data_problems) > 0) {
          msg <- c(msg, data_problems)
          run_error <- run_error + length(data_problems)
        }
      }

      prior_dir <- NULL

      make_prior_file <- function() {
        prior_dir <<- tempfile(pattern = "prior-")
        dir.create(prior_dir, recursive = TRUE)
        file.path(prior_dir, "prior.csv")
      }

      normalize_prior_csv <- function(file, current_parameters) {
        prior_df <- tryCatch(
          utils::read.csv(file, check.names = FALSE),
          error = function(e) NULL
        )

        if (is.null(prior_df)) {
          return(list(
            ok = FALSE,
            error = "{.arg prior} could not be read as a csv file."
          ))
        }

        prior_names_raw <- names(prior_df)
        prior_names <- tolower(prior_names_raw)

        prob_idx <- which(prior_names == "prob")
        if (length(prob_idx) > 1) {
          return(list(
            ok = FALSE,
            error = "{.arg prior} has multiple {.code prob} columns."
          ))
        }

        param_idx <- if (length(prob_idx) == 1) {
          setdiff(seq_along(prior_names), prob_idx)
        } else {
          seq_along(prior_names)
        }

        prior_parameters <- prior_names_raw[param_idx]

        if (length(prior_parameters) != length(current_parameters)) {
          return(list(
            ok = FALSE,
            error = glue::glue(
              "{{.arg prior}} has {length(prior_parameters)} parameter columns but current {{.code pri}} has {length(current_parameters)}."
            )
          ))
        }

        if (anyDuplicated(prior_parameters) > 0) {
          return(list(
            ok = FALSE,
            error = "{.arg prior} has duplicated parameter columns."
          ))
        }

        # DSL parameter names are case-sensitive (`K` and `k` can both be
        # parameters), so match exact names first. A remaining column matches
        # case-insensitively only when exactly one remaining parameter fits.
        target <- match(prior_parameters, current_parameters)
        for (i in which(is.na(target))) {
          free <- setdiff(seq_along(current_parameters), target)
          hit <- free[tolower(current_parameters[free]) == tolower(prior_parameters[i])]
          prior_hits <- sum(tolower(prior_parameters[is.na(target)]) == tolower(prior_parameters[i]))
          if (length(hit) == 1 && prior_hits == 1) {
            target[i] <- hit
          }
        }

        note <- NULL
        unmatched <- which(is.na(target))
        if (length(unmatched) > 0) {
          # substitute the remaining names in order
          target[unmatched] <- setdiff(seq_along(current_parameters), target)
          note <- "Prior parameter names were substituted to match the current {.code pri} block."
        }

        ordered_idx <- param_idx[match(seq_along(current_parameters), target)]
        if (length(prob_idx) == 1) {
          ordered_idx <- c(ordered_idx, prob_idx)
        }

        prior_df <- prior_df[, ordered_idx, drop = FALSE]
        names(prior_df)[seq_along(current_parameters)] <- current_parameters
        utils::write.csv(prior_df, file, row.names = FALSE)

        list(ok = TRUE, prior = "prior.csv", prior_dir = dirname(file), note = note)
      }

      # set prior
      if (prior_is_sobol) {
        prior <- "sobol"
      } else if (is.data.frame(prior) || (length(prior) == 1 && (is.numeric(prior) || is.character(prior)))) {
        if (is.numeric(prior)) {
          # prior specified as a run number
          if (!file.exists(glue::glue("{path}/{prior}/outputs/theta.csv"))) {
            msg <- c(msg, "{.arg prior} file does not exist.", "i" = "Check the file path.")
            run_error <- run_error + 1
          }
          prior_file <- make_prior_file()
          file.copy(glue::glue("{path}/{prior}/outputs/theta.csv"), prior_file, overwrite = TRUE)
          prior_res <- normalize_prior_csv(prior_file, self$model_list$parameters)
          if (!prior_res$ok) {
            msg <- c(msg, prior_res$error)
            run_error <- run_error + 1
          } else {
            prior <- prior_res$prior
            prior_dir <- prior_res$prior_dir
            if (!is.null(prior_res$note)) {
              msg <- c(msg, prior_res$note)
            }
          }
        } else if (length(prior) == 1 && is.character(prior)) {
          # prior specified as a filename
          if (!file.exists(prior)) {
            msg <- c(msg, "{.arg prior} file does not exist.")
            run_error <- run_error + 1
          }
          prior_file <- make_prior_file()
          file.copy(prior, prior_file, overwrite = TRUE)
          prior_res <- normalize_prior_csv(prior_file, self$model_list$parameters)
          if (!prior_res$ok) {
            msg <- c(msg, prior_res$error)
            run_error <- run_error + 1
          } else {
            prior <- prior_res$prior
            prior_dir <- prior_res$prior_dir
            if (!is.null(prior_res$note)) {
              msg <- c(msg, prior_res$note)
            }
          }
        } else if (is.data.frame(prior)) {
          # prior specified as a data frame
          if (ncol(prior) == 0) {
            msg <- c(msg, "{.arg prior} data frame must contain columns for parameters and probabilities.")
            run_error <- run_error + 1
          }
          prior_file <- make_prior_file()
          utils::write.csv(prior, prior_file, row.names = FALSE)
          prior_res <- normalize_prior_csv(prior_file, self$model_list$parameters)
          if (!prior_res$ok) {
            msg <- c(msg, prior_res$error)
            run_error <- run_error + 1
          } else {
            prior <- prior_res$prior
            prior_dir <- prior_res$prior_dir
            if (!is.null(prior_res$note)) {
              msg <- c(msg, prior_res$note)
            }
          }
        }
      } else {
        msg <- c(msg, "{.arg prior} must be {.val sobol}, a run number, a csv filename, a data frame of support points, or a {.cls PM_result}/{.cls PM_final} object.")
        run_error <- run_error + 1
      }

      #### Abort if errors before creating new folder ####
      if (run_error > 0) {
        cli::cli_abort(
          c(
            "x" = "{.strong PM_model$fit() aborted due to {run_error} error{?s}:}",
            stats::setNames(msg, rep("*", length(msg)))
          ),
          call = NULL
        )
      }
      #### Continue with fit ####

      # check if model compiled and if not, do so
      self$compile(quiet = quiet)

      intern <- TRUE # always true until (if) rust can run separately from R


      # make new output directory

      if (is.null(run)) {
        olddir <- list.dirs(path, recursive = FALSE)
        olddir <- olddir[grep("^\\./[[:digit:]]+", olddir)]
        olddir <- sub("^\\./", "", olddir)
        if (length(olddir) > 0) {
          run <- as.character(max(as.numeric(olddir)) + 1)
        } else {
          run <- "1"
        }
      } else {
        if (!is.numeric(run)) {
          msg <- c(msg, "{.arg run} must be numeric, so was ignored.")
        }
      }

      path_run <- normalizePath(file.path(path, run), mustWork = FALSE)

      if (file.exists(path_run)) {
        if (overwrite) {
          unlink(path_run, recursive = TRUE)
          msg <- c(msg, "The previous run in folder '{path_run}' was overwritten.")
        } else {
          cli::cli_inform(
            c("i" = "The previous run from '{path_run}' was read.", " " = "Set {.arg overwrite} to {.val TRUE} to overwrite prior run in '{path_run}'.")
          )
          return(invisible(PM_load(file = normalizePath(file.path(path_run, "PMout.Rdata"), mustWork = FALSE))))
        }
      }

      dir.create(path_run, recursive = TRUE)
      # normalizePath() leaves a not-yet-existing path relative; make it absolute
      # now, as the fit may run from the prior's temporary folder.
      path_run <- normalizePath(path_run)

      #### Save input objects ####
      dir.create(normalizePath(file.path(path_run, "inputs"), mustWork = FALSE), recursive = TRUE)
      PM_data$new(data_filtered, quiet = TRUE)$save(normalizePath(file.path(path_run, "inputs", "gendata.csv"), mustWork = FALSE), header = FALSE)
      suppressWarnings(
        saveRDS(list(data = data, model = self), file = normalizePath(file.path(path_run, "inputs", "fit.rds"), mustWork = FALSE))
      )
      # Persist the DSL source alongside the run inputs for reproducibility.
      if (is.null(self$dsl)) self$compile(quiet = TRUE)
      writeLines(self$dsl, normalizePath(file.path(path_run, "inputs", "model.txt"), mustWork = FALSE))
      # Carry-forward covariates are marked in the data header for the backend.
      pm_mark_locf_covariates_csv(
        normalizePath(file.path(path_run, "inputs", "gendata.csv"), mustWork = FALSE),
        pm_model_info(self)
      )

      # Get ranges and calculate points
      ranges <- lapply(self$model_list$pri, function(x) {
        c(x$min, x$max)
      })

      # R-built models declare lower-case parameters in the DSL; DSL models
      # keep the exact (case-sensitive) names they declare.
      if (!isTRUE(self$model_list$from_dsl)) {
        names(ranges) <- tolower(names(ranges))
      }
      # Set initial grid points (only applies for sobol)
      marginal_densities <- sapply(ranges, function(x) {
        points / (x[2] - x[1])
      })
      if (any(marginal_densities < 2)) {
        increase_to <- round(points * (max(2 / marginal_densities)), 0)
        msg <- c(msg, "Recommend increasing {.arg points} to at least {increase_to} to ensure adequate coverage of parameter space.")
      }


      # The backend extends the idelta prediction grid to the last dose plus
      # `tad`. Predictions are documented to run to the last dose or
      # observation, so stretch `tad` to cover the last observation.
      backend_tad <- max(as.numeric(tad), pm_tad_to_last_obs(data_filtered), na.rm = TRUE)

      if (intern) {
        ### CALL RUST
        out_path <- normalizePath(file.path(path_run, "outputs"), mustWork = FALSE)
        msg <- c(msg, "Run results were saved in folder '{.path {out_path}}'")
        fit_call <- function() {
          fit(
            # defined in extendr-wrappers.R
            model_source = self$dsl,
            data = normalizePath(file.path(path_run, "inputs", "gendata.csv")),
            params = list(
              ranges = ranges, # not important but needed for POSTPROB
              algorithm = algorithm,
              error_models = lapply(seq_along(self$model_list$err), function(i) {
                pm_err_flatten(self$model_list$err[[i]], i)
              }),
              idelta = as.numeric(idelta),
              tad = as.numeric(backend_tad),
              max_cycles = as.numeric(cycles), # will be hardcoded in Rust to 0 for POSTPROB
              prior = prior, # needs warning if missing and algorithm = POSTPROB
              points = as.numeric(points), # only relevant for sobol prior
              seed = as.numeric(seed),
              progress = !isTRUE(quiet) # progress bar and INFO/WARN logs
            ),
            output_path = out_path,
            solver = self$model_list$solver
          )
        }
        tryCatch(
          {
            if (!is.null(prior_dir) && identical(prior, "prior.csv")) {
              withr::with_dir(prior_dir, fit_call())
            } else {
              fit_call()
            }
          },
          # The model was already validated when it was compiled, so any DSL
          # diagnostic here is reported as it comes from the backend, with the
          # R statement that produced it already named.
          error = function(e) stop(e)
        )

        # The Rust backend writes the estimation artifacts (theta.csv,
        # posterior.csv, pred.csv, covs.csv, cycles.csv). The Pmetrics output
        # parsers additionally expect a `settings.json` file describing the run
        # configuration, which we write here from the model and fit settings.
        if (file.exists(file.path(out_path, "theta.csv"))) {
          write_settings_json(
            path = file.path(out_path, "settings.json"),
            param_ranges = ranges,
            error_models = self$model_list$err,
            outputs = model_output_labels(self),
            algorithm = algorithm,
            cycles = cycles,
            idelta = idelta,
            tad = tad,
            prior = prior,
            points = points,
            seed = seed
          )
        }

        PM_parse(path = out_path)
        res <- PM_load(path = normalizePath(out_path), file = "PMout.Rdata")
        if (!identical(report, "none")) {
          resolved_report <- .resolve_report_mode(report, warn = FALSE)$mode
          valid_report <- tryCatch(
            PM_report(res, path = normalizePath(out_path), template = report, quiet = TRUE),
            error = function(e) {
              -1
            }
          )
          if (valid_report == 1) {
            if (identical(resolved_report, "app")) {
              msg <- c(msg, "Reporting app launched.")
            } else {
              msg <- c(msg, "Report generated.")
            }
            # if(tolower(algorithm) == "postprob") {this_alg <- "map"} else {this_alg <- "fit"}
            msg <- c(msg, "If assigned to a variable, e.g. {.code run{run} <-}, results are available in {.code run{run}}.")
          } else if (valid_report == 0) {
            msg <- c(msg, "No report generated because the saved default report mode is {.val none}.")
          } else {
            if (identical(resolved_report, "app")) {
              msg <- c(msg, "Reporting app could not be launched.")
            } else {
              msg <- c(msg, "Report could not be generated.")
            }
          }
        }


        if (length(msg) > 1 & !quiet) {
          cli::cli_h1("Notes:")
          cli::cli_ul()
          purrr::walk(msg[-1], ~ cli::cli_li(.x))
          cli::cli_end()
        }
        return(invisible(res))
      } else {
        cli::cli_abort(
          c("x" = "Error: Currently, the rust engine only supports internal runs.", "i" = "This is a temporary limitation.")
        )
      }
    }, # end fit method

    #' @description
    #' Calculate posteriors from a fitted model.
    #' #' @details
    #' This method calculates posteriors from a compiled model. It is not necessary to have
    #' run the model first, but it is necessary to have an informative prior distribution.
    #' This prior will typically be the result of a previous run, but may also be a file
    #' containing support points, with each column named as a parameter in the model plus a final column
    #' for probability.  Each row contains values for the parameters and the associated probability for
    #' those parameter values.  The file can be saved as a csv file.
    #'
    #' To calculate the posteriors, `map()` calls the `fit()` method with the `cycles` argument set to 0
    #' and the `algorithm` argument set to "POSTPROB". If `data` are not provided as an argument to
    #' `map()`, the model's `data` field is used instead. If `data` is provided, it must be a
    #' [PM_data] object or the pathname of a file which can be loaded as a [PM_data] object.
    #' @param ... Arguments passed to the `fit` method. Note that the `cycles` argument is set to 0,
    #' and the `algorithm` argument is set to "POSTPROB" automatically.
    map = function(...) {
      args <- list(...)

      if (!is.null(purrr::pluck(args, "cycles")) && purrr::pluck(args, "cycles") != 0) {
        cli::cli_inform(c("i" = "{.arg cycles} set to 0 for posteriors"))
      }
      args$cycles <- 0 # ensure cycles is set to 0


      if (!is.null(purrr::pluck(args, "algorithm")) && purrr::pluck(args, "algorithm") != "POSTPROB") {
        cli::cli_inform(c("i" = "{.arg algorithm} set to POSTPROB for posteriors"))
      }
      args$algorithm <- "POSTPROB" # ensure algorithm is set to POSTPROB


      if (is.null(purrr::pluck(args, "data"))) {
        cli::cli_abort(c("x" = "Data must be specified for posteriors."))
      }

      if (is.null(purrr::pluck(args, "prior")) || identical(purrr::pluck(args, "prior"), "sobol")) {
        cli::cli_abort(c(
          "x" = "Please specify a non-uniform prior for posteriors.",
          " " = "This can be a prior run number or the name of a file with support points."
        ))
      }

      do.call(self$fit, args)
    },
    #' @description
    #' Simulate data from the model using a set of parameter values.
    #' @details
    #' This method simulates output from the model using a set of parameter values
    #' provided in the `theta` matrix and the template for dosing/observations in
    #' the `data` object.
    #' @param data A [PM_data] object containing the dosing and observation information.
    #' @param theta A matrix of parameter values to use for the simulation.
    #' The `theta` matrix should have the same number of columns as the number of primary parameters in the model.
    #' Each row of `theta` represents a different set of parameter values.
    #' @param quiet Logical, if TRUE, suppresses messages during simulation.
    #'
    sim = function(data, theta, quiet = FALSE) {
      private$upgrade_legacy_labels(quiet = quiet)
      if (!inherits(data, "PM_data")) {
        cli::cli_abort(c("x" = "Data must be a PM_data object."))
      }
      if (!is.matrix(theta)) {
        cli::cli_abort(c("x" = "theta must be a matrix."))
      }
      if (!is.numeric(theta)) {
        cli::cli_abort(c("x" = "theta must be a matrix of numeric values."))
      }
      if (ncol(theta) != length(private$get_primary())) {
        cli::cli_abort(c("x" = "theta must have the same number of columns as the number of parameters."))
      }

      # Named columns are matched to the model parameters by name.
      theta <- pm_order_theta(theta, self)

      # INPUT and OUTEQ labels, and the route kind of each dose, are checked
      # here so a mismatch names the label instead of a backend index.
      label_problems <- pm_data_label_problems(self, data$standard_data)
      if (length(label_problems) > 0) {
        cli::cli_abort(c(
          "x" = "The data do not match the model:",
          stats::setNames(label_problems, rep("*", length(label_problems)))
        ), call = NULL)
      }

      temp_csv <- tempfile(fileext = ".csv")
      data$save(temp_csv, header = FALSE)

      if (is.null(self$dsl)) {
        self$compile(quiet = quiet)
        if (is.null(self$dsl)) {
          cli::cli_abort(c("x" = "Model must be prepared before simulating."))
        }
      }

      # Check covariates against the model here, so a mismatch does not reach
      # the backend as a raw panic (a missing covariate would otherwise give NaN
      # or crash the session).
      template_data <- if (!is.null(data$standard_data)) data$standard_data else data$data
      model_info <- pm_model_info(self)
      problems <- pm_data_covariate_problems(self, template_data, model_info)
      if (length(problems) > 0) {
        cli::cli_abort(c(
          "x" = "The simulation template does not match the model:",
          stats::setNames(problems, rep("*", length(problems)))
        ))
      }

      # Carry-forward covariates are marked in the data header for the backend.
      pm_mark_locf_covariates_csv(temp_csv, model_info)
      sim <- simulate_all(
        temp_csv,
        self$dsl,
        theta,
        solver = self$model_list$solver
      )
      # `outeq` is the output label (e.g. "1" or "cp"), never a slot.
      sim$outeq <- as.character(sim$outeq)
      # `comp` is the compartment label: "2" for `x[2]`, "gut" for `x[gut]`,
      # or the state name a DSL model declares.
      sim$comp <- pm_state_label(sim$state_name, self$model_list$states)
      sim$state_name <- NULL

      return(sim)
    },
    #' @description
    #' Render the model to pharmsol DSL source.
    #' @details
    #' This method generates the pharmsol DSL representation of the model and
    #' stores it in the `dsl` field. The Rust backend JIT-compiles this source at
    #' run time, so no Rust toolchain or separate compilation step is required.
    #' The method name is retained for backward compatibility.
    #' @param quiet Logical, if TRUE, suppresses messages.
    #'
    compile = function(quiet = FALSE) {
      if (!is.null(self$dsl)) {
        # already rendered
        return(invisible(self))
      }

      if (!quiet) cli::cli_inform(c("i" = "Preparing model..."))
      rendered <- tryCatch(
        model_to_dsl_traced(self),
        error = function(e) {
          cli::cli_abort(
            c("x" = "Model preparation failed: {conditionMessage(e)}", "i" = "Please check the model definition and try again.")
          )
        }
      )
      self$dsl <- rendered$text
      # Validate as soon as the model is rendered, so a model that cannot be
      # compiled fails where it is defined instead of at the start of a run.
      private$validate_dsl(rendered)

      return(invisible(self))
    }, # end compile method
    #' @description
    #' Save model to file (deprecated).
    #' @details
    #' This method is deprecated. Existing or manually created model files may be read with `PM_model$new(filename)`,
    #' but including model code in scripts is preferred, as this makes models used in runs transparent and more easily edited.
    #' Use the `PM_model$copy()` method instead to copy the model code to the clipboard and paste into scripts.
    save = function() {
      cli::cli_warn(c(
        "x" = "Saving model files is deprecated.",
        "i" = "Model list copied to clipboard."
      ))
      self$copy()
      return(invisible(self))
    },


    #' @description
    #' Copy model code to clipboard.
    #' @details
    #' This method copies the R code to create the model to the clipboard.
    #' This is useful for saving the model code in a script.
    copy = function() {
      arg_list <- self$arg_list

      if (isTRUE(self$model_list$from_dsl)) {
        if (requireNamespace("clipr", quietly = TRUE) &&
          isTRUE(tryCatch(
            {
              clipr::write_clip(self$dsl, allow_non_interactive = TRUE)
              TRUE
            },
            error = function(...) FALSE
          ))) {
          cli::cli_inform(c("v" = "DSL copied to the clipboard."))
        } else {
          cli::cli_inform(c("i" = "Clipboard copy is unavailable. The DSL is printed below."))
          cat("\n", self$dsl, "\n")
        }
        return(invisible(self))
      }

      # pri
      pri <- c(
        "  pri = list(\n",
        purrr::map_chr(names(arg_list$pri), \(i) {
          sprintf("    %s = ab(%.3f, %.3f)", i, arg_list$pri[[i]]$min, arg_list$pri[[i]]$max)
        }) |> paste(collapse = ",\n"),
        "\n  ),"
      )
      # cov
      if (length(arg_list$cov) > 0) {
        cov <- c(
          "\n  cov = list(\n",
          purrr::map_chr(names(arg_list$cov), \(i) {
            sprintf("    %s = interp(%s)", i, ifelse(arg_list$cov[[i]] == 0, "\"none\"", ""))
          }) |> paste(collapse = ",\n"),
          "\n  ),"
        )
      } else {
        cov <- NULL
      }
      # sec
      if (!is.null(arg_list$sec)) {
        sec <- c(
          "\n  sec = ",
          paste0(deparse(arg_list$sec), collapse = "\n  "),
          ","
        )
      } else {
        sec <- NULL
      }
      # fa
      if (!is.null(arg_list$fa)) {
        fa <- c(
          "\n  fa = ",
          paste0(deparse(arg_list$fa), collapse = "\n  "),
          ","
        )
      } else {
        fa <- NULL
      }
      # ini
      if (!is.null(arg_list$ini)) {
        ini <- c(
          "\n  ini = ",
          paste0(deparse(arg_list$ini), collapse = "\n  "),
          ","
        )
      } else {
        ini <- NULL
      }
      # lag
      if (!is.null(arg_list$lag)) {
        lag <- c(
          "\n  lag = ",
          paste0(deparse(arg_list$lag), collapse = "\n  "),
          ","
        )
      } else {
        lag <- NULL
      }
      # eqn
      if (!is.null(arg_list$eqn)) {
        eqn <- c(
          "\n  eqn = ",
          paste0(deparse(arg_list$eqn), collapse = "\n  "),
          ","
        )
      } else {
        eqn <- NULL
      }
      # out
      out <- c(
        "\n  out = ",
        paste0(deparse(arg_list$out), collapse = "\n  "),
        ","
      )
      # err
      err <- c(
        "\n  err = list(\n",
        purrr::imap_chr(unname(arg_list$err), \(i, position) {
          sprintf(
            "    %s(%i, c(%.1f, %.1f, %.1f, %.1f)%s, outeq = %s)",
            i$type,
            i$initial,
            ifelse(length(i$coeff) >= 1, i$coeff[1], 0),
            ifelse(length(i$coeff) >= 2, i$coeff[2], 0),
            ifelse(length(i$coeff) >= 3, i$coeff[3], 0),
            ifelse(length(i$coeff) >= 4, i$coeff[4], 0),
            ifelse(i$fixed, ", fixed = TRUE", ""),
            pm_err_label_code(i, position)
          )
        }) |> paste(collapse = ",\n"),
        "\n  )"
      )
      solver <- if (!is.null(arg_list$solver)) {
        sprintf("\n  solver = \"%s\",", arg_list$solver)
      } else {
        NULL
      }

      model_copy <- c(
        "mod <- PM_model$new(\n",
        paste0(c(pri, cov, sec, fa, ini, lag, eqn, out, err, solver), collapse = ""),
        "\n)"
      )
      cli::cli_div(theme = list(
        span.red = list(color = red()),
        span.navy = list(color = navy())
      ))
      if (requireNamespace("clipr", quietly = TRUE)) {
        copied_to_clipboard <- tryCatch(
          {
            clipr::write_clip(model_copy, allow_non_interactive = TRUE)
            TRUE
          },
          error = function(...) FALSE
        )

        if (copied_to_clipboard) {
          cli::cli_inform(c(
            "v" = "{.navy Model with default values compiled and code copied to clipboard.}",
            ">" = "{.red Paste the code into your script to edit and recompile (typical).}"
          ))
        } else {
          cli::cli_inform(c(
            "v" = "{.navy Model code with default values compiled, but clipboard copy is unavailable.}",
            ">" = "{.red Copy and paste the code below into your script to edit and recompile (typical).}"
          ))
          cat("\n", model_copy, "\n")
        }
      } else {
        cli::cli_inform(c(
          "v" = "{.navy Model code with default values compiled, but clipboard copy is unavailable.}",
          ">" = "{.navy Please install the {.pkg clipr} package to enable clipboard functionality.}",
          ">" = "{.red Copy and paste the code below into your script to edit and recompile (typical).}"
        ))
        cat("\n", model_copy, "\n")
      }
      cli::cli_end()
      return(invisible(self))
    } # end copy
  ), # end public list
  private = list(
    # Pmetrics 3.2 sent inputs and outputs to the backend with an `input_` or
    # `outeq_` prefix (`input_1`, `outeq_1`), and stored that DSL with the
    # model. Labels now match the data values directly, so a model saved by
    # 3.2 would no longer match its data. Rewrite such a model in place.
    upgrade_legacy_labels = function(quiet = FALSE) {
      ml <- self$model_list
      # Current models carry a marker; `input_1` is a valid label for them.
      if (is.null(ml) || identical(ml$label_scheme, "exact")) {
        return(invisible(FALSE))
      }
      legacy_re <- "^(input|outeq)_[0-9]+$"
      changed <- FALSE

      if (isTRUE(ml$from_dsl)) {
        labels <- c(as.character(ml$outputs), as.character(ml$routes))
        old <- unique(labels[grepl(legacy_re, labels)])
        if (length(old) > 0) {
          new <- sub("^(input|outeq)_", "", old)
          clash <- intersect(new, setdiff(labels, old))
          if (length(clash) > 0) {
            cli::cli_abort(c(
              "x" = "Cannot upgrade this model's {.code input_N}/{.code outeq_N} labels: {.val {clash}} is already used.",
              "i" = "Rewrite the DSL with labels that match the data INPUT and OUTEQ values."
            ))
          }
          relabel <- function(x) {
            if (is.null(x)) {
              return(x)
            }
            hit <- match(x, old)
            x[!is.na(hit)] <- new[hit[!is.na(hit)]]
            x
          }
          # Only the declared labels are rewritten, so a parameter or variable
          # that happens to look like `input_1` is left alone.
          dsl <- self$dsl
          for (i in seq_along(old)) {
            dsl <- gsub(paste0("\\b", old[i], "\\b"), new[i], dsl, perl = TRUE)
          }
          self$dsl <- dsl
          ml$outputs <- relabel(ml$outputs)
          ml$routes <- relabel(ml$routes)
          ml$route_inputs <- lapply(ml$route_inputs, relabel)
          relabel_err <- function(err) {
            if (is.null(err)) {
              return(err)
            }
            err <- lapply(err, function(e) {
              if (inherits(e, "R6")) e <- e$clone()
              if (!is.null(e$outeq)) e$outeq <- relabel(as.character(e$outeq))
              e
            })
            if (!is.null(names(err))) names(err) <- relabel(names(err))
            err
          }
          ml$err <- relabel_err(ml$err)
          self$arg_list$err <- relabel_err(self$arg_list$err)
          changed <- TRUE
        }
        ml$label_scheme <- "exact"
        self$model_list <- ml
      } else {
        # Models defined in R are rendered from `arg_list`: render again, so
        # the DSL and derived fields (e.g. `outputs`) follow the current rules.
        changed <- !is.null(self$dsl) &&
          grepl("\\b(input|outeq)_[0-9]+\\b", self$dsl, perl = TRUE)
        upgrade_failed <- function(e) {
          cli::cli_abort(
            "This model was saved by an older Pmetrics and could not be upgraded. Please define it again.",
            parent = e
          )
        }
        fresh <- tryCatch(PM_model$new(self, compile = FALSE, quiet = TRUE), error = upgrade_failed)
        self$model_list <- fresh$model_list
        self$dsl <- NULL
        tryCatch(self$compile(quiet = TRUE), error = upgrade_failed)
      }

      if (changed && !quiet) {
        cli::cli_inform(c(
          "i" = "Upgraded a model saved by an older Pmetrics: inputs and outputs now use the data labels directly ({.code input_1} -> {.code 1}).",
          "i" = "Re-save the model to make this change permanent."
        ))
      }
      invisible(changed)
    },
    # Ask the backend to parse and analyze the rendered source. Diagnostics are
    # reported against the R statement that produced the offending line.
    validate_dsl = function(rendered) {
      tryCatch(
        model_metadata(rendered$text, self$model_list$solver),
        error = function(e) {
          cli::cli_abort(dsl_error_bullets(conditionMessage(e), rendered))
        }
      )
      invisible(NULL)
    },

    from_dsl = function(dsl, pri, err, solver, quiet) {
      if (!is.character(dsl) || length(dsl) != 1 || is.na(dsl) || !nzchar(dsl)) {
        cli::cli_abort("{.arg dsl} must be one non-empty character string.")
      }
      if (!is.list(pri) || length(pri) == 0 || is.null(names(pri)) || any(names(pri) == "")) {
        cli::cli_abort("{.arg pri} must be a named list of parameter ranges.")
      }
      if (!all(vapply(pri, inherits, logical(1), "PM_pri"))) {
        cli::cli_abort("Each value in {.arg pri} must be created with {.fn ab} or {.fn msd}.")
      }
      if (inherits(err, "PM_err")) {
        err <- list(err)
      }
      if (!is.list(err) || length(err) == 0 || !all(vapply(err, inherits, logical(1), "PM_err"))) {
        cli::cli_abort("{.arg err} must be a list of Pmetrics error models.")
      }
      if (!is.null(solver)) validate_ode_solver(solver)

      metadata <- tryCatch(
        model_metadata(dsl, solver),
        error = function(e) {
          cli::cli_abort(dsl_source_error_bullets(conditionMessage(e), dsl), call = NULL)
        }
      )

      kind <- tolower(metadata$kind)
      if (identical(kind, "sde")) {
        cli::cli_abort("SDE models are not supported by {.fn PM_model$from_dsl}.")
      }

      parameters <- metadata$parameters
      pri_names <- names(pri)
      if (anyDuplicated(pri_names)) {
        cli::cli_abort("Parameter names in {.arg pri} must be unique.")
      }
      # The DSL is case-sensitive: match names exactly, then fall back to a
      # case-insensitive match only where it is unambiguous.
      pri_index <- match(parameters, pri_names)
      for (i in which(is.na(pri_index))) {
        candidates <- setdiff(
          which(tolower(pri_names) == tolower(parameters[[i]])),
          pri_index[!is.na(pri_index)]
        )
        same_lower <- sum(tolower(parameters[is.na(pri_index)]) == tolower(parameters[[i]]))
        if (length(candidates) == 1 && same_lower == 1) {
          pri_index[[i]] <- candidates
        }
      }
      missing_pri <- parameters[is.na(pri_index)]
      extra_pri <- pri_names[!seq_along(pri_names) %in% pri_index]
      if (length(missing_pri) > 0 || length(extra_pri) > 0) {
        details <- c(
          if (length(missing_pri) > 0) c("i" = "Missing pri: {paste(missing_pri, collapse = ', ')}."),
          if (length(extra_pri) > 0) c("i" = "Unknown pri: {paste(extra_pri, collapse = ', ')}.")
        )
        cli::cli_abort(c("x" = "{.arg pri} does not match the DSL parameters.", details))
      }
      pri <- pri[pri_index]
      names(pri) <- parameters

      outputs <- metadata$outputs
      # A list name is the output label; it must agree with an explicit outeq.
      err <- pm_bind_err_names(err)
      err_names <- names(err)
      if (!is.null(err_names) && anyDuplicated(err_names[nzchar(err_names)])) {
        cli::cli_abort("Each name in {.arg err} must be a different output.")
      }
      # Output labels are matched exactly, including case: `cp` and `CP` are
      # different outputs.
      err_outeqs <- pm_err_labels(err)
      if (length(err) != length(outputs) || anyDuplicated(err_outeqs) || !setequal(err_outeqs, outputs)) {
        cli::cli_abort(c(
          "{.arg err} must define one error model for each DSL output, matched exactly (including case) by name or {.arg outeq}.",
          "i" = "DSL outputs: {.val {outputs}}.",
          "i" = "Error models given for: {.val {err_outeqs}}."
        ))
      }
      err <- err[match(outputs, err_outeqs)]
      for (i in seq_along(err)) err[[i]]$outeq <- outputs[[i]]
      names(err) <- outputs

      routes <- metadata$routes
      route_kinds <- metadata$route_kinds
      # A route declared without a kind (canonical `routes { oral -> central }`)
      # accepts both bolus and infusion doses in pharmsol.
      route_kinds[is.na(route_kinds)] <- ""
      unknown_kind <- !route_kinds %in% c("bolus", "infusion", "")
      if (length(routes) > 0 && any(unknown_kind)) {
        bad_routes <- routes[unknown_kind]
        cli::cli_abort(c(
          "x" = "DSL route{?s} {.val {bad_routes}} {?has/have} an unsupported kind ({.val {route_kinds[unknown_kind]}}).",
          "i" = "Routes must be bolus or infusion, or declared without a kind to accept both."
        ))
      }

      covariates <- metadata$covariates
      interpolation <- metadata$covariate_interpolation
      cov <- if (length(covariates) > 0) {
        # 0 marks carry-forward; an unannotated covariate is interpolated.
        stats::setNames(as.integer(!tolower(interpolation) %in% c("locf", "carry_forward", "carryforward")), covariates)
      } else {
        numeric(0)
      }

      self$arg_list <- list(
        pri = pri,
        cov = cov,
        sec = NULL,
        eqn = NULL,
        lag = NULL,
        fa = NULL,
        ini = NULL,
        out = NULL,
        err = err,
        solver = solver,
        from_dsl = TRUE
      )
      self$model_list <- list(
        pri = pri,
        n_eqn = metadata$state_len,
        n_eqn_slots = metadata$state_len,
        n_drug = metadata$route_len,
        n_drug_slots = metadata$route_len,
        n_out = length(outputs),
        n_out_slots = metadata$output_len,
        parameters = parameters,
        covariates = covariates,
        cov = covariates,
        err = err,
        solver = if (is.null(solver)) NULL else tolower(solver),
        name = metadata$name,
        type = if (identical(kind, "ode")) "ODE" else "Analytical",
        # One label per state slot, as simulation output reports them (an
        # array state `transit[2]` gives "transit[0]", "transit[1]").
        states = if (!is.null(metadata$state_slots)) metadata$state_slots else metadata$states,
        outputs = outputs,
        routes = routes,
        route_kinds = route_kinds,
        route_inputs = list(
          bolus = routes[route_kinds %in% c("bolus", "")],
          infusion = routes[route_kinds %in% c("infusion", "")]
        ),
        from_dsl = TRUE,
        label_scheme = "exact"
      )
      self$dsl <- dsl

      if (!quiet) cli::cli_inform(c("v" = "DSL model prepared."))
      invisible(self)
    },
    # read file
    R6fromFile = function(file) {
      msg <- ""
      blocks <- parseBlocks(file) # this function is in PMutilities
      # check for reserved variable names
      conflicts <- reserved_name_conflicts(blocks)
      if (length(conflicts) > 0) {
        msg <- glue::glue("The following are reserved names and cannot be used as variables in a model: {paste(conflicts, collapse = ', ')}")
        return(list(status = -1, msg = msg))
      }

      if (length(grep(";", blocks$primVar)) > 0) {
        # using ';' as separator
        sep <- ";"
      } else {
        if (length(grep(",", blocks$primVar)) > 0) {
          # using ',' as separator
          sep <- ","
        } else {
          return(list(status = -1, msg = "\nPrimary variables should be defined as 'var,lower_val,upper_val' or 'var,fixed_val'.\n"))
        }
      }

      # build arg_list
      arg_list <- list()
      # this function makes pri for PM_model
      arg_list$pri <- sapply(strsplit(blocks$primVar, sep), function(x) {
        # find out if constrained to be positive
        const_pos <- any(grepl("\\+", x))
        if (const_pos) {
          x <- gsub("\\+", "", x)
          cli::cli_inform(c(
            "i" = "Truncating variables to positive ranges is not required for NPAG/NPOD",
            " " = "This may be updated as parametric algorithms come online, but will be ignored for now."
          ))
        }

        # find out if constant
        const_var <- any(grepl("!", x))
        if (const_var) {
          x <- gsub("!", "", x)
          cli::cli_abort(c("x" = "Constants should be defined in the appropriate block, not #PRI."))
        }

        values <- as.numeric(x[-1])

        if (length(x[-1]) == 1) { # fixed
          cli::cli_abort(c(
            "x" = "Fixed but unknown are no longer supported.",
            "i" = "If necessary, fit them as random and then use a fixed value in subsequent runs."
          ))
        } else { # range
          thisItem <- list(ab(values[1], values[2]))
        }
        names(thisItem) <- x[1]
        thisItem
      }) # end sapply

      # covariates
      covar <- blocks$covar
      const_covar <- grepl("!", covar) # returns boolean vector, length = ncov
      covar <- gsub("!", "", covar) # remove "!"
      covar_list <- tolower(covar)

      # add to arg_list
      arg_list$cov <- purrr::map_vec(const_covar, \(x){
        type <- ifelse(!x, "lm", "none")
        interp(type)
      }) |>
        purrr::set_names(covar_list)


      # extra
      # if (blocks$extra[1] != "") {
      #   arg_list$ext <- blocks$extra
      # } else {
      #   arg_list$extra <- NULL
      # }

      # secondary variables
      if (blocks$secVar[1] != "") {
        arg_list$sec <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$secVar, collapse = '\n  ')}\n}}")))
      } else {
        arg_list$sec <- NULL
      }

      # bioavailability
      if (blocks$f[1] != "") {
        arg_list$fa <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$f, collapse = '\n  ')}\n}}")))
      } else {
        arg_list$fa <- NULL
      }

      # bolus
      if (blocks$bol[1] != "") {
        cli::cli_inform(c(
          "i" = "The bolus block is no longer used as of Pmetrics 3.0.0.",
          " " = "Indicate bolus inputs as {.code B[x]} in equations, where {.code x} is the input number."
        ))
      }

      # initial conditions
      if (blocks$ini[1] != "") {
        arg_list$ini <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$ini, collapse = '\n  ')}\n}}")))
      } else {
        arg_list$ini <- NULL
      }

      # lag time
      if (blocks$lag[1] != "") {
        arg_list$lag <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$lag, collapse = '\n  ')}\n}}")))
      } else {
        arg_list$lag <- NULL
      }

      # differential equations - legacy
      if (!is.null(blocks$diffeq) && blocks$diffeq[1] != "") {
        cli::cli_inform(c(
          "i" = "The #DIFFEQ block is no longer used as of Pmetrics 3.0.0.",
          " " = "The block is now called #EQN for more general equations.",
          " " = "Equations have been moved to the {.code eqn} element."
        ))
        arg_list$eqn <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$diffeq, collapse = '\n  ')}\n}}")))
      } else {
        arg_list$eqn <- NULL
      }

      # model equations - will eventually replace diffeq above
      if (blocks$eqn[1] != "") {
        arg_list$eqn <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$eqn, collapse = '\n  ')}\n}}")))
      } else {
        arg_list$eqn <- NULL
      }

      # out/err
      n_outputLines <- length(blocks$output)
      outputLines <- grep("y\\([[:digit:]]+\\)|y\\[[[:digit:]]+\\]", blocks$output)
      if (length(outputLines) == 0) {
        return(list(status = -1, msg = "\nYou must have at least one output equation of the form 'Y[1] = ...'\n"))
      }


      arg_list$out <- eval(parse(text = glue::glue("function() {{\n  {paste(blocks$out, collapse = '\n  ')}\n}}")))

      err <- tolower(gsub("[[:space:]]", "", blocks$error))
      # process constant gamma/lambda
      err_type <- c("additive", "proportional")[1 + grepl("^g", err[1])]
      const_gamlam <- grepl("!", err[1])
      gamlam_value <- as.numeric(stringr::str_match(err[1], "\\d+\\.?\\d*"))
      # process constant coefficients
      const_coeff <- grepl("!", err[-1]) # returns boolean vector, length = nout
      err <- gsub("!", "", err) # remove "!"

      coeff_fxns <- err[-1] |>
        purrr::imap(\(x, idx) {
          glue::glue("{err_type}({gamlam_value}, c({x}), {const_coeff[{idx}]}, outeq = {idx})")
        }) |>
        unlist()

      arg_list$err <- eval(parse(text = glue::glue("c(\n{paste({coeff_fxns}, collapse = ',\n')}\n)")))

      cat(msg)
      flush.console()
      return(arg_list)
    }, # end R6fromFile

    from_file = function(file_path) {
      self$model_list <- private$makeR6model(model_filename)
    },
    get_primary = function() {
      return(tolower(self$model_list$parameters))
    }
  ) # end private
) # end R6Class PM_model

# Format a backend diagnostic for DSL text the user wrote. Line numbers in the
# diagnostic refer to the user's own source, so the offending line is quoted.
dsl_source_error_bullets <- function(message, dsl) {
  if (grepl("multiple models", message, fixed = TRUE)) {
    return(c(
      "x" = "The DSL text defines more than one model.",
      "i" = "{.fn PM_model$from_dsl} supports only one model per DSL string; pass each model separately."
    ))
  }
  bullets <- dsl_error_bullets(message, list(src = strsplit(dsl, "\n", fixed = FALSE)[[1]]))
  # drop the generic hint about generated blocks; it is meant for R-built models
  bullets <- bullets[!grepl("Check the block this line came from", bullets, fixed = TRUE)]
  names(bullets)[1] <- " "
  c("x" = "DSL model preparation failed:", bullets)
}

PM_model$from_dsl <- function(dsl,
                              pri,
                              err,
                              solver = NULL,
                              quiet = FALSE) {
  PM_model$new(
    pri = pri,
    err = err,
    solver = solver,
    quiet = quiet,
    .dsl = dsl
  )
}

validate_ode_solver <- function(solver) {
  if (!is.character(solver) || length(solver) != 1) {
    cli::cli_abort(c(
      "x" = "{.arg solver} must be a single character value.",
      "i" = "Supported values are 'BDF', 'TRBDF2', 'ESDIRK34', and 'TSIT45'."
    ))
  }

  if (!tolower(solver) %in% c("bdf", "trbdf2", "esdirk34", "tsit45")) {
    cli::cli_abort(c(
      "x" = "Unsupported {.arg solver} value: {.val {solver}}.",
      "i" = "Supported values are 'BDF', 'TRBDF2', 'ESDIRK34', and 'TSIT45'."
    ))
  }

  invisible(solver)
}

##### These functions create various model components

#' @title Additive error model
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Create an additive (lambda) error model
#' @param initial Initial value for lambda
#' @param coeff Vector of coefficients defining assay error polynomial
#' @param fixed Estimate if `FALSE` (default).
#' @param outeq The label of the output this error model applies to: the index
#' used in the model's `out` block (e.g. `outeq = 2` for `y[2]`, or
#' `outeq = "cp"` for `y[cp]`) or an output label declared in a DSL model.
#' Labels are matched by name, never by position. Defaults to `1`.
#' @export
additive <- function(initial, coeff, fixed = FALSE, outeq = 1) {
  e <- PM_err$new(type = "additive", initial = initial, coeff = coeff, fixed = fixed, outeq = outeq)
  e$outeq_given <- !missing(outeq)
  e
}


#' @title Proportional error model
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Create an proportional (gamma) error model
#' @param initial Initial value for gamma
#' @param coeff Vector of coefficients defining assay error polynomial
#' @param fixed Estimate if `FALSE` (default).
#' @param outeq The label of the output this error model applies to: the index
#' used in the model's `out` block (e.g. `outeq = 2` for `y[2]`, or
#' `outeq = "cp"` for `y[cp]`) or an output label declared in a DSL model.
#' Labels are matched by name, never by position. Defaults to `1`.
#' @export
proportional <- function(initial, coeff, fixed = FALSE, outeq = 1) {
  e <- PM_err$new(type = "proportional", initial = initial, coeff = coeff, fixed = fixed, outeq = outeq)
  e$outeq_given <- !missing(outeq)
  e
}

PM_err <- R6::R6Class(
  "PM_err",
  public = list(
    #' @field type Type of error model, either "additive" or "proportional".
    type = NULL,
    #' @field initial Initial value for the error model.
    initial = NULL,
    #' @field coeff Coefficients for the assay error polynomial.
    coeff = NULL,
    #' @field fixed If `TRUE`, the error model is fixed and not estimated.
    fixed = NULL,
    #' @field outeq The output equation the error model applies to, as supplied.
    outeq = NULL,
    #' @field outeq_given `TRUE` when `outeq` was passed explicitly rather than
    #' left at its default.
    outeq_given = TRUE,
    initialize = function(type, initial, coeff, fixed, outeq = 1) {
      self$type <- type
      self$initial <- initial
      self$coeff <- coeff
      self$fixed <- fixed
      self$outeq <- outeq
    },
    print = function() {
      if (self$fixed) {
        cli::cli_text("{.strong {tools::toTitleCase(self$type)}} (output {pm_err_label(self, 1)}), with fixed value of {.emph {self$initial}} and coefficients {.emph {paste(self$coeff, collapse = ', ')}}.")
      } else {
        cli::cli_text("{.strong {tools::toTitleCase(self$type)}} (output {pm_err_label(self, 1)}), with initial value of {.emph {self$initial}} and coefficients {.emph {paste(self$coeff, collapse = ', ')}}.")
      }
    },
    flatten = function() {
      pm_err_flatten(self, 1)
    }
  )
)

# Error models are stored inside serialized `PM_model` objects, so read them
# through plain functions rather than R6 methods: objects saved by an older
# class definition still carry the fields, but not any newer methods.

# The output label an error model applies to. Labels are matched by name, so an
# error model must name its output; it is never bound by its position in `err`.
# The one exception is an error model saved before Pmetrics 3.2, which has no
# `outeq` field at all: those models always applied to the output at their
# position, so that output number is their label.
pm_err_label <- function(e, position) {
  if (inherits(e, "R6") && !"outeq" %in% names(e)) {
    return(as.character(position))
  }
  oq <- e$outeq
  if (length(oq) != 1 || is.na(oq) || !nzchar(trimws(as.character(oq)))) {
    cli::cli_abort(c(
      "x" = "Error model {position} does not name the output it applies to.",
      "i" = "Set {.arg outeq} to the output label, for example {.code additive(1, c(0.1, 0.1, 0, 0), outeq = 1)}."
    ), call = NULL)
  }
  # The label is written as given: 1 is "1", 1.5 is "1.5" (and matches no
  # output unless one is declared that way); it is never rounded.
  pm_label_col(oq)
}

# The `outeq = ...` argument that recreates an error model in R code.
pm_err_label_code <- function(e, position = 1) {
  label <- pm_err_label(e, position)
  # A bare number only where R reads it back as the same label: "01" or a
  # very long number must stay quoted.
  if (grepl("^(0|[1-9][0-9]{0,14})$", label)) label else sprintf("\"%s\"", label)
}

# The error model as the plain list the Rust backend expects.
pm_err_flatten <- function(e, position) {
  list(
    initial = e$initial, coeff = e$coeff, type = e$type,
    fixed = e$fixed, outeq = pm_err_label(e, position)
  )
}

# Canonical output labels for a list of error models, in declaration order.
pm_err_labels <- function(err) {
  vapply(seq_along(err), function(i) pm_err_label(err[[i]], i), character(1))
}

# Bind the names of a named `err` list to the error models' outputs. A name is
# the output label, so `err = list(cp = additive(...))` applies to `cp`. When an
# error model also gives `outeq` explicitly and it names another output, the
# two disagree and neither can be preferred silently. Returns `err` with each
# named element's `outeq` set to its name (cloned, so the caller's objects are
# not changed).
pm_bind_err_names <- function(err) {
  if (!is.list(err) || inherits(err, "R6")) {
    return(err)
  }
  nms <- names(err)
  if (is.null(nms) || !any(nzchar(nms))) {
    return(err)
  }
  conflicts <- character(0)
  for (i in seq_along(err)) {
    e <- err[[i]]
    if (!nzchar(nms[i]) || !inherits(e, "PM_err")) {
      next
    }
    # An error model saved before `outeq_given` existed cannot say whether its
    # outeq was chosen; its old default of 1 is not treated as a choice.
    given <- if ("outeq_given" %in% names(e)) isTRUE(e$outeq_given) else !identical(pm_label_col(e$outeq), "1")
    explicit <- given && "outeq" %in% names(e) && !is.null(e$outeq)
    if (explicit && !identical(pm_label_col(e$outeq), nms[i])) {
      conflicts <- c(conflicts, sprintf(
        "`err` element \"%s\" has outeq = \"%s\".", nms[i], pm_label_col(e$outeq)
      ))
      next
    }
    e <- e$clone()
    e$outeq <- nms[i]
    if ("outeq_given" %in% names(e)) e$outeq_given <- TRUE
    err[[i]] <- e
  }
  if (length(conflicts) > 0) {
    cli::cli_abort(c(
      "x" = "The name of an error model in {.arg err} and its {.arg outeq} name different outputs.",
      stats::setNames(conflicts, rep("*", length(conflicts))),
      "i" = "Give the output once: either name the list element or set {.arg outeq}, or make them the same."
    ), call = NULL)
  }
  err
}

#' @title Primary parameter values
#' @description
#' `r lifecycle::badge("experimental")`
#' Define primary model parameter object.
#' This is used internally by the `PM_model` class.
#' @keywords internal
PM_pri <- R6::R6Class(
  "PM_pri",
  public = list(
    #' @field min Minimum value of the range.
    min = NULL,
    #' @field max Maximum value of the range.
    max = NULL,
    #' @field mean Mean value of the range, calculated as (min + max) / 2.
    mean = NULL,
    #' @field sd Standard deviation of the range, calculated as (max - min) / 6.
    sd = NULL,
    #' @description
    #' Initialize a new range object.
    #' @param min Minimum value of the range.
    #' @param max Maximum value of the range.
    initialize = function(min, max) {
      self$min <- min
      self$max <- max
      self$mean <- (min + max) / 2
      self$sd <- (max - min) / 6
    },
    #' @description
    #' Print the range.
    print = function() {
      cli::cli_text("[{.strong {self$min}}, {.strong {self$max}}], {.emph ~N({round(self$mean,2)}}, {.emph {round(self$sd,2)})}")
    }
  )
)


#' @title Initial range for primary parameter values
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Define primary model parameter initial values as range. For nonparametric,
#' this range will be absolutely respected. For parametric, the range serves
#' to define the mean (midpoint) and standard deviation (1/6 of the range) of the
#' initial parameter value distribution.
#' @param min Minimum value.
#' @param max Maximum value.
#' @export
ab <- function(min, max) {
  PM_pri$new(min, max)
}


#' @title Initial mean/SD for primary parameter values
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Define primary model parameter initial values as mean and standard
#' deviation, which translate to a range. The mean serves as the midpoint
#' of the range, with 3 standard deviations above and below the mean to define
#' the min and max of the range. For nonparametric,
#' this range will be absolutely respected. For parametric,
#' values can be estimated beyond the range.
#' @param mean Initial mean.
#' @param sd Initial standard deviation.
#' @export
msd <- function(mean, sd) {
  min <- mean - 3 * sd
  max <- mean + 3 * sd
  if (min < 0) {
    cli::cli_warn(c(
      "i" = "Negative minimum value for primary parameter range.",
      " " = "This may not be appropriate for your model."
    ))
  }
  PM_pri$new(min, max)
}


#' @title Model covariate declaration
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Declare whether covariates in the data are to have
#' interpolation between values or not.
#' @param type If `type = "lm"` (the default) or `type = "linear"`,
#' the covariate value will be
#' linearly interpolated between values when fitting the model to the data.
#' in a model list `cov` item. To fix covariate values to the value at the
#' last time point, set `type = "none"`.
#' @return A value of 1 for "lm" and 0 for "none", which will be passed to Rust.
#' @examples
#' \dontrun{
#' cov <- c(
#'   wt = interp(), # same as interp("lm") or interp("linear")
#'   visit = interp("none")
#' )
#' }
#' @export
interp <- function(type = "lm") {
  if (!type %in% c("lm", "linear", "none")) {
    cli::cli_abort(c(
      "x" = "{type} is not a valid covariate interpolation type.",
      "i" = "See help for {.help PM_model()}."
    ))
  }
  if (type %in% c("lm", "linear")) {
    return(1)
  } else {
    return(0)
  }
}


# PLOT --------------------------------------------------------------------

# Models defined from DSL text have no R equations to draw.
dsl_model_plot_abort <- function() {
  cli::cli_abort(
    c(
      "x" = "Plotting is not available for DSL-defined models (created with {.fn PM_model$from_dsl}).",
      "i" = "Only models built with {.fn PM_model$new} can be plotted."
    ),
    call = NULL
  )
}

#' @title Plot PM_model objects
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Plots a [PM_model] based on differential equations using ggplot.
#'
#' @details
#' This accepts a [PM_model] object and creates a network plot where nodes are compartments
#' and edges are arrows connecting compartments.
#' @method plot PM_model
#' @param x The name of an [PM_model] object.
#' @param marker Controls the characteristics of the compartments (nodes).
#' It can be boolean or a list.
#' `TRUE` will plot the compartments with default characteristics.
#' `FALSE` will suppress compartment plotting.
#' If a list, can control some marker characteristics, including overriding defaults.
#' These include:
#' \itemize{
#' \item{`color`} Marker color (default: dodgerblue).
#' \item{`opacity`} Ranging between 0 (fully transparent) to 1 (fully opaque). Default is 0.5.
#' \item{`size`} Relative size of boxes, ranging from 0 to 1.  Default is 0.25.
#' \item{`line`} A list of  additional attributes governing the outline for filled shapes, most commonly
#' color (default: black) and width (default: 0.5).
#' }
#' <br>
#' <br>
#' Example: `marker = list(color = "red", opacity = 0.8, line = list(color = "black", width = 1))`
#' @param line Controls characteristics of arrows (edges).
#' `TRUE` will plot default lines. `FALSE` will suppress lines.
#' If a list, can control some line characteristics, including overriding defaults.
#' These include:
#' \itemize{
#' \item{`color`} Line color (default: black)
#' \item{`width`} Thickness in points (default: 1).
#' }
#' <br>
#' <br>
#' Example: `line = list(color = "red", width = 2)`
#' @param explicit A data frame or tibble containing two columns named `from` and `to`
#' to add additional connecting arrows to the plot indicating transfer between
#' compartments. For each row, the `from` column contains the compartment number of the arrow origin, and the
#' `to` column contains the compartment number of the arrow destination. Use 0 to indicate
#' a destination to the external sink. e.g., `explicit = data.frame(from = 3, to = 0)`
#' @param implicit Similar to `explicit`, used to add dashed connecting arrows
#' to the plot indicating implicit transfer between
#' compartments. For each row, the `from` column contains the compartment number of the arrow origin, and the
#' `to` column contains the compartment number of the arrow destination. Use 0 to indicate
#' a destination to the external sink. e.g., `implicit = data.frame(from = 2, to = 4)`
#' @param print If `TRUE`, will print the object and return it. If `FALSE`, will only return the object.
#' @param ... Not used.
#' @return A plot object of the model.
#' @author Markus Hovd, Julian Otalvaro, Michael Neely
#' @seealso [PM_model], [ggplot2::ggplot()]
#' @export
#' @examples
#' \dontrun{
#' NPex$model$plot()
#' }
#' @family PMplots

plot.PM_model <- function(x,
                          marker = TRUE,
                          line = TRUE,
                          explicit,
                          implicit,
                          print = TRUE,
                          ...) {
  model <- x
  marker <- if (is.list(marker) || marker) {
    amendMarker(marker,
      default = list(
        color = "dodgerblue",
        size = 0.25,
        line = list(width = 0.5)
      )
    )
  } else {
    FALSE
  }
  line <- if (is.list(line) || line) {
    amendLine(line, default = list(color = "black"))
  } else {
    FALSE
  }

  if (inherits(model, "PM_lib")) {
    eqns <- model$arg_list$eqn
    outs <- model$arg_list$out
  } else if (inherits(model, "PM_model")) {
    if (isTRUE(model$model_list$from_dsl)) {
      dsl_model_plot_abort()
    }
    outs <- model$arg_list$out
    if (identical(model$model_list$type, "Analytical")) {
      # the compartments come from the template; the outputs are the user's
      eqns <- get_found_model(model$arg_list$eqn)$arg_list$eqn
    } else {
      eqns <- model$arg_list$eqn
    }
  } else {
    cli::cli_abort(c(
      "x" = "Unknown model type to plot."
    ))
  }

  eqns <- func_to_char(eqns)
  outs <- func_to_char(outs)


  # filter any equations that are not diffeq or outputs

  eqns <- eqns |>
    map(
      purrr::keep,
      stringr::str_detect,
      stringr::regex("dX\\[[^]]+\\]|XP\\(\\d+\\)", ignore_case = TRUE)
    ) |>
    unlist()

  outs <- outs |>
    map(
      purrr::keep,
      stringr::str_detect,
      stringr::regex("Y\\[[^]]+\\]", ignore_case = TRUE)
    ) |>
    unlist()


  #### INTERNAL FUNCTIONS
  # Parse the function body
  parse_equations <- function(func) {
    body_expr <- body(func)
    equations <- list()

    # Handle single expression or block
    if (is.call(body_expr) && body_expr[[1]] == "{") {
      # Multiple statements in braces
      for (i in 2:length(body_expr)) {
        eq <- body_expr[[i]]
        if (is.call(eq) && length(eq) == 3 && as.character(eq[[1]]) %in% c("=", "<-")) {
          equations <- append(equations, list(eq))
        }
      }
    } else if (is.call(body_expr) && length(body_expr) == 3 &&
      as.character(body_expr[[1]]) %in% c("=", "<-")) {
      # Single assignment
      equations <- list(body_expr)
    }

    return(equations)
  }


  ##### Handle distributions
  # Recursively distribute products over sums in a single expression or equation.
  # - Works symbolically (no evaluation).
  # - Handles unary minus.
  # - If given an assignment (= or <-), only the RHS is expanded.
  # Fully distribute products over sums and flatten subtraction.
  # If given an assignment (= or <-), only the RHS is expanded.
  expand_distribute <- function(expr) {
    op_of <- function(e) if (is.call(e)) as.character(e[[1]]) else ""

    # Build a product call (no eval)
    make_prod <- function(a, b) as.call(list(as.name("*"), a, b))

    # Fold a list of factors into a product
    fold_prod <- function(factors) Reduce(make_prod, factors)

    # Rebuild a (flattened) sum from signed terms
    build_sum <- function(terms) {
      if (length(terms) == 0) {
        return(0)
      }
      mk <- function(sign, e) if (sign == -1) as.call(list(as.name("-"), e)) else e
      out <- mk(terms[[1]]$sign, terms[[1]]$expr)
      if (length(terms) == 1) {
        return(out)
      }
      for (k in 2:length(terms)) {
        tk <- terms[[k]]
        out <- if (tk$sign == 1) {
          as.call(list(as.name("+"), out, tk$expr))
        } else {
          as.call(list(as.name("-"), out, tk$expr))
        }
      }
      out
    }

    # Core: return a flat list of signed terms {sign=±1, expr=LANG}
    expand_terms <- function(e, sign = 1) {
      # atoms
      if (!is.call(e)) {
        return(list(list(sign = sign, expr = e)))
      }

      op <- op_of(e)

      # parentheses
      if (op == "(") {
        return(expand_terms(e[[2]], sign))
      }

      # assignment: expand RHS only, rebuild later
      if (op %in% c("=", "<-")) {
        rhs_terms <- expand_terms(e[[3]], +1)
        rhs_exp <- build_sum(rhs_terms)
        return(list(list(sign = +1, expr = as.call(list(as.name(op), e[[2]], rhs_exp)))))
      }

      # addition
      if (op == "+") {
        return(c(
          expand_terms(e[[2]], sign),
          expand_terms(e[[3]], sign)
        ))
      }

      # subtraction (binary or unary)
      if (op == "-") {
        if (length(e) == 3) {
          return(c(
            expand_terms(e[[2]], sign),
            expand_terms(e[[3]], -sign)
          ))
        } else {
          return(expand_terms(e[[2]], -sign)) # unary minus
        }
      }

      # multiplication: distribute across additive factors
      if (op == "*") {
        # expand each factor into its additive term list
        args <- as.list(e)[-1]
        expanded_factors <- lapply(args, function(a) expand_terms(a, +1))

        # start with neutral element (sign=+1, expr=1)
        combos <- list(list(sign = +1, expr = 1))
        for (f_terms in expanded_factors) {
          newc <- list()
          for (c1 in combos) {
            for (t2 in f_terms) {
              s <- c1$sign * t2$sign
              # build product (avoid multiplying by 1 syntactically where possible)
              e1 <- c1$expr
              e2 <- t2$expr
              prod_expr <-
                if (is.numeric(e1) && length(e1) == 1 && e1 == 1) {
                  e2
                } else if (is.numeric(e2) && length(e2) == 1 && e2 == 1) {
                  e1
                } else if (is.numeric(e1) && length(e1) == 1 && e1 == -1) {
                  as.call(list(as.name("-"), e2))
                } else if (is.numeric(e2) && length(e2) == 1 && e2 == -1) {
                  as.call(list(as.name("-"), e1))
                } else {
                  make_prod(e1, e2)
                }
              newc[[length(newc) + 1]] <- list(sign = s, expr = prod_expr)
            }
          }
          combos <- newc
        }
        # apply the incoming sign to all combos
        for (i in seq_along(combos)) combos[[i]]$sign <- sign * combos[[i]]$sign
        return(combos)
      }

      # other calls: expand children but treat as atomic w.r.t. addition
      args <- as.list(e)
      args[-1] <- lapply(args[-1], function(a) build_sum(expand_terms(a, +1)))
      list(list(sign = sign, expr = as.call(args)))
    }

    # If it's an assignment, expand_terms already rebuilt it as a single term.
    # Otherwise, build the flattened sum.
    terms <- expand_terms(expr, +1)

    # Special case: a single rebuilt assignment
    if (length(terms) == 1 && is.call(terms[[1]]$expr) &&
      op_of(terms[[1]]$expr) %in% c("=", "<-")) {
      return(terms[[1]]$expr)
    }

    build_sum(terms)
  }

  # Parse output equations
  parse_output_equations <- function(equations) {
    # if (is.null(func)) return(list())

    # equations <- parse_equations(func)
    outputs <- list()

    for (eq in equations) {
      lhs <- eq[[2]]
      rhs <- eq[[3]]

      # Extract output number from y[i]
      if (is.call(lhs) && as.character(lhs[[1]]) == "[" &&
        length(lhs) >= 3 && as.character(lhs[[2]]) == "y") {
        # The output label, e.g. "1" for y[1] or "cp" for y[cp].
        output_num <- pm_index_label(lhs[[3]])

        # Convert RHS to string representation
        rhs_str <- deparse(rhs, width.cutoff = 500)

        # Find which compartment this output refers to
        comp_ref <- extract_x_pattern(rhs)
        if (is.null(comp_ref)) {
          # Look deeper in the expression for x[i] patterns
          comp_ref <- find_x_in_expression(rhs)
        }

        outputs <- append(outputs, list(list(
          output_num = output_num,
          equation = rhs_str,
          compartment = comp_ref
        )))
      }
    }

    return(outputs)
  }

  # Find x[i] pattern in any expression
  find_x_in_expression <- function(expr) {
    if (is.call(expr)) {
      # Check current expression
      x_idx <- extract_x_pattern(expr)
      if (!is.null(x_idx)) {
        return(x_idx)
      }

      # Recursively check sub-expressions
      for (i in 1:length(expr)) {
        if (i > 1) { # Skip the function name
          x_idx <- find_x_in_expression(expr[[i]])
          if (!is.null(x_idx)) {
            return(x_idx)
          }
        }
      }
    }
    return(NULL)
  }

  # Parse terms from right-hand side recursively
  parse_rhs_terms <- function(rhs_expr) {
    terms <- list()

    # Recursively extract terms and track sign
    extract_terms <- function(expr, current_sign = "+") {
      if (is.call(expr)) {
        op <- as.character(expr[[1]])

        if (op == "+") {
          extract_terms(expr[[2]], current_sign)
          extract_terms(expr[[3]], current_sign)
        } else if (op == "-") {
          if (length(expr) == 3) {
            # Binary subtraction: a - b
            extract_terms(expr[[2]], current_sign)
            extract_terms(expr[[3]], ifelse(current_sign == "+", "-", "+"))
          } else {
            # Unary minus: -a
            extract_terms(expr[[2]], ifelse(current_sign == "+", "-", "+"))
          }
        } else if (op == "*") {
          # Look for x[i] and collect coefficient(s)
          vars <- lapply(expr[-1], extract_x_pattern)
          if (any(!sapply(vars, is.null))) {
            xi_index <- which(!sapply(vars, is.null))
            x_part <- expr[[xi_index + 1]]
            coeff_parts <- expr[-c(1, xi_index + 1)]
            coeff_str <- paste(sapply(coeff_parts, deparse), collapse = "*")
            terms <<- append(terms, list(list(expr = x_part, coeff = coeff_str, sign = current_sign)))
          } else {
            # No x[i], maybe just a numeric or unrelated variable
            terms <<- append(terms, list(list(expr = expr, coeff = NULL, sign = current_sign)))
          }
        } else {
          # Some other operation; treat as atomic for now
          terms <<- append(terms, list(list(expr = expr, coeff = NULL, sign = current_sign)))
        }
      } else {
        # Symbol or constant
        terms <<- append(terms, list(list(expr = expr, coeff = NULL, sign = current_sign)))
      }
    }

    extract_terms(rhs_expr)

    return(terms)
  }

  # Extract the compartment label of an x[i] pattern ("2" for x[2], "gut"
  # for x[gut]).
  extract_x_pattern <- function(expr) {
    if (is.call(expr) && as.character(expr[[1]]) == "[" &&
      length(expr) == 3 && as.character(expr[[2]]) == "x") {
      return(pm_index_label(expr[[3]]))
    }
    return(NULL)
  }

  # Extract compartment connections
  extract_connections <- function(equations) {
    compartments <- c()
    all_terms <- list()

    # First pass: collect signed terms per compartment
    for (eq in equations) {
      lhs <- eq[[2]]
      rhs <- eq[[3]]

      if (is.call(lhs) && as.character(lhs[[1]]) == "[" &&
        length(lhs) >= 3 && as.character(lhs[[2]]) == "dx") {
        comp_num <- pm_index_label(lhs[[3]])
        compartments <- unique(c(compartments, comp_num))

        # dist_terms <- distribute_product(rhs)
        # terms <- parse_rhs_terms(dist_terms)
        terms <- parse_rhs_terms(rhs)

        for (term in terms) {
          expr <- term$expr
          sign <- term$sign
          coeff <- term$coeff

          x_index <- extract_x_pattern(expr)
          if (!is.null(x_index)) {
            all_terms <- append(all_terms, list(list(
              comp = comp_num,
              sign = sign,
              coeff = coeff,
              x_index = x_index
            )))
          }
        }
      }
    }

    # Second pass: match positive and negative terms
    used <- logical(length(all_terms))
    connections <- list()

    for (i in seq_along(all_terms)) {
      ti <- all_terms[[i]]
      if (used[i] || ti$sign != "-") next

      match_found <- FALSE
      for (j in seq_along(all_terms)) {
        tj <- all_terms[[j]]
        if (used[j] || tj$sign != "+") next

        # Match by coeff and x_index
        if (identical(ti$coeff, tj$coeff) && identical(ti$x_index, tj$x_index)) {
          connections <- append(connections, list(list(
            from = ti$comp,
            to = tj$comp,
            coeff = ti$coeff
          )))
          used[i] <- TRUE
          used[j] <- TRUE
          match_found <- TRUE
          break
        }
      }

      # If no match, it's elimination (no destination compartment)
      if (!match_found) {
        connections <- append(connections, list(list(
          from = ti$comp,
          to = NA_character_,
          coeff = ti$coeff
        )))
        used[i] <- TRUE
      }
    }

    # Numbered compartments first, in numeric order, then named ones.
    numbered <- grepl("^[0-9]+$", compartments)
    compartments <- c(
      compartments[numbered][order(as.integer(compartments[numbered]))],
      compartments[!numbered]
    )
    return(list(connections = connections, compartments = compartments))
  }


  # Modify layout logic to use circular positioning
  create_plot <- function(connections, compartments, outputs) {
    box_width <- 1.2
    box_height <- 0.8

    n_comp <- length(compartments)
    if (n_comp == 0) {
      plot.new()
      title(main = "No compartments detected")
      return()
    }

    # Circular layout
    radius <- 4
    angles <- seq(0, 2 * pi, length.out = n_comp + 1)[-(n_comp + 1)]
    angles <- angles - angles[1] + pi / 2
    x_pos <- radius * cos(angles)
    y_pos <- radius * sin(angles)
    layout_df <- data.frame(compartment = compartments, x = x_pos, y = y_pos)

    # Elimination
    elim_comps <- unique(sapply(connections, function(c) if (is.na(c$to)) c$from else NULL))
    elim_comps <- elim_comps[!sapply(elim_comps, is.null)]

    arrow_segments <- list()
    arrow_heads <- list()
    labels <- list()
    label_tracker <- list()

    # Bidirectional detection
    pair_keys <- data.frame(
      original = sapply(connections, function(c) paste(c(c$from, c$to), collapse = "-")),
      sorted = sapply(connections, function(c) paste(sort(c(c$from, c$to)), collapse = "-"))
    )
    dup_table <- table(pair_keys$sorted)
    duplicates <- pair_keys$original[which(pair_keys$sorted %in% names(dup_table[dup_table > 1]))]

    for (conn in connections) {
      from <- as.character(conn$from)
      to <- as.character(conn$to)
      if (is.na(to)) next

      from_pos <- layout_df |> filter(compartment == from)
      to_pos <- layout_df |> filter(compartment == to)

      key <- paste(sort(c(from, to)), collapse = "-")
      offset <- if (key %in% duplicates) 0.25 else 0

      dx <- to_pos$x - from_pos$x
      dy <- to_pos$y - from_pos$y
      len <- sqrt(dx^2 + dy^2)
      norm_dx <- dx / len
      norm_dy <- dy / len
      perp_x <- -norm_dy
      perp_y <- norm_dx

      # Adjust start/end for box edges
      edge_dx <- box_width / 2 * norm_dx
      edge_dy <- box_height / 2 * norm_dy

      x1 <- from_pos$x + offset * perp_x + edge_dx
      y1 <- from_pos$y + offset * perp_y + edge_dy
      x2 <- to_pos$x + offset * perp_x - edge_dx
      y2 <- to_pos$y + offset * perp_y - edge_dy

      arrow_segments[[length(arrow_segments) + 1]] <- data.frame(
        x = x1, y = y1, xend = x2, yend = y2, color = "black"
      )

      # Arrowhead at 2/3
      frac <- 2 / 3
      xm <- x1 + frac * (x2 - x1)
      ym <- y1 + frac * (y2 - y1)
      perp_x_head <- -norm_dy * 0.10
      perp_y_head <- norm_dx * 0.10

      arrow_heads[[length(arrow_heads) + 1]] <- data.frame(
        x = c(xm - perp_x_head, xm + perp_x_head, xm + norm_dx * 0.3),
        y = c(ym - perp_y_head, ym + perp_y_head, ym + norm_dy * 0.3),
        group = paste0("arrow", length(arrow_heads) + 1),
        fill = "black"
      )

      if (!is.null(conn$coeff)) {
        key_xy <- paste(round((x1 + x2) / 2, 2), round((y1 + y2) / 2, 2))
        if (is.null(label_tracker[[key_xy]])) label_tracker[[key_xy]] <- 0
        vertical_offset <- 0.25 * label_tracker[[key_xy]]
        label_tracker[[key_xy]] <- label_tracker[[key_xy]] + 1

        mx <- (x1 + x2) / 2
        my <- (y1 + y2) / 2 - vertical_offset

        labels[[length(labels) + 1]] <- data.frame(
          x = mx, y = my, label = conn$coeff,
          color = "white", text_color = "black"
        )
      }
    }

    seg_df <- bind_rows(arrow_segments)
    head_df <- bind_rows(arrow_heads)
    label_df <- bind_rows(labels)

    elim_triangles <- layout_df |>
      filter(compartment %in% elim_comps) |>
      mutate(x = x - 0.4, y = y + 0.2)

    p <- ggplot()

    if (nrow(seg_df) > 0) { # we have connections
      p <- p + geom_segment(
        data = seg_df,
        aes(x = x, y = y, xend = xend, yend = yend, color = color),
        linewidth = 0.7, show.legend = FALSE
      ) +
        geom_polygon(
          data = head_df,
          aes(x = x, y = y, group = group, fill = fill),
          color = NA, show.legend = FALSE
        )
    }

    p <- p + geom_rect(
      data = layout_df,
      aes(
        xmin = x - box_width / 2, xmax = x + box_width / 2,
        ymin = y - box_height / 2, ymax = y + box_height / 2
      ),
      fill = "grey80", color = "black"
    ) +

      geom_label(
        data = layout_df,
        aes(x = x, y = y + 0.15, label = compartment), fill = NA,
        color = "black", fontface = "bold", size = 7, linewidth = NA
      ) +

      geom_point(
        data = elim_triangles,
        aes(x = x, y = y),
        color = "black", shape = 2, size = 4
      )

    if (nrow(label_df) > 0) {
      p <- p + geom_label(
        data = label_df,
        aes(x = x, y = y, label = label),
        fill = label_df$color,
        color = label_df$text_color,
        fontface = "bold",
        size = 4,
        show.legend = FALSE,
        linewidth = NA
      )
    }
    if (length(outputs) > 0) {
      out_df <- bind_rows(lapply(outputs, function(out) {
        comp <- out$compartment
        if (is.null(comp)) {
          return(data.frame(x = NA, y = NA, label = NA))
        }
        txt <- paste0("y[", out$output_num, "]")
        pos <- layout_df |> filter(compartment == comp)
        data.frame(x = pos$x, y = pos$y - 0.2, label = txt)
      }))
      if (any(is.na(out_df$x))) {
        missing_out <- as.character(which(is.na(out_df$x)))
        cli::cli_warn(c("!" = "{?This/These} output equation{?s} did not contain a parsable compartment number on the right side of the equation and {?was/were} not plotted: {missing_out}."))
        out_df <- out_df |> filter(!is.na(x))
      } else {
        p <- p + geom_label(
          data = out_df,
          aes(x = x, y = y, label = label),
          color = "black",
          fill = NA,
          fontface = "bold",
          size = 3,
          linewidth = 0
        )
      }
    }

    p <- p +
      coord_fixed() +
      xlim(range(layout_df$x) + c(-1.5, 1.5)) +
      ylim(range(layout_df$y) + c(-1.5, 1.5)) +
      theme_void() +
      ggtitle("Structural model") +
      scale_color_identity() +
      scale_fill_identity()

    return(p)
  }

  ##### FUNCTION CALLS

  # equations <- parse_equations(this_model)
  # Expand and distribute equations

  # Lowercase the code but not the labels inside `[...]`, which keep their
  # case (`x[Gut]`, `y[CP]`), as in the model and its simulation output.
  lower_outside_brackets <- function(txt) {
    vapply(txt, function(line) {
      pieces <- regmatches(line, gregexpr("\\[[^]]*\\]", line), invert = NA)[[1]]
      outside <- seq(1, length(pieces), by = 2)
      pieces[outside] <- tolower(pieces[outside])
      paste(pieces, collapse = "")
    }, character(1), USE.NAMES = FALSE)
  }
  expanded_equations <- purrr::map(as.list(parse(text = lower_outside_brackets(eqns))), expand_distribute)
  outputs <- parse_output_equations(as.list(parse(text = lower_outside_brackets(outs))))
  out_comp <- map_chr(outputs, function(o) {
    if (!is.null(o$compartment)) {
      as.character(o$compartment)
    } else {
      "unknown"
    }
  })
  result <- extract_connections(expanded_equations)
  elim_count <- sum(sapply(result$connections, function(c) is.na(c$to)))
  elim_coeff <- map_chr(result$connections, function(c) if (is.na(c$to)) c$coeff else NA) |> keep(~ !is.na(.))

  cli::cli_h1("Model elements")
  cli::cli_text("{length(result$compartments)} compartments")
  cli::cli_text("{length(result$connections)} connections, of which {elim_count} {?is an elimination/are eliminations}: {elim_coeff}")
  cli::cli_text("{length(outputs)} output{?s} in compartment{?s} {unique(out_comp)}")


  p <- create_plot(result$connections, result$compartments, outputs)
  if (print) print(p)

  return(
    invisible(list(
      p = p,
      connections = result$connections,
      compartments = result$compartments,
      outputs = outputs
    ))
  )
}
