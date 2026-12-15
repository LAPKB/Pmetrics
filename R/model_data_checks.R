# Checks that a data set agrees with a model before it reaches the backend.
#
# The backend binds covariates by name. When the data and the model disagree it
# fails with a raw panic, so `PM_model$fit()` and `PM_model$sim()` run these
# checks first. INPUT/OUTEQ labels and route kinds are checked by
# `pm_data_label_problems()`.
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

# Largest gap, over subjects and occasions, between the end of the last dose (including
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
  # The backend extends each occasion's grid separately, and an EVID 4 row
  # starts a new occasion, so the gap is taken per subject and occasion.
  occasion <- stats::ave(as.numeric(data$evid %in% 4), data$id, FUN = cumsum)
  gaps <- vapply(split(seq_len(nrow(data)), list(data$id, occasion), drop = TRUE), function(rows) {
    d <- rows[is_dose[rows]]
    o <- rows[is_obs[rows]]
    if (length(o) == 0) {
      return(0)
    }
    # without a dose (e.g. a decay set up in `ini`) the grid starts at zero
    last_dose <- if (length(d) == 0) 0 else max(dose_end[d])
    max(time[o]) - last_dose
  }, numeric(1))
  max(0, gaps)
}
