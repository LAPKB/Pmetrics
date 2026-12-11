# Input and output labels -------------------------------------------------
#
# PMcore and pharmsol identify dose inputs (`INPUT`) and output equations
# (`OUTEQ`) by *label*: a string matched by exact name, never by position. A
# numeric label is a plain name, so `"1"` matches output `1`, while `"01"` is a
# different label. Every R object therefore stores `input` and `outeq` as
# character. Comparisons such as `outeq == 1` still work through R's coercion,
# but a label must never be used as an index (`x[outeq]`, `1:max(outeq)`).

# Coerce a column of input or output identifiers to character labels.
# Numbers are written without a trailing `.0` or scientific notation, blanks
# become NA, and factors are read by their level.
pm_label_col <- function(x) {
  if (is.null(x)) {
    return(x)
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.numeric(x) || is.logical(x)) {
    out <- rep(NA_character_, length(x))
    ok <- !is.na(x)
    # Each number on its own, with full precision, so 1.5 stays "1.5" and a
    # long number is not rounded to a shared width.
    out[ok] <- vapply(as.numeric(x[ok]), function(v) {
      format(v, digits = 15, trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
    }, character(1))
    x <- out
  }
  x <- trimws(as.character(x))
  x[!is.na(x) & (x == "" | x == ".")] <- NA_character_
  # pharmsol reads an integer written with a zero fraction ("1.0", "2.00") as
  # the integer label; "01" and "1.5" stay as they are.
  zero_fraction <- !is.na(x) & grepl("^[0-9]+\\.0*$", x)
  x[zero_fraction] <- sub("\\..*$", "", x[zero_fraction])
  x
}

# Unique labels in display order: numeric-looking labels first, in numeric order
# ("2" before "10"), then the others alphabetically. For legends, loops and
# summaries only; the order carries no meaning for the backend.
pm_sort_labels <- function(x) {
  if (length(x) == 0) {
    return(character(0))
  }
  x <- unique(pm_label_col(x))
  x <- x[!is.na(x)]
  n <- suppressWarnings(as.numeric(x))
  x[order(is.na(n), n, x)]
}

# The distinct output (or input) labels present in a vector, in display order.
pm_output_labels <- function(x) {
  pm_sort_labels(x)
}

# Resolve a user-supplied `outeq` (or `input`) selection against the labels
# that exist. NULL selects the first available label. Unknown labels abort with
# the list of labels that can be used.
pm_resolve_labels <- function(selection, available, arg = "outeq", call = rlang::caller_env(),
                              order = NULL) {
  available <- pm_order_labels(available, order)
  if (is.null(selection) || length(selection) == 0) {
    if (length(available) == 0) {
      return(character(0))
    }
    return(available[1])
  }
  selection <- unique(pm_label_col(selection))
  selection <- selection[!is.na(selection)]
  unknown <- setdiff(selection, available)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "x" = "{.arg {arg}} {.val {unknown}} {?is/are} not present.",
        "i" = "Available label{?s}: {.val {available}}."
      ),
      call = call
    )
  }
  selection
}

# Unique labels in the model's declared order (`order`, e.g. its outputs),
# followed by any others in pm_sort_labels() order. With no model order this is
# pm_sort_labels(). Numbered labels always come first, in numeric order.
pm_order_labels <- function(x, order = NULL) {
  x <- pm_sort_labels(x)
  if (length(order) == 0) {
    return(x)
  }
  # Numbered labels keep numeric order ("1" before "2", whatever the model
  # declares first); named labels follow the model.
  numbered <- grepl("^[0-9]+$", x)
  named <- x[!numbered]
  order <- as.character(order)
  c(x[numbered], order[order %in% named], named[!named %in% order])
}

# The output labels of the model behind a simulation or result, in declaration
# order, or NULL when no model is attached.
pm_model_outputs_of <- function(x) {
  model <- tryCatch(x$model, error = function(e) NULL)
  if (!inherits(model, "PM_model")) {
    return(NULL)
  }
  tryCatch(model_output_labels(model), error = function(e) NULL)
}

# The input labels of the model behind a simulation or result, in the order the
# model first uses them, or NULL when no model is attached.
pm_model_inputs_of <- function(x) {
  model <- tryCatch(x$model, error = function(e) NULL)
  if (!inherits(model, "PM_model")) {
    return(NULL)
  }
  tryCatch({
    if (!is.null(model$model_list$routes)) {
      unique(as.character(model$model_list$routes))
    } else {
      unique(c(
        eqn_route_inputs(model$arg_list$eqn, "bolus"),
        eqn_route_inputs(model$arg_list$eqn, "infusion")
      ))
    }
  }, error = function(e) NULL)
}

# Label of the output an error model in a legacy (slot-indexed) result applied
# to. Results written before PMcore 0.30 stored outputs as 0-based slots; they
# are shifted to the 1-based numbers the user wrote in the model and returned as
# labels. Use only for results whose files predate labels.
pm_legacy_outeq <- function(x) {
  pm_label_col(normalize_engine_index(x))
}

# Shift 0-based engine slots to 1-based numbers. Legacy results only.
normalize_engine_index <- function(x) {
  if (length(x) == 0 || all(is.na(x))) {
    return(x)
  }
  x <- suppressWarnings(as.numeric(as.character(x)))
  if (min(x, na.rm = TRUE) == 0) {
    return(x + 1)
  }

  x
}

# TRUE when a `settings.json` error-model set is keyed by output label (PMcore
# 0.30 and later) rather than stored as a slot-indexed array.
pm_error_models_are_labelled <- function(models) {
  !is.null(names(models)) && all(nzchar(names(models)))
}

# One row per error model, with the output label it applies to, its type and its
# assay error polynomial coefficients.
#
# `models` is the `errormodels$models` element of `settings.json`. Current
# results key it by output label. Legacy results stored a slot-indexed array,
# sometimes with a leading "None" placeholder; those are aligned with the
# outputs observed in the data (`observed_outeq`) and converted to labels.
decode_error_model_rows <- function(models, observed_outeq = NULL) {
  empty <- tibble::tibble(
    outeq = character(),
    type = character(),
    c0 = numeric(),
    c1 = numeric(),
    c2 = numeric(),
    c3 = numeric()
  )
  if (length(models) == 0) {
    return(empty)
  }

  decode_one_model <- function(model, outeq) {
    if (is.character(model) && length(model) == 1) {
      return(tibble::tibble(
        outeq = outeq,
        type = model,
        c0 = 0,
        c1 = 0,
        c2 = 0,
        c3 = 0
      ))
    }

    model_type <- names(model)[[1]]
    model_data <- model[[1]]
    poly <- purrr::pluck(model_data, "poly")

    tibble::tibble(
      outeq = outeq,
      type = model_type,
      c0 = as.numeric(purrr::pluck(poly, "c0", .default = 0)),
      c1 = as.numeric(purrr::pluck(poly, "c1", .default = 0)),
      c2 = as.numeric(purrr::pluck(poly, "c2", .default = 0)),
      c3 = as.numeric(purrr::pluck(poly, "c3", .default = 0))
    )
  }

  if (pm_error_models_are_labelled(models)) {
    rows <- purrr::imap(models, function(model, label) decode_one_model(model, label))
    rows <- dplyr::bind_rows(rows)
    # Display order, independent of the JSON key order.
    return(rows[match(pm_sort_labels(rows$outeq), rows$outeq), ])
  }

  # Legacy slot-indexed array.
  models <- as.list(models)
  observed_outeq <- normalize_engine_index(observed_outeq)
  observed_outeq <- sort(unique(observed_outeq[!is.na(observed_outeq)]))

  if (length(observed_outeq) == 0) {
    rows <- purrr::imap(models, function(model, idx) decode_one_model(model, as.character(idx)))
    return(dplyr::bind_rows(rows))
  }

  shift <- length(models) - max(observed_outeq, na.rm = TRUE)
  if (!(shift %in% c(0L, 1L))) {
    shift <- 0L
  }

  model_indices <- observed_outeq + shift
  if (any(model_indices < 1L | model_indices > length(models))) {
    model_indices <- observed_outeq
  }

  rows <- purrr::map2(model_indices, observed_outeq, function(model_idx, out_idx) {
    decode_one_model(models[[model_idx]], pm_label_col(out_idx))
  })
  dplyr::bind_rows(rows)
}
