# Static analysis helpers for Pmetrics model blocks.
#
# These functions inspect the R expressions written inside model blocks (e.g.
# `eqn`, `out`, `lag`, `fa`, `ini`) to infer structural information such as the
# number of compartments and outputs, the maximum indices used, and reserved
# name conflicts. They operate purely on the R abstract syntax tree; models are
# rendered to the pharmsol DSL by `model_to_dsl()` (see `model_dsl.R`) and
# compiled just-in-time by the Rust backend.

# Size of a dense vector needed to hold indices up to `max_index` (1-based
# indices, so a maximum index of `n` needs `n + 1` slots to allow slot 0).
index_vector_size <- function(max_index) {
  if (max_index <= 0L) {
    return(1L)
  }

  max_index + 1L
}

# Largest literal index used to *read* any of `targets` (e.g. `x[3]` -> 3).
get_max_index <- function(fn_or_expr, targets) {
  targets <- tolower(targets)

  walk_expr <- function(expr) {
    if (is.call(expr) && identical(expr[[1]], as.name("["))) {
      target_name <- tolower(as.character(expr[[2]]))
      if (target_name %in% targets) {
        pm_check_single_index(expr)
        idx <- expr[[3]]
        if (is.numeric(idx) && length(idx) == 1) {
          return(as.integer(idx))
        }
      }
    }

    if (is.call(expr)) {
      return(max(vapply(as.list(expr), walk_expr, integer(1)), 0L))
    }

    0L
  }

  expr <- if (is.function(fn_or_expr)) body(fn_or_expr) else fn_or_expr
  walk_expr(expr)
}

# Sorted, unique literal indices *assigned* to any of `targets`
# (e.g. `dx[2] <- ...` -> 2).
get_assignment_indices <- function(fn_or_expr, targets) {
  targets <- tolower(targets)
  found <- integer(0)

  walk_expr <- function(expr) {
    if (!is.call(expr)) {
      return(invisible(NULL))
    }

    if (identical(expr[[1]], as.name("<-")) || identical(expr[[1]], as.name("="))) {
      lhs <- expr[[2]]
      if (is.call(lhs) && identical(lhs[[1]], as.name("["))) {
        target_name <- tolower(as.character(lhs[[2]]))
        idx <- lhs[[3]]
        if (target_name %in% targets && is.numeric(idx) && length(idx) == 1) {
          found <<- c(found, as.integer(idx))
        }
      }
    }

    lapply(as.list(expr), walk_expr)
    invisible(NULL)
  }

  expr <- if (is.function(fn_or_expr)) body(fn_or_expr) else fn_or_expr
  walk_expr(expr)
  sort(unique(found))
}

# Largest literal index assigned to any of `targets`.
get_max_assignment_index <- function(fn_or_expr, targets) {
  found <- get_assignment_indices(fn_or_expr, targets)
  if (length(found) == 0) {
    return(0L)
  }
  max(found)
}

# TRUE if any of `targets` is indexed with a non-literal (dynamic) index, e.g.
# `x[i]`. Such models cannot have their dimensions inferred statically.
has_nonliteral_index <- function(fn_or_expr, targets) {
  targets <- tolower(targets)

  walk_expr <- function(expr) {
    if (is.call(expr) && identical(expr[[1]], as.name("["))) {
      target_name <- tolower(as.character(expr[[2]]))
      if (target_name %in% targets) {
        pm_check_single_index(expr)
        idx <- expr[[3]]
        # Inputs, outputs and compartments are indexed by label, which may
        # also be a bare name (`y[cp]`, `x[gut]`) or a string (`y["cp"]`).
        if (target_name %in% c(pm_label_targets(), "x", "dx") &&
          (is.symbol(idx) || (is.character(idx) && length(idx) == 1))) {
          return(FALSE)
        }
        return(!(is.numeric(idx) && length(idx) == 1))
      }
    }

    if (is.call(expr)) {
      return(any(vapply(as.list(expr), walk_expr, logical(1))))
    }

    FALSE
  }

  expr <- if (is.function(fn_or_expr)) body(fn_or_expr) else fn_or_expr
  walk_expr(expr)
}

# Count the number of distinct indexed targets assigned to `assign` (e.g. how
# many `dx[...]` or `y[...]` equations a block defines). An index assigned more
# than once, such as `y[1]` in both branches of an `if`, counts once.
get_assignments <- function(fn, assign) {
  collect_targets <- function(expr) {
    if (is.call(expr)) {
      if (identical(expr[[1]], as.name("<-")) || identical(expr[[1]], as.name("="))) {
        lhs <- expr[[2]]
        # Check if lhs is an indexing call (i.e., assign[...] <- ...)
        if (is.call(lhs) && identical(lhs[[1]], as.name("["))) {
          target_name <- as.character(lhs[[2]])
          if (tolower(target_name) == tolower(assign)) {
            index <- paste(vapply(as.list(lhs)[-(1:2)], function(e) paste(deparse(e), collapse = ""), character(1)), collapse = ",")
            return(c(index, collect_targets(expr[[3]])))
          }
        }
        return(c(collect_targets(expr[[2]]), collect_targets(expr[[3]])))
      } else {
        return(unlist(lapply(as.list(expr), collect_targets)))
      }
    }
    character(0)
  }

  if (!is.function(fn)) {
    return(0L)
  }
  length(unique(collect_targets(body(fn))))
}

# Names the pharmsol DSL (0.31) reserves: its keywords and every built-in
# function. A parameter, covariate or variable with one of these names is
# rejected by the Rust compiler, so we catch it in R with a clearer message.
pm_dsl_reserved_names <- function() {
  c(
    # keywords
    "bioavailability", "carry_forward", "ddt", "lag", "linear", "locf",
    "noise", "rate", "time",
    # math functions
    "abs", "ceil", "cos", "effect50", "exp", "floor", "ifelse", "ln", "log",
    "log10", "log2", "logit", "max", "min", "pow", "round", "sigmoid", "sin",
    "sqrt", "tan", "tanh",
    # utility functions
    "estimate_effect_2", "estimate_effect_3",
    # words the DSL lexer reads as keywords
    "model", "kind", "ode", "analytical", "sde", "parameters", "constants",
    "covariates", "states", "routes", "derive", "dynamics", "outputs", "init",
    "drift", "diffusion", "particles", "if", "else", "for", "in", "let",
    "true", "false"
  )
}

# Detect use of reserved engine names (e.g. `x`, `dx`, `b`, `rateiv`) as
# user-defined variables in model blocks.
reserved_name_conflicts <- function(blocks) {
  reserved <- c(
    "t",
    "x",
    "dx",
    "p",
    "b",
    "bolus",
    "r",
    "rateiv",
    "cov",
    "y",
    pm_dsl_reserved_names()
  )

  # Error models carry no user variable names; R6 objects cannot be scanned.
  if (!is.null(names(blocks))) {
    blocks <- blocks[!names(blocks) %in% c("err", "solver")]
  }

  conflicts <- purrr::map(blocks, \(b) {
    purrr::map_chr(reserved, \(r) {
      if (is.function(b)) {
        b <- func_to_char(b)
      }
      if (is.list(b)) {
        b <- names(b)
        con_match <- stringr::str_detect(tolower(b), glue::glue("^\\b{r}\\b")) # stand alone
      } else {
        con_match <- stringr::str_detect(tolower(b), glue::glue("^{r}\\s+[=<]")) # assignment in function
      }

      if (any(con_match)) {
        return(r)
      } else {
        return(NA_character_)
      }
    })
  }) |>
    unlist() |>
    purrr::discard(\(d) is.na(d)) |>
    unique()

  return(conflicts)
}
