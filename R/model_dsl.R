# R-to-DSL emitter for Pmetrics models (pharmsol DSL).
#
# ---------------------------------------------------------------------------
# Overview
# ---------------------------------------------------------------------------
# Historically, Pmetrics translated model blocks into Rust source code that was
# compiled with `cargo` into a shared library. As of the pharmsol DSL backend,
# models are instead emitted as a small text description in the pharmsol DSL and
# JIT-compiled at run time inside the `pm_rs` Rust library. This removes the need
# for a Rust toolchain on the user's machine.
#
# This file converts the R model definition (stored in `model$arg_list`) into the
# pharmsol DSL "authoring shorthand". The DSL expression grammar is very close to
# R: mathematical functions use call syntax (`exp(x)`, `ln(x)`, `sqrt(x)`), the
# `^` operator is supported for powers, and `&&`/`||` are used for logical AND/OR.
#
# Naming conventions used by the emitter:
#   * States   `x[i]`            -> `x{i}`          (declared in `states = ...`)
#   * Outputs  `Y[k]` / `y[k]`   -> `out(k)`        (declared in `outputs = ...`)
#   * ODE inputs `b[j]`/`bolus[j]` -> `bolus(j)`       (RHS term)
#                `rateiv[j]`/`r[j]`-> `infusion(j)`    (RHS term)
#   * Params / covariates keep their (lower-cased) names.
#
# pharmsol identifies routes and outputs by label, matched by exact name. The
# label is the index as written: `y[1]` declares output `1` and `y[cp]` declares
# output `cp`, matching data `OUTEQ = 1` and `OUTEQ = cp` (see
# `pm_index_label()`). The data's `INPUT`/`OUTEQ` values reach the backend
# unchanged.
#
# ODE inputs and scales remain on the derivative RHS. The DSL infers their routes
# and lowers them into the existing simulator machinery. Analytical models keep
# explicit route declarations and route properties.
# ---------------------------------------------------------------------------

# The set of DSL intrinsic functions and how R names map to them. R names that
# are not present here (e.g. hyperbolic or inverse-trigonometric functions) are
# not currently expressible in the DSL and trigger an informative error.
dsl_function_map <- function() {
  c(
    abs = "abs", exp = "exp", sqrt = "sqrt",
    ln = "ln", log = "ln", log10 = "log10", log2 = "log2",
    sin = "sin", cos = "cos", tan = "tan",
    floor = "floor", ceiling = "ceil", round = "round",
    max = "max", min = "min"
  )
}

# Runtime-only effect functions provided by pharmsol, with their required
# argument counts. Pmetrics validates the arity here so a wrong call is
# reported against the R expression rather than against generated DSL text.
dsl_effect_functions <- function() {
  c(estimate_effect_2 = 5L, estimate_effect_3 = 10L)
}

# The documented signature of each runtime effect function, used in messages.
dsl_effect_signature <- function() {
  c(
    estimate_effect_2 = "estimate_effect_2(u, v, alpha, h1, h2)",
    estimate_effect_3 = "estimate_effect_3(a, b, c, alpha12, alpha13, alpha23, alpha123, h1, h2, h3)"
  )
}

# Function names that used to exist with different arguments. They get a
# migration message instead of a generic "unsupported function" error, because
# the replacement changes the *meaning* of the call rather than just its name.
dsl_legacy_functions <- function() {
  c(
    get_e2 = paste(
      "Replace {.code get_e2(a, b, w, h1, h2, alpha_s)} with",
      "{.code estimate_effect_2(a, b, alpha_s, h1, h2)}."
    ),
    get_e3 = paste(
      "Replace the six-argument {.code get_e3} call with",
      "{.code estimate_effect_3(a, b, c, alpha12, alpha13, alpha23, alpha123, h1, h2, h3)}."
    )
  )
}

# The name of the function a call invokes, or NULL when the head is not a plain
# symbol. `base::exp(x)` is a call whose *head* is another call, and
# `as.character()` on that head returns several elements, so comparing it to a
# string raised a base R error instead of a model diagnostic.
dsl_call_head <- function(expr) {
  if (!is.call(expr)) {
    return(NULL)
  }
  head <- expr[[1]]
  if (is.symbol(head)) as.character(head) else NULL
}

# One-line rendering of an R expression, used to quote the user's own code in
# diagnostics instead of generated DSL text.
dsl_expr_label <- function(expr) {
  paste(deparse(expr, width.cutoff = 500L), collapse = " ")
}

# The numeric value of a literal, or NULL when the expression is not one. A
# negative literal is a call to `-` in R's parse tree, so `round(x, -1)` is
# recognised here rather than being rejected as a non-literal.
dsl_literal_number <- function(expr) {
  if (is.numeric(expr) && length(expr) == 1 && is.finite(expr)) {
    return(as.numeric(expr))
  }
  if (is.call(expr) && length(expr) == 2L && identical(expr[[1]], as.name("-")) &&
    is.numeric(expr[[2]]) && length(expr[[2]]) == 1 && is.finite(expr[[2]])) {
    return(-as.numeric(expr[[2]]))
  }
  NULL
}

# Abort with a message that names the unsupported call and what to write
# instead. Every rejection in this file goes through this helper so the wording
# stays consistent and always carries a fix. `reason` and `fix` are plain text:
# braces in them are escaped so cli shows them literally.
dsl_literal <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

dsl_unsupported <- function(expr, reason, fix = NULL) {
  bullets <- c("x" = paste0(dsl_literal(reason), " {.code {dsl_expr_label(expr)}}"))
  if (!is.null(fix)) bullets <- c(bullets, "i" = dsl_literal(fix))
  cli::cli_abort(bullets, call = NULL)
}

# Turn a backend DSL diagnostic into one that points at the user's model. The
# backend reports positions in generated text; `rendered$src` records the R
# statement behind each generated line, so the message can quote that instead.
dsl_error_bullets <- function(message, rendered) {
  core <- sub("^.*?error\\[DSL[0-9]+\\]:\\s*", "", message)
  # Keep the first line only: the rest is the generated-source caret diagram.
  core <- trimws(sub("\\n.*$", "", core))
  if (!nzchar(core)) {
    core <- trimws(message)
  }

  bullets <- c("x" = dsl_literal(core))

  line <- NA_integer_
  found <- regmatches(message, regexpr("line ([0-9]+)", message))
  if (length(found) == 1L && nzchar(found)) {
    line <- as.integer(sub("^line ", "", found))
  }
  origin <- NA_character_
  if (!is.na(line) && line >= 1L && line <= length(rendered$src)) {
    origin <- rendered$src[[line]]
  }

  if (!is.na(origin) && nzchar(origin)) {
    bullets <- c(bullets, "i" = dsl_literal(sprintf("From your model, %s", origin)))
  }
  c(
    bullets,
    "i" = "Check the block this line came from for an undeclared name, a duplicate assignment, or a value that is not a number."
  )
}

# ---------------------------------------------------------------------------
# Render context
# ---------------------------------------------------------------------------
# Rendering carries a context so an expression can introduce helper derived
# values when the DSL cannot express an R construct in place. Helpers are
# emitted as ordinary derived assignments immediately before the statement that
# needs them, which keeps R's meaning without teaching the backend new syntax.

dsl_ctx <- function(used = character(0)) {
  ctx <- new.env(parent = emptyenv())
  ctx$used <- unique(c(used, dsl_language_words()))
  ctx$index <- 0L
  ctx$hoist <- list()
  ctx
}

# Words the DSL treats specially, so a generated helper can never shadow them.
dsl_language_words <- function() {
  c(
    "model", "kind", "ode", "analytical", "sde", "parameters", "constants",
    "covariates", "states", "routes", "derive", "dynamics", "outputs", "init",
    "drift", "diffusion", "particles", "if", "else", "for", "in", "let",
    "true", "false"
  )
}

# A helper name that cannot collide with anything the model already uses.
dsl_fresh_temp <- function(ctx) {
  repeat {
    ctx$index <- ctx$index + 1L
    name <- sprintf("_pmt%d", ctx$index)
    if (!name %in% ctx$used) {
      ctx$used <- c(ctx$used, name)
      return(name)
    }
  }
}

# Emit `code` as a derived helper and return the helper's name.
dsl_hoist_code <- function(ctx, code) {
  name <- dsl_fresh_temp(ctx)
  ctx$hoist[[length(ctx$hoist) + 1L]] <- list(name = name, code = code)
  name
}

# Render `expr` into a helper derived value and return its name.
dsl_hoist <- function(ctx, expr, allow_if = TRUE) {
  dsl_hoist_code(ctx, expr_to_dsl(expr, ctx, allow_if = allow_if))
}

# Consume the helpers accumulated while rendering one statement, labelled with
# the statement they belong to.
dsl_take_hoists <- function(ctx, src = NA_character_) {
  hoists <- ctx$hoist
  ctx$hoist <- list()
  dsl_lines(
    vapply(hoists, function(h) sprintf("%s = %s", h$name, h$code), character(1)),
    rep(src, length(hoists))
  )
}

# ---------------------------------------------------------------------------
# Emitted lines and provenance
# ---------------------------------------------------------------------------
# Generated source is carried as a small value type that keeps every line and
# the R statement it came from together, so they cannot drift apart. Emitters
# concatenate parts with `dsl_c()` instead of `c()`; plain strings are accepted
# and count as having no origin (headers, separators, generated declarations).

dsl_lines <- function(text = character(0), src = NA_character_) {
  text <- as.character(text)
  src <- if (length(src) == 1L) rep(as.character(src), length(text)) else as.character(src)
  if (length(src) != length(text)) {
    cli::cli_abort(
      "internal error: {length(text)} generated line{?s} but {length(src)} source label{?s}",
      call = NULL
    )
  }
  structure(list(text = text, src = src), class = "dsl_lines")
}

dsl_text <- function(x) {
  if (inherits(x, "dsl_lines")) x$text else as.character(x)
}

dsl_src <- function(x) {
  if (inherits(x, "dsl_lines")) x$src else rep(NA_character_, length(dsl_text(x)))
}

dsl_c <- function(...) {
  parts <- list(...)
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0L) {
    return(dsl_lines())
  }
  dsl_lines(
    unlist(lapply(parts, dsl_text), use.names = FALSE),
    unlist(lapply(parts, dsl_src), use.names = FALSE)
  )
}

# Human-readable origin of a statement, used in diagnostics. `where` is the
# "(file:line)" suffix when R kept source references for the model.
dsl_statement_label <- function(block, expr, where = "") {
  sprintf("%s%s: %s", block, where, dsl_expr_label(expr))
}

# "(file.R:12)" for a source reference, or "" when R did not keep one. A plain
# `Rscript` run has keep.source = FALSE, so models defined there have no line
# information; the diagnostic is still complete without it.
dsl_source_where <- function(ref, srcfile = NULL) {
  if (is.null(ref)) {
    return("")
  }
  file <- attr(ref, "srcfile")
  if (is.null(file)) {
    file <- srcfile
  }
  line <- suppressWarnings(as.integer(ref[[1L]]))
  if (is.null(file) || length(line) != 1L || is.na(line)) {
    return("")
  }
  name <- tryCatch(file$filename, error = function(e) NULL)
  if (is.null(name) || length(name) != 1L || !nzchar(name) || identical(name, "<text>")) {
    return("")
  }
  sprintf(" (%s:%d)", basename(name), line)
}

# Does this expression reference a dose input anywhere?
dsl_expr_has_route <- function(expr) {
  length(eqn_route_inputs(expr, "bolus")) > 0L ||
    length(eqn_route_inputs(expr, "infusion")) > 0L
}

# A dose input inside a conditional has no meaning: the route is inferred from
# the derivative RHS, and conditional dosing is not a supported event model.
# Report it against the user's expression instead of letting the helper hoist
# the input out of the derivative where it would silently stop being a dose.
dsl_check_conditional_routes <- function(expr) {
  if (is.call(expr)) {
    head <- dsl_call_head(expr)
    if (!is.null(head) && head %in% c("if", "ifelse") && dsl_expr_has_route(expr)) {
      cli::cli_abort(
        c(
          "x" = "A dose input cannot be inside a conditional: {.code {dsl_expr_label(expr)}}.",
          "i" = "Put the conditional part in a derived value, then use one {.code bolus(input) * scale} term outside the conditional."
        ),
        call = NULL
      )
    }
    lapply(as.list(expr), dsl_check_conditional_routes)
  }
  invisible(NULL)
}

# Fold n-ary rendered arguments into the binary form the DSL provides.
dsl_fold_binary <- function(fn, codes) {
  acc <- codes[[1]]
  for (i in seq_along(codes)[-1]) {
    acc <- sprintf("%s(%s, %s)", fn, acc, codes[[i]])
  }
  acc
}

# R rounds halves to even; the DSL's `round` rounds halves away from zero. Emit
# R's rule explicitly rather than accept a different answer for exact halves.
dsl_round_helpers <- function(ctx, code, digits) {
  scaled <- if (digits == 0L) code else sprintf("(%s * 10.0^%d.0)", code, digits)
  value <- dsl_hoist_code(ctx, scaled)
  base <- dsl_hoist_code(ctx, sprintf("floor(%s)", value))
  rest <- dsl_hoist_code(ctx, sprintf("%s - %s", value, base))
  # The conditional has to be a statement of its own: the DSL rejects a
  # conditional wrapped in parentheses, so it cannot be scaled in place.
  rounded <- dsl_hoist_code(
    ctx,
    sprintf(
      "if (%s < 0.5) %s else if (%s > 0.5) %s + 1.0 else if (floor(%s / 2.0) * 2.0 == %s) %s else %s + 1.0",
      rest, base, rest, base, base, base, base, base
    )
  )
  if (digits == 0L) {
    return(rounded)
  }
  dsl_hoist_code(ctx, sprintf("(%s / 10.0^%d.0)", rounded, digits))
}

# Format a non-integer double so it reads back as exactly the same value. R's
# default printing keeps 15 significant digits, which changes long literals
# (1.0000000000000002 would become 1).
dsl_format_number <- function(val) {
  s <- format(val, digits = 15)
  if (as.numeric(s) != val) {
    s <- sprintf("%.17g", val)
  }
  if (!grepl("[.eE]", s)) {
    s <- paste0(s, ".0")
  }
  s
}

# Put named arguments in R's order and drop the names, so `ifelse(c, no = a,
# yes = b)` and `log(base = 2, x = 8)` mean what they mean in R. Calls whose
# arguments the translator reads by position would otherwise be silently
# reordered.
dsl_match_args <- function(expr, op) {
  nms <- names(expr)
  if (is.null(nms) || all(!nzchar(nms[-1]))) {
    return(expr)
  }
  args <- as.list(expr[-1])
  arg_names <- nms[-1]
  formals <- dsl_formals(op)
  if (is.null(formals)) {
    # na.rm has no effect on the finite scalars a model computes.
    if (op %in% c("max", "min", "pmax", "pmin")) {
      keep <- is.na(pmatch(arg_names, "na.rm")) | !nzchar(arg_names)
      args <- args[keep]
      arg_names <- arg_names[keep]
    }
    if (any(nzchar(arg_names))) {
      dsl_unsupported(
        expr, sprintf("Named arguments cannot be used with %s():", op),
        "Pass the arguments by position."
      )
    }
    return(as.call(c(expr[[1]], unname(args))))
  }
  named <- nzchar(arg_names)
  # Exact names first, then unique partial names, as R matches them.
  idx <- rep(NA_integer_, length(arg_names))
  idx[named] <- match(arg_names[named], formals)
  partial <- named & is.na(idx)
  idx[partial] <- pmatch(arg_names[partial], formals[!formals %in% arg_names[named]])
  idx[partial] <- match(formals[!formals %in% arg_names[named]][idx[partial]], formals)
  if (any(named & is.na(idx)) || anyDuplicated(idx[named]) > 0L) {
    dsl_unsupported(
      expr, sprintf("These arguments do not match %s(%s):", op, paste(formals, collapse = ", ")),
      sprintf("Use the argument names %s, or pass the arguments by position.", paste(formals, collapse = ", "))
    )
  }
  slots <- vector("list", length(formals))
  filled <- rep(FALSE, length(formals))
  for (i in which(named)) {
    slots[idx[i]] <- list(args[[i]])
    filled[idx[i]] <- TRUE
  }
  for (i in which(!named)) {
    j <- which(!filled)[1]
    if (is.na(j)) {
      dsl_unsupported(expr, sprintf("Too many arguments for %s():", op))
    }
    slots[j] <- list(args[[i]])
    filled[j] <- TRUE
  }
  # Arguments can only be left out at the end; R's defaults apply there.
  last <- max(c(0L, which(filled)))
  if (last > 0L && !all(filled[seq_len(last)])) {
    dsl_unsupported(
      expr, sprintf("A required argument of %s() is missing:", op),
      sprintf("Write %s(%s).", op, paste(formals, collapse = ", "))
    )
  }
  as.call(c(expr[[1]], slots[seq_len(last)]))
}

# The argument names of a function the translator supports, in R's order, or
# NULL for functions whose arguments cannot be named (variadic max/min).
dsl_formals <- function(op) {
  one_arg <- c(
    "abs", "exp", "sqrt", "ln", "log10", "log2", "sin", "cos", "tan",
    "floor", "ceiling", "trunc", "sign"
  )
  if (op %in% one_arg) {
    return("x")
  }
  if (op %in% names(dsl_effect_signature())) {
    sig <- dsl_effect_signature()[[op]]
    inner <- sub("^[^(]*\\((.*)\\)$", "\\1", sig)
    return(trimws(strsplit(inner, ",")[[1]]))
  }
  switch(op,
    "ifelse" = c("test", "yes", "no"),
    "log" = c("x", "base"),
    "round" = c("x", "digits"),
    NULL
  )
}

# Convert a pure R expression (no assignments or blocks) to a DSL expression.
expr_to_dsl <- function(expr, ctx = NULL, allow_if = TRUE) {
  # Numeric literals: emit integers with a trailing `.0` so the DSL treats them
  # as floating point, matching the Rust transpiler's behaviour.
  if (is.numeric(expr) && length(expr) == 1 && is.na(expr)) {
    dsl_unsupported(
      expr, "Model expressions must be finite numbers, but this one is missing:",
      "Remove the missing value or replace it with a number."
    )
  }
  if (is.numeric(expr) && length(expr) == 1 && !is.finite(expr)) {
    dsl_unsupported(expr, "Model expressions must be finite numbers, but this one is not:", "Use a large finite value such as 1e30 instead of Inf or NaN.")
  }
  if (is.numeric(expr) && length(expr) == 1) {
    val <- expr
    if (is.finite(val) && val == floor(val) && abs(val) <= .Machine$integer.max) {
      return(sprintf("%d.0", as.integer(val)))
    }
    return(dsl_format_number(val))
  }
  # R's logical constants map to the DSL's boolean literals, which are valid in
  # conditions. They are not numbers, so the DSL rejects them as values.
  if (is.logical(expr) && length(expr) == 1) {
    if (is.na(expr)) {
      dsl_unsupported(
        expr, "Missing values cannot be used in a model:",
        "Remove the missing value or replace it with a number."
      )
    }
    return(if (expr) "true" else "false")
  }
  if (is.symbol(expr)) {
    name <- tolower(as.character(expr))
    # R's constant `pi` has no DSL counterpart; emit its value unless the model
    # declares a name of its own that would shadow it.
    if (identical(name, "pi") && (is.null(ctx) || !"pi" %in% ctx$used)) {
      return(dsl_format_number(pi))
    }
    return(name)
  }
  if (!is.call(expr)) {
    dsl_unsupported(expr, "This token cannot be used in a model expression:")
  }

  op <- dsl_call_head(expr)
  if (is.null(op)) {
    dsl_unsupported(
      expr, "This call cannot be translated:",
      "Use a plain function such as exp(x), and write arithmetic with operators."
    )
  }

  # `{ a }` is `a` in R; a braced value often appears in `if (c) { a } else { b }`.
  if (op == "{") {
    if (length(expr) == 2L) {
      return(expr_to_dsl(expr[[2]], ctx, allow_if = allow_if))
    }
    dsl_unsupported(
      expr, "A braced block used as a value must contain exactly one expression:",
      "Write if (cond) a else b, or assign the value in a statement of its own."
    )
  }
  if (op != "[") {
    expr <- dsl_match_args(expr, op)
  }

  # Indexing: x[i] -> x{i}. Only literal, positive integer indices are allowed.
  if (op == "[") {
    var <- tolower(as.character(expr[[2]]))
    pm_check_single_index(expr)
    # Indexing anything else used to be rewritten into a different identifier
    # (`p1[1]` became `p11`), which then failed as an unknown name.
    if (!var %in% c("x", "b", "bolus", "rateiv", "r")) {
      cli::cli_abort(
        c(
          "x" = "{.code {dsl_expr_label(expr)}} cannot be used as a value here.",
          "i" = "Inside an expression, only {.code x[i]} (a state) and {.code b[i]}/{.code bolus[i]}, {.code r[i]}/{.code rateiv[i]} (dose inputs) can be indexed.",
          "i" = "Assign to {.code lag[i]}, {.code fa[i]}, {.code dx[i]} or {.code y[i]} with a statement of its own."
        ),
        call = NULL
      )
    }
    idx <- pm_index_label(expr[[3]])
    if (is.null(idx)) {
      cli::cli_abort(c(
        "x" = "Dynamic (non-literal) indices are not supported: {.code {dsl_expr_label(expr)}}.",
        "i" = "Use literal indices such as {.code x[1]} or {.code x[gut]}."
      ), call = NULL)
    }
    if (var %in% c("b", "bolus", "rateiv", "r")) {
      term <- dsl_expr_label(expr)
      cli::cli_abort(c(
        "x" = "The dose input {.code {term}} is used in a way the model language cannot express.",
        "i" = "A dose input can only appear in a {.code dx[...]} equation, added as a term of its own, optionally multiplied or divided by a scale.",
        "i" = "For example {.code dx[1] <- ... + {term}}, {.code dx[1] <- ... + {term} * f}, or {.code dx[1] <- ... + {term} / 2}."
      ), call = NULL)
    }
    return(pm_state_ident(idx))
  }

  # R conditionals are expressions, but the DSL can only place one as a whole
  # assignment right-hand side. Anywhere else the value is hoisted into a
  # derived helper, so nested conditionals work exactly as they do in R.
  if (op %in% c("if", "ifelse")) {
    args <- as.list(expr[-1])
    if (length(args) != 3) {
      dsl_unsupported(
        expr, "Conditional expressions must include an else branch:",
        "Write if (cond) a else b."
      )
    }
    dsl_check_conditional_routes(expr)
    if (!allow_if) {
      if (is.null(ctx)) {
        dsl_unsupported(
          expr, "A conditional cannot be nested inside another expression:",
          "Assign it to a secondary variable first, for example tmp = if (cond) a else b."
        )
      }
      return(dsl_hoist(ctx, expr, allow_if = TRUE))
    }
    # Only the else branch may itself be a conditional (right-associative
    # else-if chains); nested conditionals in the condition or the then branch
    # are hoisted into helpers.
    cond <- expr_to_dsl(args[[1]], ctx, allow_if = FALSE)
    then_code <- expr_to_dsl(args[[2]], ctx, allow_if = FALSE)
    else_code <- expr_to_dsl(args[[3]], ctx, allow_if = TRUE)
    return(sprintf("if (%s) %s else %s", cond, then_code, else_code))
  }

  args <- as.list(expr[-1])
  a <- lapply(args, function(x) expr_to_dsl(x, ctx, allow_if = FALSE))

  # Legacy spellings carry a migration message, because the replacement changes
  # what the call means and not only its name.
  legacy <- dsl_legacy_functions()
  if (op %in% names(legacy)) {
    cli::cli_abort(
      c(
        "x" = "Unsupported function {.val {op}} in {.code {dsl_expr_label(expr)}}.",
        "i" = legacy[[op]],
        "i" = "The runtime computes w = alpha * u * v, so check that the value you used to pass as w followed the same convention."
      ),
      call = NULL
    )
  }

  # Runtime-only effect functions. Arity is checked here so a wrong call is
  # reported against the R expression rather than generated DSL text.
  effects <- dsl_effect_functions()
  if (op %in% names(effects)) {
    expected <- unname(effects[[op]])
    if (length(a) != expected) {
      cli::cli_abort(
        c(
          "x" = "{.fn {op}} takes {expected} arguments, but {.code {dsl_expr_label(expr)}} has {length(a)}.",
          "i" = "Write {.code {dsl_effect_signature()[[op]]}}.",
          "i" = "u and v are normalised exposures, alpha is the interaction coefficient, and h1/h2 are the Hill exponents."
        ),
        call = NULL
      )
    }
    return(sprintf("%s(%s)", op, paste(unlist(a), collapse = ", ")))
  }

  # pmin/pmax are elementwise in R; for the scalar expressions a model uses,
  # that is min/max. The DSL's min/max are binary while R's are variadic, and
  # trunc/sign are not DSL intrinsics at all.
  if (op %in% c("pmin", "pmax")) {
    if (length(a) < 2) {
      dsl_unsupported(expr, stringr::str_glue("{op} needs at least two arguments:"), stringr::str_glue("Write {op}(a, b)."))
    }
    return(dsl_fold_binary(if (op == "pmin") "min" else "max", a))
  }
  if (op %in% c("max", "min") && length(a) != 2) {
    if (length(a) == 1) {
      return(a[[1]])
    }
    if (length(a) == 0) {
      dsl_unsupported(expr, stringr::str_glue("{op} needs at least one argument:"))
    }
    return(dsl_fold_binary(op, a))
  }
  if (op == "trunc") {
    if (length(a) != 1) dsl_unsupported(expr, "trunc takes one argument:")
    value <- dsl_hoist_code(ctx, a[[1]])
    return(dsl_hoist_code(ctx, sprintf("if (%s < 0.0) ceil(%s) else floor(%s)", value, value, value)))
  }
  if (op == "sign") {
    if (length(a) != 1) dsl_unsupported(expr, "sign takes one argument:")
    value <- dsl_hoist_code(ctx, a[[1]])
    # Multiplying by zero keeps NaN propagating, as sign() does in R.
    return(dsl_hoist_code(ctx, sprintf(
      "if (%s < 0.0) -1.0 else if (%s > 0.0) 1.0 else (%s * 0.0)", value, value, value
    )))
  }
  if (op == "round") {
    if (length(a) == 1) {
      return(dsl_round_helpers(ctx, a[[1]], 0L))
    }
    digits <- if (length(args) >= 2) dsl_literal_number(args[[2]]) else NULL
    if (is.null(digits) || digits != floor(digits) || abs(digits) > 15) {
      dsl_unsupported(
        expr, "round needs a whole number of digits between -15 and 15:",
        "Write the number of digits literally, for example round(x, 2)."
      )
    }
    if (length(a) != 2) dsl_unsupported(expr, "round takes a value and an optional number of digits:")
    return(dsl_round_helpers(ctx, a[[1]], as.integer(digits)))
  }
  if (op == "log" && length(a) == 2) {
    # R's log(x, base); the DSL has no two-argument logarithm.
    return(sprintf("(ln(%s) / ln(%s))", a[[1]], a[[2]]))
  }

  fmap <- dsl_function_map()

  out <- switch(op,
    "(" = sprintf("(%s)", a[[1]]),
    "+" = if (length(a) == 1) sprintf("+(%s)", a[[1]]) else sprintf("%s + %s", a[[1]], a[[2]]),
    "-" = if (length(a) == 1) sprintf("-(%s)", a[[1]]) else sprintf("(%s) - (%s)", a[[1]], a[[2]]),
    "*" = sprintf("%s * %s", a[[1]], a[[2]]),
    "/" = sprintf("%s / %s", a[[1]], a[[2]]),
    "^" = sprintf("(%s)^(%s)", a[[1]], a[[2]]),
    "==" = sprintf("%s == %s", a[[1]], a[[2]]),
    "!=" = sprintf("%s != %s", a[[1]], a[[2]]),
    ">=" = sprintf("%s >= %s", a[[1]], a[[2]]),
    "<=" = sprintf("%s <= %s", a[[1]], a[[2]]),
    ">" = sprintf("%s > %s", a[[1]], a[[2]]),
    "<" = sprintf("%s < %s", a[[1]], a[[2]]),
    "&" = sprintf("%s && %s", a[[1]], a[[2]]),
    "&&" = sprintf("%s && %s", a[[1]], a[[2]]),
    "|" = sprintf("%s || %s", a[[1]], a[[2]]),
    "||" = sprintf("%s || %s", a[[1]], a[[2]]),
    "!" = sprintf("!(%s)", a[[1]]),
    {
      # Function call: look up in the DSL intrinsic map.
      if (op %in% names(fmap)) {
        sprintf("%s(%s)", fmap[[op]], paste(unlist(a), collapse = ", "))
      } else {
        dsl_unsupported(
          expr, stringr::str_glue("Unsupported function '{op}':"),
          stringr::str_glue(
            "Supported functions are {paste(sort(unique(unname(dsl_function_map()))), collapse = ', ')}, "
          , "plus the runtime effect functions {paste(names(dsl_effect_functions()), collapse = ', ')}."
          )
        )
      }
    }
  )
  out
}

# Return the top-level statements of a model block function body.
dsl_body_stmts <- function(fun) {
  b <- body(fun)
  refs <- attr(b, "srcref")
  srcfile <- attr(b, "srcfile")
  if (identical(dsl_call_head(b), "{")) {
    stmts <- as.list(b[-1])
    # The source references of a braced body include the brace itself.
    refs <- if (length(refs) >= length(stmts) + 1L) refs[seq_along(stmts) + 1L] else NULL
  } else {
    stmts <- list(b)
    refs <- if (length(refs) >= 1L) refs[1] else NULL
  }
  out <- list()
  for (i in seq_along(stmts)) {
    where <- if (is.null(refs)) "" else dsl_source_where(refs[[i]], srcfile)
    # Extra braces group nothing in R, so `{ { a; b } }` is `{ a; b }`.
    for (s in dsl_flatten_braces(list(stmts[[i]]))) {
      out[[length(out) + 1L]] <- list(expr = s, where = where)
    }
  }
  out
}

# Is `expr` an assignment (`<-` or `=`)?
dsl_is_assign <- function(expr) {
  is.call(expr) && (identical(expr[[1]], as.name("<-")) || identical(expr[[1]], as.name("=")))
}

# Flatten an expression into signed additive terms, i.e. a list of
# `list(sign = +/-1, expr = <expr>)`.
dsl_flatten_add <- function(expr, sign = 1) {
  while (identical(dsl_call_head(expr), "(")) {
    expr <- expr[[2]]
  }
  if (is.call(expr) && identical(expr[[1]], as.name("+"))) {
    if (length(expr) == 3) {
      return(c(dsl_flatten_add(expr[[2]], sign), dsl_flatten_add(expr[[3]], sign)))
    }
    return(dsl_flatten_add(expr[[2]], sign)) # unary +
  }
  if (is.call(expr) && identical(expr[[1]], as.name("-"))) {
    if (length(expr) == 3) {
      return(c(dsl_flatten_add(expr[[2]], sign), dsl_flatten_add(expr[[3]], -sign)))
    }
    return(dsl_flatten_add(expr[[2]], -sign)) # unary -
  }
  list(list(sign = sign, expr = expr))
}

# If `expr` is a route reference (`b[j]`, `bolus[j]`, `rateiv[j]`, `r[j]`),
# return `list(kind = "bolus"|"infusion", input = j)`, else NULL.
dsl_route_of <- function(expr) {
  # Parentheses around a dose term change nothing: `(b[1])` is `b[1]`.
  while (identical(dsl_call_head(expr), "(")) {
    expr <- expr[[2]]
  }
  if (identical(dsl_call_head(expr), "[")) {
    v <- tolower(as.character(expr[[2]]))
    if (v %in% c("b", "bolus", "rateiv", "r")) {
      label <- pm_index_label(expr[[3]])
      if (!is.null(label)) {
        kind <- if (v %in% c("b", "bolus")) "bolus" else "infusion"
        return(list(kind = kind, input = label))
      }
    }
  }
  NULL
}

# Recognize one exact linear route product, with the route on either side, or a
# route divided by a scale (`R[1] / 2` is `R[1] * (1 / 2)`).
dsl_scaled_route_of <- function(expr) {
  # A dose times or divided by scales: `f * b[1] / v`, `(b[1] * 2) / v`. The
  # dose must appear exactly once, in a numerator; the scales multiply.
  split_route <- function(e) {
    while (identical(dsl_call_head(e), "(")) {
      e <- e[[2]]
    }
    route <- dsl_route_of(e)
    if (!is.null(route)) {
      return(list(route = route, scale = NULL))
    }
    if (!is.call(e) || length(e) != 3) {
      return(NULL)
    }
    op <- dsl_call_head(e)
    combine <- function(scale, factor) {
      if (is.null(scale)) factor else if (is.null(factor)) scale else call("*", scale, factor)
    }
    if (identical(op, "*")) {
      left <- split_route(e[[2]])
      right <- split_route(e[[3]])
      if (!is.null(left) && is.null(right) && !dsl_expr_has_route(e[[3]])) {
        return(list(route = left$route, scale = combine(left$scale, e[[3]])))
      }
      if (!is.null(right) && is.null(left) && !dsl_expr_has_route(e[[2]])) {
        return(list(route = right$route, scale = combine(e[[2]], right$scale)))
      }
    } else if (identical(op, "/")) {
      left <- split_route(e[[2]])
      if (!is.null(left) && !dsl_expr_has_route(e[[3]])) {
        return(list(route = left$route, scale = combine(left$scale, call("/", 1, call("(", e[[3]])))))
      }
    }
    NULL
  }
  found <- split_route(expr)
  if (is.null(found) || is.null(found$scale)) {
    return(NULL)
  }
  route <- found$route
  route$scale <- found$scale
  if (route$kind == "bolus") {
    uses_state_or_input <- function(value) {
      if (!is.call(value)) return(FALSE)
      if (identical(value[[1]], as.name("["))) {
        name <- tolower(as.character(value[[2]]))
        if (name %in% c("x", "dx", "b", "bolus", "r", "rateiv")) return(TRUE)
      }
      any(vapply(as.list(value)[-1], uses_state_or_input, logical(1)))
    }
    if (uses_state_or_input(route$scale)) {
      cli::cli_abort("A bolus scale cannot depend directly on state or dose inputs.")
    }
  }
  route
}

# Return the unique input labels referenced by bolus (`b[]` / `bolus[]`) or
# infusion (`rateiv[]` / `r[]`) terms in a model equation function, in the order
# they first appear. Used to validate that the model represents every dose input
# present in the data.
eqn_route_inputs <- function(fun, kind = c("bolus", "infusion")) {
  kind <- match.arg(kind)
  if (is.null(fun)) {
    return(character(0))
  }
  targets <- if (kind == "bolus") c("b", "bolus") else c("rateiv", "r")
  found <- character(0)
  walk <- function(expr) {
    if (is.call(expr)) {
      label <- pm_expr_label(expr, targets)
      if (!is.null(label)) found <<- c(found, label)
      lapply(as.list(expr), walk)
    }
    invisible(NULL)
  }
  walk(if (is.function(fun)) body(fun) else fun)
  unique(found)
}

# Every identifier a block assigns or reads as a plain variable, so generated
# helper names can never collide with the model's own names.
dsl_assigned_names <- function(fun) {
  if (is.null(fun) || !is.function(fun)) {
    return(character(0))
  }
  found <- character(0)
  walk <- function(expr) {
    if (is.call(expr)) {
      if (dsl_is_assign(expr)) {
        lhs <- expr[[2]]
        if (is.symbol(lhs)) {
          found <<- c(found, tolower(as.character(lhs)))
        } else if (is.call(lhs) && identical(lhs[[1]], as.name("["))) {
          found <<- c(found, tolower(as.character(lhs[[2]])))
        }
      }
      lapply(as.list(expr), walk)
    }
    invisible(NULL)
  }
  walk(body(fun))
  unique(found)
}

# Plain variables (not x[], y[], ...) that a block assigns, spelled as written.
dsl_scalar_names <- function(fun) {
  if (is.null(fun) || !is.function(fun)) {
    return(character(0))
  }
  found <- character(0)
  walk <- function(expr) {
    if (is.call(expr)) {
      if (dsl_is_assign(expr) && is.symbol(expr[[2]])) {
        found <<- c(found, as.character(expr[[2]]))
      }
      lapply(as.list(expr), walk)
    }
    invisible(NULL)
  }
  walk(body(fun))
  unique(found)
}

# The generated model has one namespace: every block's plain assignments become
# derived values evaluated together, and names are lower-cased. Reject models
# whose meaning would change because of that, instead of merging names silently.
dsl_check_names <- function(arg_list) {
  blocks <- c(
    sec = "sec", eqn = "eqn", out = "out", ini = "ini", lag = "lag", fa = "fa"
  )
  assigned <- lapply(names(blocks), function(b) dsl_scalar_names(arg_list[[b]]))
  names(assigned) <- names(blocks)
  owner <- data.frame(
    name = unlist(assigned, use.names = FALSE),
    block = rep(names(assigned), lengths(assigned)),
    stringsAsFactors = FALSE
  )
  owner$key <- tolower(owner$name)

  # A name assigned in two blocks would be evaluated once, globally, and the
  # last assignment would silently win in every block.
  for (key in unique(owner$key)) {
    in_blocks <- unique(owner$block[owner$key == key])
    if (length(in_blocks) > 1) {
      shown <- owner$name[owner$key == key][1]
      cli::cli_abort(c(
        "x" = "{.var {shown}} is assigned in more than one block: {.code {in_blocks}}.",
        "i" = "All blocks share one set of variables, so one assignment would silently replace the other everywhere.",
        "i" = "Compute it once in {.code sec}, or use a different name in each block."
      ), call = NULL)
    }
  }

  # Names are case-insensitive in R-defined models, so spellings that differ
  # only by case would become one variable.
  declared <- unique(c(names(arg_list$pri), names(arg_list$cov), owner$name))
  declared <- declared[!is.na(declared) & nzchar(declared)]
  groups <- split(declared, tolower(declared))
  clash <- Filter(function(g) length(g) > 1, groups)
  if (length(clash) > 0) {
    first <- clash[[1]]
    cli::cli_abort(c(
      "x" = "Names that differ only by case are the same variable in a model: {.var {first}}.",
      "i" = "Rename one of them."
    ), call = NULL)
  }

  # An upper-case spelling of a reserved name (for example `T`, which would
  # become time `t`) would silently change meaning.
  reserved <- c("t", "x", "dx", "y", "b", "r", "bolus", "rateiv", "lag", "fa", dsl_language_words())
  bad <- declared[tolower(declared) %in% reserved & declared != tolower(declared)]
  if (length(bad) > 0) {
    cli::cli_abort(c(
      "x" = "{.var {bad}} would become the reserved name {.var {tolower(bad)}} in the model.",
      "i" = "Names are not case-sensitive in a model; choose a different name."
    ), call = NULL)
  }
  invisible(TRUE)
}

# Build a DSL expression string from a list of signed terms.
dsl_join_terms <- function(terms, ctx) {
  if (length(terms) == 0) {
    return("0.0")
  }
  # A conditional may be emitted in place only when it is the whole right-hand
  # side. Anywhere else it is hoisted into a derived helper, so summing or
  # negating a conditional is fine.
  allow_if <- length(terms) == 1L && terms[[1]]$sign > 0
  pieces <- character(0)
  for (i in seq_along(terms)) {
    t <- terms[[i]]
    es <- if (!is.null(t$dsl)) t$dsl else expr_to_dsl(t$expr, ctx, allow_if = allow_if)
    if (i == 1) {
      pieces <- if (t$sign < 0) sprintf("-(%s)", es) else es
    } else {
      pieces <- paste0(pieces, if (t$sign < 0) " - " else " + ", sprintf("(%s)", es))
    }
  }
  pieces
}

# Convert a derivative RHS into (routes, explicit-input DSL expression) for the given
# destination compartment index `comp`.
dsl_extract_routes <- function(rhs, comp, ctx, fa_values = NULL) {
  dsl_check_conditional_routes(rhs)
  terms <- dsl_flatten_add(rhs)
  routes <- list()
  kept <- list()
  for (t in terms) {
    route <- dsl_route_of(t$expr)
    if (is.null(route)) {
      route <- dsl_scaled_route_of(t$expr)
    }
    if (!is.null(route)) {
      if (t$sign < 0) {
        term <- sprintf("%s[%s]", if (route$kind == "bolus") "b" else "rateiv", route$input)
        cli::cli_abort(c(
          "x" = "Dose inputs must be added, not subtracted, in derivative equations.",
          "i" = "Write {.code dx[{comp}] <- ... + {term}}."
        ), call = NULL)
      }
      route$comp <- comp
      routes[[length(routes) + 1]] <- route
      input <- sprintf("%s(%s)", route$kind, route$input)
      # The fa block scales the bolus dose. Applying it while the term is
      # rendered keeps generated text produced in a single pass; patching it
      # into the finished text afterwards depended on the term appearing once.
      if (route$kind == "bolus" && !is.null(fa_values)) {
        factor <- fa_values[[route$input]]
        if (!is.null(factor)) {
          input <- sprintf("%s * (%s)", input, factor)
        }
      }
      if (!is.null(route$scale)) {
        input <- sprintf("%s * (%s)", input, expr_to_dsl(route$scale, ctx, allow_if = FALSE))
      }
      kept[[length(kept) + 1]] <- list(sign = t$sign, dsl = input)
    } else {
      kept[[length(kept) + 1]] <- t
    }
  }
  list(routes = routes, expr = dsl_join_terms(kept, ctx))
}

# Scalar values are emitted before every equation of a block, so an equation
# sees the last value a scalar gets anywhere in the block. That matches R only
# when no scalar is given a new value after an equation that may read it:
# `k <- 1; dx[1] <- k; k <- 2` would make dx[1] use 2. Such a model is
# rejected instead of being translated with a different meaning.
dsl_check_statement_order <- function(stmts, block_label, prior = character(0)) {
  scalar_names <- function(e) {
    found <- character(0)
    walk <- function(x) {
      if (is.call(x)) {
        if (dsl_is_assign(x) && is.symbol(x[[2]])) {
          found <<- c(found, tolower(as.character(x[[2]])))
        }
        lapply(as.list(x)[-1], walk)
      }
      invisible(NULL)
    }
    walk(e)
    unique(found)
  }
  assigned <- tolower(prior)
  first_equation <- NULL
  for (stmt in stmts) {
    e <- stmt$expr
    if (dsl_is_assign(e) && identical(dsl_call_head(e[[2]]), "[")) {
      if (is.null(first_equation)) first_equation <- e
      next
    }
    names <- scalar_names(e)
    again <- intersect(names, assigned)
    if (!is.null(first_equation) && length(again) > 0) {
      cli::cli_abort(c(
        "x" = "In the {block_label}, {.code {again[1]}} gets a new value after the equation {.code {dsl_expr_label(first_equation)}}.",
        "i" = "Equations would see the new value, unlike in R. Give the new value a different name, or set it before the first equation."
      ), call = NULL)
    }
    assigned <- union(assigned, names)
  }
  invisible(NULL)
}

# Emit the ODE equation block: returns routes, derived assignments, and dx lines.
dsl_eqn_block <- function(fun, ctx, fa_values = NULL, prior = character(0)) {
  exprs <- dsl_body_stmts(fun)
  dsl_check_statement_order(exprs, "equation block", prior)
  routes <- list()
  derived <- dsl_lines()
  dx_lines <- dsl_lines()

  for (stmt in exprs) {
    e <- stmt$expr
    where <- stmt$where
    if (identical(dsl_call_head(e), "if")) {
      derived <- dsl_c(derived, dsl_if_statement(e, ctx, "equation block"))
      next
    }
    if (!dsl_is_assign(e)) {
      dsl_unsupported(
        e, "Only assignments and if/else are supported in the equation block:",
        "Write one assignment per line, for example dx[1] <- ka * x[gut] - ke * x[1]."
      )
    }
    label <- dsl_statement_label("equation block", e, where)
    lhs <- e[[2]]
    rhs <- e[[3]]
    if (identical(dsl_call_head(lhs), "[")) {
      tgt <- tolower(as.character(lhs[[2]]))
      idx <- pm_index_label(lhs[[3]])
      if (tgt != "dx" || is.null(idx)) {
        dsl_unsupported(e, sprintf("Unexpected assignment to %s in the equation block:", deparse1(lhs)))
      }
      res <- dsl_extract_routes(rhs, idx, ctx, fa_values)
      routes <- c(routes, res$routes)
      derived <- dsl_c(derived, dsl_take_hoists(ctx, label))
      dx_lines <- dsl_c(dx_lines, dsl_lines(sprintf("dx(%s) = %s", pm_state_ident(idx), res$expr), label))
    } else {
      # Scalar (secondary/derived) assignment.
      name <- tolower(as.character(lhs))
      code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
      derived <- dsl_c(
        derived,
        dsl_take_hoists(ctx, label),
        dsl_lines(sprintf("%s = %s", name, code), label)
      )
    }
  }

  list(routes = routes, derived = derived, dx = dx_lines)
}

# Emit the output block: returns derived assignments and out() lines.
dsl_out_block <- function(fun, ctx, prior = character(0)) {
  exprs <- dsl_body_stmts(fun)
  dsl_check_statement_order(exprs, "output block", prior)
  derived <- dsl_lines()
  out_lines <- dsl_lines()

  for (stmt in exprs) {
    e <- stmt$expr
    where <- stmt$where
    if (identical(dsl_call_head(e), "if")) {
      derived <- dsl_c(derived, dsl_if_statement(e, ctx, "output block"))
      next
    }
    if (!dsl_is_assign(e)) {
      dsl_unsupported(
        e, "Only assignments and if/else are supported in the output block:",
        "Write one assignment per line, for example y[1] <- x[1] / v."
      )
    }
    label <- dsl_statement_label("output block", e, where)
    lhs <- e[[2]]
    rhs <- e[[3]]
    if (identical(dsl_call_head(lhs), "[")) {
      tgt <- tolower(as.character(lhs[[2]]))
      if (tgt != "y") {
        dsl_unsupported(e, sprintf("Unexpected assignment to %s[...] in the output block:", tgt))
      }
      # The index of `y[...]` is the output label, matched by name against the
      # data's OUTEQ values.
      out_label <- pm_index_label(lhs[[3]])
      if (is.null(out_label)) {
        dsl_unsupported(
          e, "An output must be indexed by a literal label:",
          "Write y[1] or y[cp]."
        )
      }
      code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
      derived <- dsl_c(derived, dsl_take_hoists(ctx, label))
      out_lines <- dsl_c(
        out_lines,
        dsl_lines(sprintf("out(%s) = %s", out_label, code), label)
      )
    } else {
      name <- tolower(as.character(lhs))
      code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
      derived <- dsl_c(
        derived,
        dsl_take_hoists(ctx, label),
        dsl_lines(sprintf("%s = %s", name, code), label)
      )
    }
  }

  list(derived = derived, out = out_lines)
}

# Translate a braced R `if` statement.
#
# R users write a conditional block to choose between alternative values, and
# the DSL accepts a plain-assignment `if` statement, so the block is passed
# through. A branch that assigns something other than a derived scalar (a
# derivative, an output, an initial condition) cannot live inside an `if`
# statement, and the message says what to write instead.
dsl_if_statement <- function(expr, ctx, block_label) {
  args <- as.list(expr[-1])
  if (length(args) < 2L || length(args) > 3L) {
    dsl_unsupported(
      expr, "A conditional needs a condition and a body:",
      "Write if (cond) { ... } else { ... }."
    )
  }
  label <- dsl_statement_label(block_label, expr)
  condition <- expr_to_dsl(args[[1]], ctx, allow_if = FALSE)
  # Helpers the condition needs (round(), trunc(), a nested conditional) must
  # be assigned before the `if` line, not inside its first branch.
  cond_pre <- dsl_take_hoists(ctx, label)

  branch_lines <- function(branch) {
    stmts <- dsl_flatten_braces(list(branch))
    out <- dsl_lines()
    for (s in stmts) {
      # An else-if chain parses as an `if` in the else branch; nested
      # conditionals are statements of their own.
      if (identical(dsl_call_head(s), "if")) {
        out <- dsl_c(out, dsl_if_statement(s, ctx, block_label))
        next
      }
      if (!dsl_is_assign(s)) {
        dsl_unsupported(
          s, sprintf("Only assignments and if/else are supported inside a conditional in the %s:", block_label),
          "Write one assignment per value in each branch."
        )
      }
      lhs <- s[[2]]
      if (!is.symbol(lhs)) {
        dsl_unsupported(
          s, sprintf("A conditional in the %s can only choose between scalar values:", block_label),
          dsl_conditional_hint(block_label)
        )
      }
      stmt_label <- dsl_statement_label(block_label, s)
      code <- expr_to_dsl(s[[3]], ctx, allow_if = TRUE)
      out <- dsl_c(
        out,
        dsl_take_hoists(ctx, stmt_label),
        dsl_lines(sprintf("%s = %s", tolower(as.character(lhs)), code), stmt_label)
      )
    }
    out
  }

  then_lines <- branch_lines(args[[2]])
  else_lines <- if (length(args) == 3L) branch_lines(args[[3]]) else dsl_lines()

  indent <- function(x) ifelse(nzchar(x), paste0("  ", x), x)
  body <- dsl_c(cond_pre, dsl_lines(sprintf("if (%s) {", condition), label))
  body <- dsl_c(body, dsl_lines(indent(dsl_text(then_lines)), dsl_src(then_lines)))
  if (length(dsl_text(else_lines)) > 0L) {
    body <- dsl_c(
      body,
      dsl_lines("} else {", label),
      dsl_lines(indent(dsl_text(else_lines)), dsl_src(else_lines))
    )
  }
  dsl_c(body, dsl_lines("}", label))
}

# How to make an equation conditional, phrased for the block it is in.
dsl_conditional_hint <- function(block_label) {
  example <- switch(block_label,
    "equation block" = "dx[1] <- if (cond) a else b",
    "output block" = "y[1] <- if (cond) a else b",
    "initial-conditions block" = "x[1] <- if (cond) a else b",
    NULL
  )
  if (is.null(example)) {
    return("Assign a scalar variable in each branch, for example if (cond) { v1 <- a } else { v1 <- b }.")
  }
  sprintf("Make the equation itself conditional, for example %s.", example)
}

# Expand nested braces: `{ a; { b; c } }` is the same as `{ a; b; c }` in R.
dsl_flatten_braces <- function(stmts) {
  out <- list()
  for (s in stmts) {
    if (identical(dsl_call_head(s), "{")) {
      out <- c(out, dsl_flatten_braces(as.list(s[-1])))
    } else {
      out[[length(out) + 1L]] <- s
    }
  }
  out
}

# Emit `derive` assignments from a secondary-equation block.
dsl_sec_block <- function(fun, ctx) {
  exprs <- dsl_body_stmts(fun)
  derived <- dsl_lines()
  for (stmt in exprs) {
    e <- stmt$expr
    where <- stmt$where
    if (identical(dsl_call_head(e), "if")) {
      derived <- dsl_c(derived, dsl_if_statement(e, ctx, "secondary block"))
      next
    }
    if (!dsl_is_assign(e)) {
      dsl_unsupported(
        e, "Only assignments and if/else are supported in the secondary block:",
        "Write one assignment per value, for example ke <- cl / v."
      )
    }
    lhs <- e[[2]]
    rhs <- e[[3]]
    if (!is.symbol(lhs)) {
      dsl_unsupported(e, "Secondary equations must assign to a scalar variable:")
    }
    label <- dsl_statement_label("secondary block", e, where)
    code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
    derived <- dsl_c(
      derived,
      dsl_take_hoists(ctx, label),
      dsl_lines(sprintf("%s = %s", tolower(as.character(lhs)), code), label)
    )
  }
  derived
}

# Emit route-property modifiers (`lag(...)` / `fa(...)`) from a lag/fa block.
# `target` is the DSL property name ("lag" or "fa"); the R block assigns to
# `lag[j]` / `fa[j]` where `j` is the input label (`lag[1]`, `lag[oral]`).
dsl_route_property_block <- function(fun, target, ctx) {
  exprs <- if (is.null(fun)) list() else dsl_body_stmts(fun)
  derived <- dsl_lines()
  lines <- dsl_lines()
  values <- list()
  seen_inputs <- character(0)
  for (stmt in exprs) {
    e <- stmt$expr
    where <- stmt$where
    if (!dsl_is_assign(e)) {
      cli::cli_abort("Only assignments are supported in the {target} block for the DSL backend.")
    }
    label <- dsl_statement_label(paste(target, "block"), e, where)
    lhs <- e[[2]]
    rhs <- e[[3]]
    if (identical(dsl_call_head(lhs), "[")) {
      tgt <- tolower(as.character(lhs[[2]]))
      if (tgt != target) {
        cli::cli_abort("Unexpected indexed assignment to {.code {tgt}[...]} in {target} block.")
      }
      key <- pm_index_label(lhs[[3]])
      if (is.null(key)) {
        cli::cli_abort("The {target} block must index inputs by a literal label, such as {.code {target}[1]} or {.code {target}[oral]}.")
      }
      if (key %in% seen_inputs) {
        cli::cli_abort("The {target} block assigns input {key} more than once.")
      }
      seen_inputs <- c(seen_inputs, key)
      # A route property cannot take a conditional directly, so any conditional
      # is hoisted into an event-safe derived value first.
      values[[key]] <- expr_to_dsl(rhs, ctx, allow_if = FALSE)
      derived <- dsl_c(derived, dsl_take_hoists(ctx, label))
      lines <- dsl_c(
        lines,
        dsl_lines(sprintf("%s(%s) = %s", target, key, values[[key]]), label)
      )
    } else {
      name <- tolower(as.character(lhs))
      code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
      derived <- dsl_c(
        derived,
        dsl_take_hoists(ctx, label),
        dsl_lines(sprintf("%s = %s", name, code), label)
      )
    }
  }

  list(derived = derived, lines = lines, values = values)
}

# Emit `init(...)` statements from an initial-conditions block.
dsl_ini_block <- function(fun, ctx, prior = character(0)) {
  exprs <- dsl_body_stmts(fun)
  dsl_check_statement_order(exprs, "initial-conditions block", prior)
  derived <- dsl_lines()
  lines <- dsl_lines()
  for (stmt in exprs) {
    e <- stmt$expr
    where <- stmt$where
    if (identical(dsl_call_head(e), "if")) {
      derived <- dsl_c(derived, dsl_if_statement(e, ctx, "initial-conditions block"))
      next
    }
    if (!dsl_is_assign(e)) {
      cli::cli_abort("Only assignments are supported in the initial-conditions block for the DSL backend.")
    }
    label <- dsl_statement_label("initial-conditions block", e, where)
    lhs <- e[[2]]
    rhs <- e[[3]]
    if (identical(dsl_call_head(lhs), "[")) {
      tgt <- tolower(as.character(lhs[[2]]))
      idx <- pm_index_label(lhs[[3]])
      if (tgt != "x" || is.null(idx)) {
        cli::cli_abort("Unexpected indexed assignment to {.code {deparse1(lhs)}} in initial-conditions block.")
      }
      code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
      derived <- dsl_c(derived, dsl_take_hoists(ctx, label))
      lines <- dsl_c(lines, dsl_lines(sprintf("init(%s) = %s", pm_state_ident(idx), code), label))
    } else {
      name <- tolower(as.character(lhs))
      code <- expr_to_dsl(rhs, ctx, allow_if = TRUE)
      derived <- dsl_c(
        derived,
        dsl_take_hoists(ctx, label),
        dsl_lines(sprintf("%s = %s", name, code), label)
      )
    }
  }
  list(derived = derived, lines = lines)
}

# Finalize route usages into concrete DSL routes.
#
# Each usage is `list(kind, input, comp, scale)` where `scale` is present for an
# exact route-input product. Route labels are unique *per kind*
# in the pharmsol DSL, so the same label may declare both a bolus and an
# infusion; no relabelling of the data is ever required.
#
# Returns a list of `{kind, input, label, comp, scale}` route declarations.
dsl_finalize_routes <- function(routes) {
  by_input <- list()
  seen_inputs <- character(0)
  for (r in routes) {
    key <- r$input
    if (is.null(by_input[[key]])) {
      by_input[[key]] <- list()
      seen_inputs <- c(seen_inputs, key)
    }
    by_input[[key]][[length(by_input[[key]]) + 1L]] <- r
  }

  final_routes <- list()

  # Routes are declared in the order their inputs first appear in the model.
  for (inp in seen_inputs) {
    grp <- by_input[[inp]]

    for (kd in c("bolus", "infusion")) {
      kind_routes <- Filter(function(r) identical(r$kind, kd), grp)
      comps <- unique(vapply(kind_routes, function(r) as.character(r$comp), character(1)))
      if (length(comps) == 0) next
      if (length(comps) > 1) {
        cli::cli_abort(c(
          "x" = "Input {inp} directs {if (kd == 'infusion') 'an' else 'a'} {kd} into more than one compartment.",
          "i" = "Each input may direct a bolus (or an infusion) into a single compartment."
        ))
      }

      scaled <- Filter(function(r) !is.null(r$scale), kind_routes)
      if ((kd == "bolus" || length(scaled) > 0) && length(kind_routes) > 1) {
        cli::cli_abort(c(
          "x" = "The {kd} input {inp} is used more than once.",
          "i" = "Use one input term with a combined scale."
        ))
      }
      scale <- if (length(scaled) == 1) scaled[[1]]$scale else NULL

      final_routes[[length(final_routes) + 1L]] <- list(
        kind = kd, input = inp, label = inp, comp = comps[[1]], scale = scale
      )
    }
  }

  final_routes
}

# ---------------------------------------------------------------------------
# Input / output labels
# ---------------------------------------------------------------------------
# pharmsol identifies dose routes and output equations by *label*, matched by
# exact name and never by position. A numeric identifier is a plain name: data
# `OUTEQ = 1` matches the output declared as `1`, and `"01"` is a different
# label. The data's `INPUT`/`OUTEQ` values are passed to the backend unchanged.
#
# In R-defined models a label is the index of `y[...]`, `b[...]`/`bolus[...]`,
# `r[...]`/`rateiv[...]`, `lag[...]` or `fa[...]`: a positive integer literal
# (`y[1]`), a bare name (`y[cp]`) or a string (`y["cp"]`).

# Every block that may be indexed by an input or output label.
pm_label_targets <- function() {
  c("y", "b", "bolus", "r", "rateiv", "lag", "fa")
}

# A label the DSL can declare: an identifier or a non-negative integer.
pm_valid_label <- function(x) {
  !is.na(x) & grepl("^([A-Za-z_][A-Za-z0-9_]*|[0-9]+)$", x)
}

# The label written as the index of a `[` call, or NULL when the index is not a
# literal label (for example `y[i + 1]`).
pm_index_label <- function(idx) {
  # A number is written as given (1.5 stays "1.5") and then checked below,
  # so a label the DSL cannot declare is reported instead of dropped.
  label <- if (is.numeric(idx) && length(idx) == 1 && is.finite(idx)) {
    pm_label_col(idx)
  } else if (is.symbol(idx)) {
    as.character(idx)
  } else if (is.character(idx) && length(idx) == 1) {
    idx
  } else {
    return(NULL)
  }
  if (!pm_valid_label(label)) {
    cli::cli_abort(
      c(
        "x" = "{.val {label}} cannot be used as a label.",
        "i" = "Use a whole number such as {.code y[1]} or {.code x[2]}, or a name made of letters, digits and underscores, such as {.code y[cp]} or {.code x[gut]}."
      ),
      call = NULL
    )
  }
  label
}

# The label of an indexed `target[...]` expression, or NULL.
pm_expr_label <- function(expr, targets) {
  if (!is.call(expr) || !identical(expr[[1]], as.name("["))) {
    return(NULL)
  }
  if (!tolower(as.character(expr[[2]])) %in% targets) {
    return(NULL)
  }
  pm_check_single_index(expr)
  pm_index_label(expr[[3]])
}

# `x[]` and `y[1, 2]` name no single compartment, input or output.
pm_check_single_index <- function(expr) {
  if (length(expr) != 3L || identical(expr[[3]], quote(expr = ))) {
    cli::cli_abort(
      c(
        "x" = "{.code {dsl_expr_label(expr)}} must have exactly one index.",
        "i" = "Use one literal label, such as {.code y[1]} or {.code x[gut]}."
      ),
      call = NULL
    )
  }
  invisible(NULL)
}

# Unique labels *assigned* to any of `targets` (e.g. `y[cp] <- ...`), in the
# order they first appear. Declaration order is the order the model declares
# its outputs to the backend.
get_assignment_labels <- function(fn_or_expr, targets) {
  if (is.null(fn_or_expr)) {
    return(character(0))
  }
  targets <- tolower(targets)
  found <- character(0)
  walk <- function(expr) {
    if (is.call(expr)) {
      if (dsl_is_assign(expr)) {
        label <- pm_expr_label(expr[[2]], targets)
        if (!is.null(label)) found <<- c(found, label)
      }
      lapply(as.list(expr), walk)
    }
    invisible(NULL)
  }
  walk(if (is.function(fn_or_expr)) body(fn_or_expr) else fn_or_expr)
  unique(found)
}

# The output labels of an R-defined model's `out` block, in declaration order.
out_block_labels <- function(fun) {
  get_assignment_labels(fun, "y")
}

# Unique labels used as the index of any of `targets` (read or assigned), in
# the order they first appear. Non-literal indices are skipped.
get_index_labels <- function(fn_or_expr, targets) {
  if (is.null(fn_or_expr)) {
    return(character(0))
  }
  targets <- tolower(targets)
  found <- character(0)
  walk <- function(expr) {
    if (is.call(expr)) {
      label <- pm_expr_label(expr, targets)
      if (!is.null(label)) found <<- c(found, label)
      lapply(as.list(expr), walk)
    }
    invisible(NULL)
  }
  walk(if (is.function(fn_or_expr)) body(fn_or_expr) else fn_or_expr)
  unique(found)
}

# The state (compartment) labels of an R-defined ODE model, in the order the
# DSL declares them. A state is written `x[2]` or `x[gut]`; `x[2]` is the label
# "2". Numbered states come first in numeric order (so an all-numbered model
# declares `x1, x2, ...` as before), then named states in the order they first
# appear.
model_state_labels <- function(arg_list) {
  labels <- unique(c(
    get_index_labels(arg_list$eqn, c("dx", "x")),
    get_index_labels(arg_list$ini, "x"),
    get_index_labels(arg_list$out, "x")
  ))
  # Labels are kept exactly as written: "01" and "1" are two compartments.
  numbered <- grepl("^[0-9]+$", labels)
  num <- labels[numbered]
  c(num[order(as.numeric(num), num)], labels[!numbered])
}

# The DSL identifier of a state label. DSL states must be identifiers, so the
# number `2` is written `x2`; a name such as `gut` is used as it is.
pm_state_ident <- function(label) {
  label <- as.character(label)
  numbered <- grepl("^[0-9]+$", label)
  label[numbered] <- paste0("x", label[numbered])
  label
}

# The R label of a DSL state identifier: `x2` -> "2", `gut` -> "gut". R models
# render numbered states as `x<n>`; a DSL model's state names (and array slots
# such as `transit[0]`) are their own labels.
pm_state_label <- function(ident, labels = NULL) {
  ident <- as.character(ident)
  if (length(labels) == 0) {
    return(ident)
  }
  label <- labels[match(ident, pm_state_ident(labels))]
  ifelse(is.na(label), ident, label)
}

# The model's output labels, in declaration order. DSL models declare them
# explicitly; R-defined models declare outputs as `y[label]`.
model_output_labels <- function(model) {
  if (!is.null(model$model_list$outputs)) {
    as.character(model$model_list$outputs)
  } else {
    out_block_labels(model$arg_list$out)
  }
}

# Input, output and compartment labels that clash with another name in the
# model. A bare name such as `y[cp]` reads like a variable, so a label that is
# also a parameter, covariate, variable or compartment would be ambiguous, and a
# label that is a word of the model language cannot be declared at all.
#
# Returns one message per clash, naming what the label clashes with. Labels and
# compartment names are written into the model exactly as given, so they are
# compared exactly (`x[T]` is not the reserved `t`); variables are lower-cased
# when the model is built, so a label is compared with them in lower case.
label_name_conflicts <- function(arg_list, template_aliases = character(0), template_states = character(0)) {
  out_labels <- out_block_labels(arg_list$out)
  input_labels <- unique(c(
    eqn_route_inputs(arg_list$eqn, "bolus"),
    eqn_route_inputs(arg_list$eqn, "infusion"),
    get_assignment_labels(arg_list$lag, "lag"),
    get_assignment_labels(arg_list$fa, "fa")
  ))
  is_named <- function(x) !grepl("^[0-9]+$", x)
  # An analytical template declares states x1..xn whether or not the model
  # refers to them.
  state_labels <- unique(c(model_state_labels(arg_list), template_states))
  named_states <- setdiff(state_labels[is_named(state_labels)], template_states)
  numbered_states <- state_labels[!is_named(state_labels)]
  labels <- c(
    stats::setNames(out_labels[is_named(out_labels)], rep("Output", sum(is_named(out_labels)))),
    stats::setNames(input_labels[is_named(input_labels)], rep("Input", sum(is_named(input_labels))))
  )
  if (length(labels) == 0 && length(named_states) == 0 && length(template_aliases) == 0) {
    return(character(0))
  }
  params <- tolower(names(arg_list$pri))
  covs <- tolower(names(arg_list$cov))
  vars <- setdiff(unique(unlist(lapply(
    list(arg_list$sec, arg_list$eqn, arg_list$out, arg_list$ini, arg_list$lag, arg_list$fa),
    dsl_assigned_names
  ))), c("dx", "y", "x", "lag", "fa", "b", "bolus", "r", "rateiv"))
  reserved <- c("t", pm_dsl_reserved_names())
  name_kind <- function(name) {
    if (name %in% params) "a parameter"
    else if (name %in% covs) "a covariate"
    else if (name %in% vars) "a variable"
    else if (name %in% names(template_aliases)) {
      sprintf("a name the %s template defines", template_aliases[[name]])
    }
    else NULL
  }
  msgs <- character(0)
  for (i in seq_along(labels)) {
    label <- unname(labels[i])
    what <- sprintf("%s label \"%s\"", names(labels)[i], label)
    if (label %in% reserved) {
      msgs <- c(msgs, sprintf("%s is a reserved word of the model language.", what))
    } else if (label %in% pm_state_ident(state_labels)) {
      comp <- state_labels[match(label, pm_state_ident(state_labels))]
      msgs <- c(msgs, sprintf("%s is also the name of compartment x[%s].", what, comp))
    } else if (!is.null(kind <- name_kind(tolower(label)))) {
      msgs <- c(msgs, sprintf("%s is also %s.", what, kind))
    }
  }
  for (state in named_states) {
    what <- sprintf("Compartment x[%s]", state)
    if (state %in% c(reserved, "x", "dx", "y", "b", "r", "bolus", "rateiv", "cov", "p")) {
      msgs <- c(msgs, sprintf("%s uses a reserved word of the model language.", what))
    } else if (state %in% pm_state_ident(numbered_states)) {
      num <- numbered_states[match(state, pm_state_ident(numbered_states))]
      msgs <- c(msgs, sprintf("%s has the name compartment x[%s] gets in the model language.", what, num))
    } else if (!is.null(kind <- name_kind(state))) {
      msgs <- c(msgs, sprintf("%s has the same name as %s.", what, kind))
    }
  }
  # Analytical templates define a few names of their own (`kcp = k12`); the
  # model cannot use them for something else.
  for (alias in intersect(names(template_aliases), c(params, covs, vars))) {
    msgs <- c(msgs, sprintf(
      "\"%s\" is a name the %s template defines, so it cannot also be a parameter, covariate or variable.",
      alias, template_aliases[[alias]]
    ))
  }
  unique(msgs)
}

dsl_analytical_structure <- function(tem) {
  dplyr::case_when(
    tem == "one_comp_iv" ~ "one_compartment",
    tem == "one_comp_iv_cl" ~ "one_compartment_cl",
    tem == "one_comp_bolus" ~ "one_compartment_with_absorption",
    tem == "one_comp_bolus_cl" ~ "one_compartment_cl_with_absorption",
    tem == "two_comp_iv" ~ "two_compartments",
    tem == "two_comp_iv_cl" ~ "two_compartments_cl",
    tem == "two_comp_bolus" ~ "two_compartments_with_absorption",
    tem == "two_comp_bolus_cl" ~ "two_compartments_cl_with_absorption",
    tem == "three_comp_iv" ~ "three_compartments",
    tem == "three_comp_iv_cl" ~ "three_compartments_cl",
    tem == "three_comp_bolus" ~ "three_compartments_with_absorption",
    tem == "three_comp_bolus_cl" ~ "three_compartments_cl_with_absorption",
    .default = NA_character_
  )
}

# Derived-parameter aliases mapping Pmetrics library parameter names to the names
# required by each DSL analytical structure. Each entry is
# `<dsl_required_name> = <library_parameter_name>`.
dsl_analytical_param_map <- function(structure) {
  switch(structure,
    "two_compartments" = c(kcp = "k12", kpc = "k21"),
    "two_compartments_cl" = c(vc = "v1", vp = "v2"),
    "two_compartments_with_absorption" = c(kcp = "k23", kpc = "k32"),
    "two_compartments_cl_with_absorption" = c(vc = "v2", vp = "v3"),
    "three_compartments" = c(k10 = "ke"),
    "three_compartments_cl" = c(vc = "v1"),
    "three_compartments_with_absorption" = c(
      k10 = "ke", k12 = "k23", k13 = "k24", k21 = "k32", k31 = "k42"
    ),
    character(0)
  )
}

# The names an analytical template defines for itself (`kcp = k12`), named by
# the template, so a model that also uses one of them can be told why.
pm_template_aliases <- function(template) {
  if (is.null(template) || length(template) != 1L || is.na(template)) {
    return(character(0))
  }
  structure <- dsl_analytical_structure(template)
  if (is.na(structure)) {
    return(character(0))
  }
  alias_names <- names(dsl_analytical_param_map(structure))
  stats::setNames(rep(template, length(alias_names)), alias_names)
}

# The state labels an analytical template declares ("1", "2", ...).
pm_template_states <- function(template) {
  if (is.null(template) || length(template) != 1L || is.na(template)) {
    return(character(0))
  }
  structure <- dsl_analytical_structure(template)
  if (is.na(structure)) {
    return(character(0))
  }
  as.character(seq_len(dsl_analytical_state_count(structure)))
}

# Assemble the full pharmsol DSL text for a PM_model object.
model_to_dsl <- function(model) {
  dsl_render(model)$text
}

# The same rendering, plus the R statement behind each emitted line. Used to
# report backend diagnostics against the user's model instead of generated text.
model_to_dsl_traced <- function(model) {
  dsl_render(model)
}

# Render a PM_model to DSL text, keeping per-line provenance.
dsl_render <- function(model) {
  arg_list <- model$arg_list
  model_list <- model$model_list
  if (is.null(arg_list) || is.null(model_list)) {
    cli::cli_abort("Model is not fully defined; cannot generate DSL source.")
  }

  type <- model_list$type
  # pharmsol's three-compartment clearance structure with absorption names its
  # parameters so that they clash with the template's own (`v2` is the central
  # volume in the template but a peripheral volume in the structure), so this
  # one template is rendered from its differential equations instead.
  if (type == "Analytical" && identical(model_list$name, "three_comp_bolus_cl")) {
    arg_list$eqn <- get_found_model(arg_list$eqn)$arg_list$eqn
    type <- "ODE"
  }
  dsl_check_names(arg_list)
  parameters <- tolower(names(arg_list$pri))
  covariate_names <- tolower(names(arg_list$cov))

  # Generated helper names must never collide with a name the model uses.
  ctx <- dsl_ctx(used = c(
    parameters,
    covariate_names,
    unlist(lapply(
      list(arg_list$sec, arg_list$eqn, arg_list$out, arg_list$ini, arg_list$lag, arg_list$fa),
      dsl_assigned_names
    )),
    # Compartments are DSL identifiers too (`x[gut]` -> `gut`).
    if (identical(type, "Analytical")) character(0) else pm_state_ident(model_state_labels(arg_list))
  ))

  # A bare label such as `y[cp]` must not reuse a variable name.
  aliases <- pm_template_aliases(if (identical(type, "Analytical")) model_list$name else NULL)
  conflicts <- label_name_conflicts(
    arg_list, aliases,
    pm_template_states(if (identical(type, "Analytical")) model_list$name else NULL)
  )
  if (length(conflicts) > 0) {
    cli::cli_abort(c(
      "x" = "Some labels or names clash:",
      stats::setNames(conflicts, rep("*", length(conflicts))),
      "i" = "Rename one of each pair. Labels are matched exactly, including case."
    ), call = NULL)
  }

  header <- character(0)
  header <- c(header, sprintf("name = %s", if (is.null(model_list$name)) "user" else model_list$name))
  header <- c(header, sprintf("kind = %s", if (type == "Analytical") "analytical" else "ode"))
  header <- c(header, sprintf("params = %s", paste(parameters, collapse = ", ")))

  if (length(covariate_names) > 0) {
    cov_decls <- vapply(seq_along(covariate_names), function(i) {
      # arg_list$cov holds 1 for linear interpolation, 0 for carry-forward.
      if (isTRUE(unname(arg_list$cov[i]) == 0)) {
        paste0(covariate_names[i], "@carry_forward")
      } else {
        covariate_names[i]
      }
    }, character(1))
    header <- c(header, sprintf("covariates = %s", paste(cov_decls, collapse = ", ")))
  }

  # Derived (secondary) equations shared across blocks.
  derived <- dsl_lines()
  if (!is.null(arg_list$sec)) {
    derived <- dsl_c(derived, dsl_sec_block(arg_list$sec, ctx))
  }

  if (type == "Analytical") {
    return(dsl_analytical(model, header, derived, parameters, ctx))
  }

  # ---- ODE model ----
  # The fa block is read first because its values multiply the bolus terms
  # while the derivatives are rendered, rather than being patched into the
  # generated text afterwards.
  fa_values <- NULL
  if (!is.null(arg_list$fa)) {
    fa <- dsl_route_property_block(arg_list$fa, "fa", ctx)
    derived <- dsl_c(derived, fa$derived)
    fa_values <- fa$values
  }

  eqn <- dsl_eqn_block(arg_list$eqn, ctx, fa_values, prior = dsl_assigned_names(arg_list$sec))
  derived <- dsl_c(derived, eqn$derived)
  routes <- dsl_finalize_routes(eqn$routes)

  out <- dsl_out_block(arg_list$out, ctx, prior = dsl_assigned_names(arg_list$sec))
  derived <- dsl_c(derived, out$derived)

  init_lines <- dsl_lines()
  if (!is.null(arg_list$ini)) {
    ini <- dsl_ini_block(arg_list$ini, ctx, prior = dsl_assigned_names(arg_list$sec))
    derived <- dsl_c(derived, ini$derived)
    init_lines <- ini$lines
  }

  lag_lines <- dsl_lines()
  lag_values <- NULL
  if (!is.null(arg_list$lag)) {
    lag <- dsl_route_property_block(arg_list$lag, "lag", ctx)
    derived <- dsl_c(derived, lag$derived)
    lag_lines <- lag$lines
    lag_values <- lag$values
  }

  # lag and fa apply to bolus doses only, so each must name a bolus input.
  bolus_inputs <- vapply(Filter(function(r) r$kind == "bolus", routes),
    function(r) as.character(r$input), character(1))
  infusion_inputs <- vapply(Filter(function(r) r$kind == "infusion", routes),
    function(r) as.character(r$input), character(1))
  for (block in c("lag", "fa")) {
    keys <- get_assignment_labels(arg_list[[block]], block)
    for (key in setdiff(keys, bolus_inputs)) {
      reason <- if (key %in% infusion_inputs) {
        "is an infusion input; {block} only applies to bolus doses"
      } else {
        "has no bolus term in the equation block"
      }
      cli::cli_abort(c(
        "x" = paste0("The {block} block references input {.val {key}}, which ", reason, "."),
        "i" = "Bolus inputs of this model: {.val {if (length(bolus_inputs)) bolus_inputs else 'none'}}."
      ), call = NULL)
    }
  }

  # States (compartments) and outputs, by label.
  states <- pm_state_ident(model_state_labels(arg_list))
  outputs <- out_block_labels(arg_list$out)

  # Inputs remain explicit in the derivatives; the DSL infers their routes.
  # Derived values precede lag, initial conditions, and derivatives.
  body <- dsl_c(
    dsl_lines(header, "header"),
    dsl_lines(sprintf("states = %s", paste(states, collapse = ", "))),
    dsl_lines(sprintf("outputs = %s", paste(outputs, collapse = ", "))),
    dsl_lines(""),
    derived,
    if (length(dsl_text(derived)) > 0) dsl_lines("") else NULL,
    lag_lines,
    if (length(dsl_text(lag_lines)) > 0) dsl_lines("") else NULL,
    init_lines,
    if (length(dsl_text(init_lines)) > 0) dsl_lines("") else NULL,
    eqn$dx,
    dsl_lines(""),
    out$out
  )

  dsl_render_result(body)
}

# The shared return shape of a render: text plus the origin of each line.
dsl_render_result <- function(body) {
  lines <- dsl_text(body)
  list(text = paste(lines, collapse = "\n"), lines = lines, src = dsl_src(body))
}

# Assemble DSL text for an analytical (library-structure) model.
dsl_analytical <- function(model, header, derived, parameters, ctx) {
  arg_list <- model$arg_list
  template <- model$arg_list$tem
  if (is.null(template)) {
    template <- attr(model, "model_template")
  }
  tem_name <- model$model_list$name
  structure <- dsl_analytical_structure(tem_name)
  if (is.na(structure)) {
    cli::cli_abort(c(
      "x" = "Analytical model template {.val {tem_name}} is not supported by the DSL backend.",
      "i" = "See {.fn model_lib} for supported templates."
    ))
  }

  # Analytical structures have numbered compartments only.
  named_states <- get_index_labels(arg_list$out, "x")
  named_states <- named_states[!grepl("^[0-9]+$", named_states)]
  if (length(named_states) > 0) {
    cli::cli_abort(c(
      "x" = "Analytical models have numbered compartments; {.code x[{named_states[1]}]} cannot be used.",
      "i" = "Refer to compartments by number, for example {.code x[1]}."
    ), call = NULL)
  }
  out <- dsl_out_block(arg_list$out, ctx, prior = dsl_assigned_names(arg_list$sec))
  derived <- dsl_c(derived, out$derived)

  init_lines <- dsl_lines()
  if (!is.null(arg_list$ini)) {
    ini <- dsl_ini_block(arg_list$ini, ctx)
    derived <- dsl_c(derived, ini$derived)
    init_lines <- ini$lines
  }

  has_absorption <- stringr::str_detect(structure, "absorption")
  if (!has_absorption && (!is.null(arg_list$lag) || !is.null(arg_list$fa))) {
    cli::cli_abort("The `lag` and `fa` blocks can only be used with analytical bolus models.")
  }

  # Analytical templates take one dose route, declared as input `1` below.
  route_props <- c(
    get_assignment_labels(arg_list$lag, "lag"),
    get_assignment_labels(arg_list$fa, "fa")
  )
  if (any(route_props != "1")) {
    cli::cli_abort(c(
      "x" = "Analytical models have a single dose input, labelled {.val 1}.",
      "i" = "Write {.code lag[1]} and {.code fa[1]}, and use {.code INPUT = 1} in the data."
    ), call = NULL)
  }

  lag_lines <- dsl_lines()
  fa_lines <- dsl_lines()
  if (has_absorption && !is.null(arg_list$lag)) {
    lag <- dsl_route_property_block(arg_list$lag, "lag", ctx)
    derived <- dsl_c(derived, lag$derived)
    lag_lines <- lag$lines
  }
  if (has_absorption && !is.null(arg_list$fa)) {
    fa <- dsl_route_property_block(arg_list$fa, "fa", ctx)
    derived <- dsl_c(derived, fa$derived)
    fa_lines <- fa$lines
  }

  # The DSL analytical structures require specific derived-parameter names (e.g.
  # `kcp`, `kpc`, `vc`). The Pmetrics model-library templates use their own
  # parameter names, so emit derived aliases mapping the library names to the
  # names the structure expects.
  # The aliases follow the model's own derived values, which may define the
  # library names they refer to (for example `k12 <- q / v` in `sec`). A name
  # the model already declares itself needs no alias.
  param_aliases <- dsl_analytical_param_map(structure)
  declared <- c(parameters, unlist(lapply(
    list(arg_list$sec, arg_list$out, arg_list$ini, arg_list$lag, arg_list$fa),
    dsl_assigned_names
  )))
  # A model that declares a structure name while also declaring the library name
  # it stands for has two candidates for one rate or volume (for example `kcp`
  # in `out` and `k12` in `pri`); refuse rather than pick one silently.
  clash <- names(param_aliases) %in% declared & unname(param_aliases) %in% declared
  if (any(clash)) {
    cli::cli_abort(c(
      "x" = "The {.val {tem_name}} template uses {.code {unname(param_aliases)[clash]}}, which the analytical solver names {.code {names(param_aliases)[clash]}}; the model declares both.",
      "i" = "Rename {.code {names(param_aliases)[clash]}} in the model."
    ))
  }
  param_aliases <- param_aliases[!names(param_aliases) %in% declared]
  if (length(param_aliases) > 0) {
    derived <- dsl_insert_aliases(derived, param_aliases)
  }

  # Determine the number of compartments the structure requires.
  n_states <- dsl_analytical_state_count(structure)
  states <- paste0("x", seq_len(n_states))
  outputs <- out_block_labels(arg_list$out)

  # Declare the dose routes, as the library templates document them.
  # Absorption ("bolus") templates take a bolus into the depot (x1) and an
  # infusion into the central compartment (x2). IV templates take an infusion,
  # or an IV bolus, into the central compartment (x1).
  route_line <- if (has_absorption) {
    c("bolus(1) -> x1", "infusion(1) -> x2")
  } else {
    c("bolus(1) -> x1", "infusion(1) -> x1")
  }

  body <- dsl_c(
    dsl_lines(header, "header"),
    dsl_lines(sprintf("structure = %s", structure)),
    dsl_lines(sprintf("states = %s", paste(states, collapse = ", "))),
    dsl_lines(sprintf("outputs = %s", paste(outputs, collapse = ", "))),
    dsl_lines(""),
    dsl_lines(route_line),
    dsl_lines(""),
    derived,
    if (length(dsl_text(derived)) > 0) dsl_lines("") else NULL,
    lag_lines,
    fa_lines,
    if (length(dsl_text(lag_lines)) > 0 || length(dsl_text(fa_lines)) > 0) dsl_lines("") else NULL,
    init_lines,
    if (length(dsl_text(init_lines)) > 0) dsl_lines("") else NULL,
    out$out
  )

  dsl_render_result(body)
}

# Number of states (compartments) for a DSL analytical structure.
# Insert `alias = source` lines into the derived values, each one right after
# the top-level statement that last assigns its source (or first, when the
# source is a parameter), so the alias follows what it reads and precedes the
# statements that read it. `aliases` is named by alias, valued by source.
dsl_insert_aliases <- function(derived, aliases) {
  text <- dsl_text(derived)
  src <- dsl_src(derived)
  count <- function(pattern) lengths(regmatches(text, gregexpr(pattern, text)))
  depth_after <- cumsum(count("\\{") - count("\\}"))
  assigned <- ifelse(
    grepl("^\\s*[A-Za-z_][A-Za-z0-9_.]*\\s*=[^=]", text),
    sub("^\\s*([A-Za-z_][A-Za-z0-9_.]*)\\s*=.*$", "\\1", text),
    NA_character_
  )
  position <- vapply(unname(aliases), function(source) {
    i <- max(c(0L, which(assigned == source)))
    # finish the enclosing block, so an alias never lands inside an `if`
    while (i > 0L && i < length(text) && depth_after[i] != 0L) i <- i + 1L
    i
  }, integer(1))
  alias_lines <- paste0(names(aliases), " = ", unname(aliases))
  out_text <- character(0)
  out_src <- character(0)
  for (i in 0:length(text)) {
    if (i > 0L) {
      out_text <- c(out_text, text[i])
      out_src <- c(out_src, src[i])
    }
    here <- alias_lines[position == i]
    out_text <- c(out_text, here)
    out_src <- c(out_src, rep(NA_character_, length(here)))
  }
  dsl_lines(out_text, out_src)
}

dsl_analytical_state_count <- function(structure) {
  dplyr::case_when(
    stringr::str_starts(structure, "one_compartment") ~ 1L + as.integer(stringr::str_detect(structure, "absorption")),
    stringr::str_starts(structure, "two_compartments") ~ 2L + as.integer(stringr::str_detect(structure, "absorption")),
    stringr::str_starts(structure, "three_compartments") ~ 3L + as.integer(stringr::str_detect(structure, "absorption")),
    .default = NA_integer_
  )
}

# ---------------------------------------------------------------------------
# Data checks before running the backend
# ---------------------------------------------------------------------------

# The bolus and infusion input labels a model accepts.
model_route_inputs <- function(model) {
  ml <- model$model_list
  if (isTRUE(ml$from_dsl)) {
    return(list(
      bolus = as.character(ml$route_inputs$bolus),
      infusion = as.character(ml$route_inputs$infusion)
    ))
  }
  if (identical(ml$type, "Analytical")) {
    # Analytical templates take one dose input, "1", as a bolus or an
    # infusion: into the depot and the central compartment for absorption
    # templates, into the central compartment for IV templates.
    return(list(bolus = "1", infusion = "1"))
  }
  list(
    bolus = eqn_route_inputs(model$arg_list$eqn, "bolus"),
    infusion = eqn_route_inputs(model$arg_list$eqn, "infusion")
  )
}

# Problems with the INPUT and OUTEQ labels of `data` (standard data rows) for
# `model`, as messages. Labels are matched exactly, so "CP" is not `y[cp]` and
# "02" is not `y[2]`. A dose with DUR = 0 is a bolus and needs a bolus term for
# its input; a dose with DUR > 0 is an infusion and needs an infusion term.
# Checking here names the label; the backend would only report a 0-based index.
pm_data_label_problems <- function(model, data) {
  msgs <- character(0)
  fmt <- function(x) paste0("\"", x, "\"", collapse = ", ")
  routes <- model_route_inputs(model)
  model_inputs <- unique(c(routes$bolus, routes$infusion))
  evid <- suppressWarnings(as.numeric(data$evid))
  # Rows the backend cannot place at all.
  blank <- function(x) is.na(x) | trimws(as.character(x)) %in% c("", ".")
  no_input <- !is.na(evid) & evid %in% c(1, 4) & blank(data$input)
  if (any(no_input)) {
    msgs <- c(msgs, sprintf(
      "Dose rows without an INPUT value (subject%s %s). Give each dose the label of a model input.",
      if (length(unique(data$id[no_input])) == 1) "" else "s", fmt(unique(data$id[no_input]))
    ))
  }
  no_outeq <- !is.na(evid) & evid == 0 & blank(data$outeq)
  if (any(no_outeq)) {
    msgs <- c(msgs, sprintf(
      "Observation rows without an OUTEQ value (subject%s %s). Give each observation the label of a model output.",
      if (length(unique(data$id[no_outeq])) == 1) "" else "s", fmt(unique(data$id[no_outeq]))
    ))
  }
  # EVID 4 (reset) rows can carry a dose too.
  doses <- data[!is.na(evid) & evid %in% c(1, 4) & !is.na(data$input) & !is.na(data$dose), , drop = FALSE]
  if (nrow(doses) > 0) {
    input <- pm_label_col(doses$input)
    dur <- suppressWarnings(as.numeric(doses$dur))
    dur[is.na(dur)] <- 0
    unknown <- setdiff(unique(input), model_inputs)
    if (length(unknown) > 0) {
      msgs <- c(msgs, sprintf(
        "INPUT %s in the data %s not %s of the model (model inputs: %s). Labels are matched exactly, including case.",
        fmt(unknown), if (length(unknown) == 1) "is" else "are",
        if (length(unknown) == 1) "an input" else "inputs",
        if (length(model_inputs)) fmt(model_inputs) else "none"
      ))
    }
    template <- identical(model$model_list$type, "Analytical") && !isTRUE(model$model_list$from_dsl)
    as_bolus <- setdiff(unique(input[dur == 0]), c(unknown, routes$bolus))
    if (length(as_bolus) > 0) {
      fix <- if (template) {
        sprintf("The %s template takes infusions only; give the dose a duration, or use a template with absorption.", model$model_list$name)
      } else {
        sprintf("Add a bolus term such as b[%s], or give the dose a duration.", as_bolus[1])
      }
      msgs <- c(msgs, sprintf(
        "INPUT %s is given as a bolus (DUR = 0) in the data, but the model has only an infusion for it. %s",
        fmt(as_bolus), fix
      ))
    }
    as_infusion <- setdiff(unique(input[dur > 0]), c(unknown, routes$infusion))
    if (length(as_infusion) > 0) {
      fix <- if (template) {
        sprintf("The %s template takes bolus doses only; set DUR to 0, or use an IV template.", model$model_list$name)
      } else {
        sprintf("Add an infusion term such as rateiv[%s], or set DUR to 0.", as_infusion[1])
      }
      msgs <- c(msgs, sprintf(
        "INPUT %s is given as an infusion (DUR > 0) in the data, but the model has only a bolus for it. %s",
        fmt(as_infusion), fix
      ))
    }
  }
  model_outputs <- model_output_labels(model)
  obs <- !is.na(evid) & evid == 0 & !is.na(data$outeq)
  if (any(obs) && length(model_outputs) > 0) {
    unknown <- setdiff(unique(pm_label_col(data$outeq[obs])), model_outputs)
    if (length(unknown) > 0) {
      msgs <- c(msgs, sprintf(
        "OUTEQ %s in the data %s not %s of the model (model outputs: %s). Labels are matched exactly, including case.",
        fmt(unknown), if (length(unknown) == 1) "is" else "are",
        if (length(unknown) == 1) "an output" else "outputs",
        fmt(model_outputs)
      ))
    }
  }
  msgs
}
