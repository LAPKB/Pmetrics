testthat::skip_on_cran()

# Regression tests for R-to-DSL translator bugs found by fuzzing. Each test
# pins either the corrected numbers or a clear error in place of a silently
# wrong model.

one_dose <- function(dur = 0) {
  PM_data$new(data.frame(
    id = 1, evid = c(1, 0, 0), time = c(0, 1, 2), dur = c(dur, NA, NA),
    dose = c(100, NA, NA), addl = NA, ii = NA, input = c(1, NA, NA),
    out = c(NA, -1, -1), outeq = c(NA, 1, 1)
  ), quiet = TRUE)
}

err1 <- function() list(additive(1, c(0, 0.1, 0, 0)))

test_that("a variable assigned in two blocks is rejected instead of merged", {
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.1, 1), v = ab(1, 100)),
      eqn = function() {
        k <- ke
        dx[1] <- -k * x[1] + b[1]
      },
      out = function() {
        k <- 2
        y[1] <- x[1] / v * k
      },
      err = err1(), quiet = TRUE
    ),
    "assigned in more than one block"
  )
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.1, 1), v = ab(1, 100)),
      ini = function() {
        k <- 0
        x[1] <- k
      },
      eqn = function() {
        k <- ke
        dx[1] <- -k * x[1] + b[1]
      },
      out = function() y[1] <- x[1] / v,
      err = err1(), quiet = TRUE
    ),
    "assigned in more than one block"
  )
})

test_that("a variable reassigned within one block keeps R semantics", {
  m <- PM_model$new(
    pri = list(ke = ab(0.1, 1), v = ab(1, 100)),
    eqn = function() {
      k <- ke
      k <- k * 2
      dx[1] <- -k * x[1] + b[1]
    },
    out = function() y[1] <- x[1] / v,
    err = err1(), quiet = TRUE
  )
  out <- m$sim(one_dose(), matrix(c(0.5, 10), 1), quiet = TRUE)$out
  expect_equal(out[1], 10 * exp(-1), tolerance = 1e-4)
})

test_that("names that differ only by case are rejected instead of merged", {
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.1, 1), v = ab(1, 100)),
      sec = function() {
        Vc <- v
        vc <- 1
      },
      eqn = function() dx[1] <- -ke * x[1] + b[1],
      out = function() y[1] <- x[1] / Vc,
      err = err1(), quiet = TRUE
    ),
    "differ only by case"
  )
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.1, 1), Ke = ab(0.1, 1), v = ab(1, 100)),
      eqn = function() dx[1] <- -ke * x[1] + b[1],
      out = function() y[1] <- x[1] / v,
      err = err1(), quiet = TRUE
    ),
    "differ only by case"
  )
})

test_that("absorption templates accept an infusion into the central compartment", {
  m <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() {
      one_comp_bolus
    },
    out = function() y[1] <- x[2] / v,
    err = err1(), quiet = TRUE
  )
  expect_match(m$dsl, "infusion(1) -> x2", fixed = TRUE)
  d <- PM_data$new(data.frame(
    id = 1, time = c(0, 0, 2), evid = c(1, 1, 0), dose = c(100, 50, NA),
    dur = c(0, 1, NA), input = c(1, 1, NA), out = c(NA, NA, -1), outeq = c(NA, NA, 1)
  ), quiet = TRUE)
  ode <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() {
      dx[1] <- b[1] - ka * x[1]
      dx[2] <- r[1] + ka * x[1] - ke * x[2]
    },
    out = function() y[1] <- x[2] / v,
    err = err1(), quiet = TRUE
  )
  th <- matrix(c(1, 0.1, 10), 1)
  expect_equal(
    m$sim(d, th, quiet = TRUE)$out[1],
    ode$sim(d, th, quiet = TRUE)$out[1],
    tolerance = 1e-4
  )
})

test_that("IV templates accept an IV bolus into the central compartment", {
  m <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() {
      one_comp_iv
    },
    out = function() y[1] <- x[1] / v,
    err = err1(), quiet = TRUE
  )
  out <- m$sim(one_dose(dur = 0), matrix(c(0.3, 10), 1), quiet = TRUE)$out
  expect_equal(out[1], 10 * exp(-0.3), tolerance = 1e-4)
})

test_that("template aliases come after their sources and before the values that read them", {
  m <- PM_model$new(
    pri = list(ke = ab(0, 1), k12 = ab(0, 1), k21 = ab(0, 1), v = ab(1, 10)),
    sec = function() ratio <- kcp / kpc,
    eqn = function() {
      two_comp_iv
    },
    out = function() y[1] <- x[1] / v * ratio,
    err = err1(), quiet = TRUE
  )
  lines <- strsplit(m$dsl, "\n")[[1]]
  expect_lt(grep("^kcp = k12", lines), grep("^ratio = ", lines))
})

test_that("analytical models keep the ini block", {
  pri <- list(ke = ab(0, 1), v = ab(1, 100), a0 = ab(0, 100))
  an <- PM_model$new(
    pri = pri, eqn = function() {
      one_comp_iv
    }, ini = function() x[1] <- a0,
    out = function() y[1] <- x[1] / v, err = err1(), quiet = TRUE
  )
  expect_match(an$dsl, "init(x1) = a0", fixed = TRUE)
  od <- PM_model$new(
    pri = pri, eqn = function() dx[1] <- r[1] - ke * x[1], ini = function() x[1] <- a0,
    out = function() y[1] <- x[1] / v, err = err1(), quiet = TRUE
  )
  th <- matrix(c(0.3, 10, 50), 1)
  expect_equal(
    an$sim(one_dose(dur = 1), th, quiet = TRUE)$out,
    od$sim(one_dose(dur = 1), th, quiet = TRUE)$out,
    tolerance = 1e-4
  )
})

test_that("analytical parameter aliases follow the derived values they use", {
  m <- PM_model$new(
    pri = list(ke = ab(0, 5), q = ab(0, 5), v = ab(1, 100), k21 = ab(0, 5)),
    sec = function() k12 <- q / v,
    eqn = function() {
      two_comp_iv
    },
    out = function() y[1] <- x[1] / v,
    err = err1(), quiet = TRUE
  )
  lines <- strsplit(m$dsl, "\n")[[1]]
  expect_lt(match("k12 = q / v", lines), match("kcp = k12", lines))
})

test_that("three_comp_bolus_cl can be built and simulated", {
  m <- suppressMessages(three_comp_bolus_cl())
  expect_s3_class(m, "PM_model")
  expect_match(m$dsl, "kind = ode", fixed = TRUE)
  ode <- PM_model$new(
    pri = list(ka = ab(0, 5), cl = ab(0, 500), q3 = ab(0, 100), q4 = ab(0, 100), v2 = ab(0, 100), v3 = ab(0, 100), v4 = ab(0, 100)),
    eqn = function() {
      ke <- cl / v2
      dx[1] <- b[1] - ka * x[1]
      dx[2] <- r[1] + ka * x[1] - (ke + q3 / v2 + q4 / v2) * x[2] + q3 / v3 * x[3] + q4 / v4 * x[4]
      dx[3] <- q3 / v2 * x[2] - q3 / v3 * x[3]
      dx[4] <- q4 / v2 * x[2] - q4 / v4 * x[4]
    },
    out = function() y[1] <- x[2] / v2,
    err = err1(), quiet = TRUE
  )
  th <- matrix(c(1, 5, 2, 1, 10, 20, 30), 1)
  expect_equal(
    m$sim(one_dose(), th, quiet = TRUE)$out,
    ode$sim(one_dose(), th, quiet = TRUE)$out,
    tolerance = 1e-4
  )
})

test_that("long numeric literals are written so they read back exactly", {
  fmt <- getFromNamespace("dsl_format_number", "Pmetrics")
  expect_identical(fmt(0.1), "0.1")
  expect_identical(fmt(2.5e-12), "2.5e-12")
  expect_identical(fmt(1.0000000000000002), "1.0000000000000002")
  m <- PM_model$new(
    pri = list(p1 = ab(-10, 10)),
    eqn = function() dx[1] <- b[1],
    out = function() y[1] <- p1 / (1.0000000000000002 - 1),
    err = err1(), quiet = TRUE
  )
  out <- m$sim(one_dose(), matrix(1, 1), quiet = TRUE)$out
  expect_equal(out[1], 1 / (1.0000000000000002 - 1))
})

test_that("R's pi constant is translated to its value", {
  m <- PM_model$new(
    pri = list(p1 = ab(-10, 10)),
    eqn = function() dx[1] <- -x[1] + b[1],
    out = function() y[1] <- pi * p1,
    err = err1(), quiet = TRUE
  )
  out <- m$sim(one_dose(), matrix(2, 1), quiet = TRUE)$out
  expect_equal(out[1], 2 * pi, tolerance = 1e-8)
})

test_that("backend errors do not print a Rust panic banner", {
  output <- capture.output(
    res <- tryCatch(
      PM_model$new(
        pri = list(p1 = ab(-10, 10)),
        eqn = function() dx[1] <- -x[1] + b[1],
        out = function() y[1] <- foo * p1,
        err = err1(), quiet = TRUE
      ),
      error = function(e) conditionMessage(e)
    ),
    type = "message"
  )
  expect_match(res, "unknown identifier")
  # The banner is written by Rust straight to the process stderr, so run the
  # failing call in a child R process and inspect everything it printed.
  rscript <- file.path(R.home("bin"), "Rscript")
  skip_if_not(file.exists(rscript) || file.exists(paste0(rscript, ".exe")))
  script <- tempfile(fileext = ".R")
  writeLines(c(
    sprintf(".libPaths(c(%s))", paste(deparse(.libPaths()), collapse = "")),
    "suppressPackageStartupMessages(library(Pmetrics))",
    "try(Pmetrics:::model_metadata('name = a\\nkind = ode\\nparams = p\\nstates = x1\\noutputs = 1\\ndx(x1) = -foo * x1\\nout(1) = x1', NULL), silent = TRUE)",
    "cat('CHILD-DONE\\n')"
  ), script)
  # R CMD check sets R_TESTS to a startup file the child cannot find, and puts
  # a wrapper Rscript first on the PATH, so call R's own Rscript without it.
  # system2(env =) does not set variables on Windows, so unset them here.
  withr::local_envvar(R_TESTS = NA, RUST_BACKTRACE = NA)
  child <- suppressWarnings(system2(rscript, shQuote(script), stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("CHILD-DONE", child)), info = paste(child, collapse = "\n"))
  expect_false(any(grepl("panicked at", child)))
})

test_that("lag on an input with no bolus term is rejected in R", {
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.01, 1), v = ab(1, 100), tl = ab(0, 1)),
      eqn = function() dx[1] <- rateiv[1] - ke * x[1],
      lag = function() lag[1] <- tl,
      out = function() y[1] <- x[1] / v,
      err = err1(), quiet = TRUE
    ),
    "lag block references input \"1\", which is an infusion input"
  )
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.01, 1), v = ab(1, 100), tl = ab(0, 1)),
      eqn = function() dx[1] <- b[1] - ke * x[1],
      lag = function() lag[2] <- tl,
      out = function() y[1] <- x[1] / v,
      err = err1(), quiet = TRUE
    ),
    "lag block references input \"2\", which has no bolus term"
  )
})

test_that("a route divided by a scale is translated", {
  m <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() dx[1] <- R[1] / 2 - ke * x[1],
    out = function() y[1] <- x[1],
    err = err1(), quiet = TRUE
  )
  ref <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() dx[1] <- R[1] * 0.5 - ke * x[1],
    out = function() y[1] <- x[1],
    err = err1(), quiet = TRUE
  )
  th <- matrix(c(0.3, 10), 1)
  expect_equal(
    m$sim(one_dose(dur = 1), th, quiet = TRUE)$out,
    ref$sim(one_dose(dur = 1), th, quiet = TRUE)$out
  )
  mb <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() dx[1] <- b[1] / v - ke * x[1],
    out = function() y[1] <- x[1],
    err = err1(), quiet = TRUE
  )
  expect_equal(mb$sim(one_dose(), th, quiet = TRUE)$out[1], 10 * exp(-0.3), tolerance = 1e-4)
})

test_that("a structure name declared next to the library name it aliases is rejected", {
  # `kcp` used only in `out` must not replace the template's `k12`
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0, 5), k12 = ab(0, 5), k21 = ab(0, 5), v = ab(1, 100)),
      eqn = function() {
        two_comp_iv
      },
      out = function() {
        kcp <- 3
        y[1] <- x[1] / v + kcp
      },
      err = err1(), quiet = TRUE
    ),
    "two_comp_iv template defines"
  )
})
