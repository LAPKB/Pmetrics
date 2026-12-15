library(Pmetrics)

# Regression tests for fuzz-report bugs in PM_model$fit(), PM_model$sim() and
# PM_sim. Fits are kept tiny (few subjects, 1-2 cycles, few points).

tiny_fit <- function(model, data, ...) {
  model$fit(
    data = data, path = tempfile(), cycles = 1, points = 10,
    report = "none", quiet = TRUE, ...
  )
}

one_cmt_iv_dsl <- function(param_v = "v", covariates = NULL, out = NULL, kind = "ode") {
  paste0(
    "\nname = m\nkind = ode\nparams = ke, ", param_v, "\n",
    if (!is.null(covariates)) paste0("covariates = ", covariates, "\n"),
    "states = central\noutputs = cp\n",
    "dx(central) = infusion(iv) - ke * central\n",
    "out(cp) = ", if (is.null(out)) paste0("central / ", param_v) else out, "\n"
  )
}

iv_data <- function(...) {
  PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), dose = c(100, NA, NA),
    dur = c(1, NA, NA), input = c("iv", NA, NA), out = c(NA, 8, 6),
    outeq = c(NA, "cp", "cp"), ...
  ), quiet = TRUE)
}

r_model_1cmt <- function(cov = NULL, sec = NULL, eqn = NULL) {
  args <- list(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = if (is.null(eqn)) function() { dx[1] <- b[1] - ke * x[1] } else eqn,
    out = function() { y[1] <- x[1] / v },
    err = list(additive(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  if (!is.null(cov)) args$cov <- cov
  if (!is.null(sec)) args$sec <- sec
  do.call(PM_model$new, args)
}

num_data <- function(input = c(1, NA, NA), dur = c(0, NA, NA), outeq = c(NA, 1, 1), ...) {
  PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), dose = c(100, NA, NA),
    dur = dur, input = input, out = c(NA, 5, 3), outeq = outeq, ...
  ), quiet = TRUE)
}

# 18 ------------------------------------------------------------------------
test_that("fuzz 18: fit() of a from_dsl model with an upper-case parameter runs", {
  m <- PM_model$from_dsl(one_cmt_iv_dsl(param_v = "V"),
    pri = list(ke = ab(0, 1), V = ab(1, 100)),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  r <- tiny_fit(m, iv_data())
  expect_s3_class(r, "PM_result")
  expect_true("V" %in% names(r$final$popPoints))
})

# 19 ------------------------------------------------------------------------
test_that("fuzz 19: upper-case DSL covariates are rejected in sim and fit with a clear message", {
  m <- PM_model$from_dsl(
    one_cmt_iv_dsl(covariates = "WT, crcl", out = "central / (v * WT / 70) * crcl / 100"),
    pri = list(ke = ab(0, 1), v = ab(1, 100)),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  d <- iv_data(WT = 70, crcl = 100)
  expect_error(m$sim(d, matrix(c(0.3, 10), 1), quiet = TRUE), "lower case")

  msgs <- conditionMessage(expect_error(m$fit(data = d, path = tempfile(), cycles = 1, points = 10, report = "none", quiet = TRUE)))
  expect_match(msgs, "lower case")
  # crcl is present, so it must not be reported as missing
  expect_false(grepl("crcl.*missing from the data", msgs))
})

test_that("fuzz 19: the missing-covariate message names only the missing covariates", {
  m <- r_model_1cmt(
    cov = list(wt = interp(), crcl = interp()),
    eqn = function() { dx[1] <- b[1] - ke * crcl / 100 * wt / 70 * x[1] }
  )
  msgs <- conditionMessage(expect_error(m$fit(data = num_data(crcl = 100), path = tempfile(), cycles = 1, points = 10, report = "none", quiet = TRUE)))
  expect_match(msgs, "wt")
  expect_false(grepl("crcl", msgs))
  expect_error(m$sim(num_data(crcl = 100), matrix(c(0.3, 10), 1), quiet = TRUE), "missing from the data")
})

# 20 ------------------------------------------------------------------------
test_that("fuzz 20: carry-forward covariates are carried forward in sim and fit", {
  d <- PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2, 4), evid = c(1, 0, 0, 0), dose = c(100, NA, NA, NA),
    dur = c(0, NA, NA, NA), input = c(1, NA, NA, NA), out = c(NA, 7, 5, 4),
    outeq = c(NA, 1, 1, 1), crcl = c(100, 100, 50, 50)
  ), quiet = TRUE)
  mk <- function(ip) {
    PM_model$new(
      pri = list(ke = ab(0, 1), v = ab(1, 10)), cov = list(crcl = interp(ip)),
      sec = function() { kel <- ke * crcl / 100 },
      eqn = function() { dx[1] <- b[1] - kel * x[1] }, out = function() { y[1] <- x[1] / v },
      err = list(additive(0, c(1, 0, 0, 0))), quiet = TRUE
    )
  }
  locf_exact <- c(10 * exp(-0.3), 10 * exp(-0.6), 10 * exp(-0.6 - 0.15 * 2))
  linear_t2 <- 5.9148 # crcl falls linearly from 100 to 50 over [1, 2]

  m_none <- mk("none")
  out_none <- m_none$sim(d, matrix(c(0.3, 10), 1), quiet = TRUE)$out
  expect_equal(out_none, locf_exact, tolerance = 1e-3)
  out_lm <- mk("lm")$sim(d, matrix(c(0.3, 10), 1), quiet = TRUE)$out
  expect_equal(out_lm[2], linear_t2, tolerance = 1e-3)

  dsl <- "
name = m
kind = ode
params = ke, v
covariates = crcl @locf
states = central
outputs = cp
dx(central) = bolus(oral) - ke * crcl / 100 * central
out(cp) = central / v
"
  m_dsl <- PM_model$from_dsl(dsl, pri = list(ke = ab(0, 1), v = ab(1, 100)), err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE)
  d_dsl <- PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2, 4), evid = c(1, 0, 0, 0), dose = c(100, NA, NA, NA),
    dur = c(0, NA, NA, NA), input = c("oral", NA, NA, NA), out = c(NA, 7, 5, 4),
    outeq = c(NA, "cp", "cp", "cp"), crcl = c(100, 100, 50, 50)
  ), quiet = TRUE)
  expect_equal(m_dsl$sim(d_dsl, matrix(c(0.3, 10), 1), quiet = TRUE)$out, locf_exact, tolerance = 1e-3)

  # fit: the backend's data copy marks the covariate as carry-forward
  path <- tempfile()
  r <- m_none$fit(data = d, path = path, cycles = 1, points = 10, report = "none", quiet = TRUE)
  expect_s3_class(r, "PM_result")
  header <- readLines(file.path(path, "1", "inputs", "gendata.csv"), n = 1)
  expect_match(tolower(header), "crcl!", fixed = TRUE)
})

# 22 ------------------------------------------------------------------------
test_that("fuzz 22: fit(prior =) accepts a PM_result, PM_final and a data frame", {
  m <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() { dx[1] <- -ke * x[1] + b[1] }, out = function() { y[1] <- x[1] / v },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))), quiet = TRUE
  )
  df <- data.frame(
    id = rep(1:3, each = 3), time = rep(c(0, 1, 4), 3), evid = rep(c(1, 0, 0), 3),
    dose = rep(c(100, NA, NA), 3), dur = rep(c(0, NA, NA), 3), input = rep(c(1, NA, NA), 3),
    out = c(NA, 8, 4, NA, 7, 3, NA, 9, 5), outeq = rep(c(NA, 1, 1), 3)
  )
  dat <- PM_data$new(df, quiet = TRUE)
  r1 <- m$fit(data = dat, path = tempfile(), cycles = 2, points = 10, report = "none", quiet = TRUE)
  n1 <- nrow(r1$final$popPoints)

  r2 <- suppressWarnings(m$fit(data = dat, path = tempfile(), cycles = 0, prior = r1, report = "none", quiet = TRUE))
  expect_equal(nrow(r2$final$popPoints), n1)
  r3 <- suppressWarnings(m$fit(data = dat, path = tempfile(), cycles = 0, prior = r1$final, report = "none", quiet = TRUE))
  expect_equal(nrow(r3$final$popPoints), n1)
  r4 <- suppressWarnings(m$fit(data = dat, path = tempfile(), cycles = 0, prior = as.data.frame(r1$final$popPoints), report = "none", quiet = TRUE))
  expect_equal(nrow(r4$final$popPoints), n1)

  expect_error(m$fit(data = dat, path = tempfile(), cycles = 1, prior = list(1, 2), report = "none", quiet = TRUE), "prior")
})

# 24 / 36 -------------------------------------------------------------------
test_that("fuzz 24: filtered template noise keeps NA-filter rows and does not reset times", {
  mod <- PM_model$new(
    pri = list(ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() { dx[1] <- rateiv[1] - ke * x[1] }, out = function() { y[1] <- x[1] / v },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))), quiet = TRUE
  )
  df <- data.frame(
    id = 1, time = c(0, 1, 2, 4), dur = c(1, NA, NA, NA), dose = c(100, NA, NA, NA),
    input = c(1, NA, NA, NA), out = c(NA, -1, -1, -1), outeq = c(NA, 1, 1, 1)
  )
  dat <- PM_data$new(df, quiet = TRUE)
  th <- data.frame(ke = 0.2, v = 10)

  s1 <- PM_sim$new(poppar = th, model = mod, data = dat, quiet = TRUE, noise = list(time = list(c(0.01), filter = "outeq == 1")))
  tmpl <- as.data.frame(s1$data$template$standard_data)
  expect_equal(sum(tmpl$evid == 1), 1) # dose row kept
  expect_equal(tmpl$time[tmpl$evid == 1], 0)
  obs <- s1$data$obs
  expect_true(all(obs$time > 0.5)) # no observation moved to time 0
  expect_true(all(obs$out > 0))

  s2 <- PM_sim$new(poppar = th, model = mod, data = dat, quiet = TRUE, noise = list(dose = list(c(0, 0.2), filter = "input == 1")))
  expect_equal(nrow(s2$data$obs), 3)
  expect_equal(s2$data$obs$time, c(1, 2, 4))
})

test_that("fuzz 36: output noise keeps observation times, makecsv writes the file, cli_ask sees caller variables", {
  mod <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() { dx[1] <- -ka * x[1] + b[1]; dx[2] <- ka * x[1] - ke * x[2] },
    out = function() { y[1] <- x[2] / v },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))), quiet = TRUE
  )
  df <- data.frame(
    id = 1, time = c(0, 1, 2, 4), dur = c(0, NA, NA, NA), dose = c(100, NA, NA, NA),
    input = c(1, NA, NA, NA), out = c(NA, -1, -1, -1), outeq = c(NA, 1, 1, 1)
  )
  f <- tempfile(fileext = ".csv")
  s <- PM_sim$new(
    poppar = data.frame(ka = 1, ke = 0.2, v = 10), model = mod,
    data = PM_data$new(df, quiet = TRUE), quiet = TRUE,
    noise = list(out = list(c(0.01, 0))), makecsv = f
  )
  expect_equal(s$data$obs$time, c(1, 2, 4))
  expect_true(file.exists(f))

  ask <- function() {
    nsub <- 3
    Pmetrics:::cli_ask("{nsub} templates?")
  }
  expect_no_error(capture_messages(ask()))
})

# 26 / 27 / 29 --------------------------------------------------------------
test_that("fuzz 26: sim checks INPUT/OUTEQ labels and route kinds before the backend", {
  m <- r_model_1cmt()
  th <- matrix(c(0.1, 10), 1, dimnames = list(NULL, c("ke", "v")))
  expect_error(m$sim(num_data(dur = c(1, NA, NA)), th), "given as an infusion")
  expect_error(m$sim(num_data(input = c(2, NA, NA)), th), "is not an input of the model")
  expect_error(m$sim(num_data(outeq = c(NA, 1, 2)), th), "is not an output of the model")

  dsl <- "
name = m
kind = ode
params = ke, v
states = central
outputs = cp
dx(central) = bolus(oral) - ke * central
out(cp) = central / v
"
  md <- PM_model$from_dsl(dsl, pri = list(ke = ab(0, 1), v = ab(1, 100)), err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE)
  dd <- function(inp, oq) {
    PM_data$new(data.frame(
      id = 1, time = c(0, 1), evid = c(1, 0), dose = c(100, NA), dur = c(0, NA),
      input = c(inp, NA), out = c(NA, -1), outeq = c(NA, oq)
    ), quiet = TRUE)
  }
  expect_error(md$sim(dd("Oral", "cp"), th), "including case")
  expect_error(md$sim(dd("oral", "CP"), th), "including case")
  expect_s3_class(md$sim(dd("oral", "cp"), th), "data.frame")
})

test_that("fuzz 27: dose rows without INPUT and observations without OUTEQ give a clear error", {
  withr::local_dir(withr::local_tempdir()) # invalid data writes errors.xlsx
  m <- r_model_1cmt()
  th <- matrix(c(0.1, 10), 1, dimnames = list(NULL, c("ke", "v")))
  d <- num_data(input = c(NA, NA, NA))
  expect_error(m$sim(d, th), "without an")
  expect_error(m$fit(data = d, path = tempfile(), cycles = 1, points = 10, report = "none", quiet = TRUE), "without an")
  expect_error(m$sim(num_data(outeq = c(NA, NA, 1)), th), "OUTEQ")
})

test_that("fuzz 29: route kinds are checked in sim and in fit for analytical and DSL models", {
  # ODE model, sim: infusion into a bolus-only input
  m <- r_model_1cmt()
  expect_error(
    m$sim(num_data(dur = c(1, NA, NA)), matrix(c(0.1, 10), 1)),
    "given as an infusion"
  )

  # analytical DSL model that only declares an infusion route
  dsl <- "
name = m
kind = analytical
params = ke, v
structure = one_compartment
states = central
outputs = cp
infusion(iv) -> central
out(cp) = central / v
"
  ma <- PM_model$from_dsl(dsl, pri = list(ke = ab(0, 1), v = ab(1, 100)), err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE)
  d_bolus <- PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), dose = c(100, NA, NA), dur = c(0, NA, NA),
    input = c("iv", NA, NA), out = c(NA, 8, 6), outeq = c(NA, "cp", "cp")
  ), quiet = TRUE)
  expect_error(ma$sim(d_bolus, matrix(c(0.3, 10), 1)), "given as a bolus")
  expect_error(tiny_fit(ma, d_bolus), "given as a bolus")
})

# 30 ------------------------------------------------------------------------
test_that("fuzz 30: named theta/poppar columns are matched by name", {
  dsl <- "
name = m
kind = ode
params = ke, v
states = central
outputs = cp
dx(central) = infusion(iv) - ke * central
out(cp) = central / v
"
  m <- PM_model$from_dsl(dsl, pri = list(v = ab(1, 100), ke = ab(0, 1)), err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE)
  d <- iv_data()
  ref <- PM_sim$new(poppar = data.frame(ke = 0.3, v = 10), model = m, data = d, nsim = 0, quiet = TRUE)$data$obs$out
  expect_equal(ref, c(8.6394, 6.4002), tolerance = 1e-3)
  rev <- PM_sim$new(poppar = data.frame(v = 10, ke = 0.3), model = m, data = d, nsim = 0, quiet = TRUE)$data$obs$out
  expect_equal(rev, ref)
  expect_equal(m$sim(d, matrix(c(10, 0.3), 1, dimnames = list(NULL, c("v", "ke"))), quiet = TRUE)$out, ref)
  expect_error(m$sim(d, matrix(c(10, 0.3), 1, dimnames = list(NULL, c("v", "kel"))), quiet = TRUE), "do not match")

  # R models match names case-insensitively
  mr <- r_model_1cmt()
  a <- mr$sim(num_data(), matrix(c(0.3, 10), 1), quiet = TRUE)$out
  b <- mr$sim(num_data(), matrix(c(10, 0.3), 1, dimnames = list(NULL, c("V", "KE"))), quiet = TRUE)$out
  expect_equal(a, b)
})

# 37 / 60 / 48 ---------------------------------------------------------------
two_output_model <- function() {
  PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() { dx[1] <- -ka * x[1] + b[1]; dx[2] <- ka * x[1] - ke * x[2] },
    out = function() { y[1] <- x[2] / v; y[2] <- x[1] },
    err = list(proportional(2, c(0.1, 0.1, 0, 0)), additive(1, c(0.1, 0, 0, 0), outeq = 2)),
    quiet = TRUE
  )
}

test_that("fuzz 37: predInt grid is complete for every output", {
  df2 <- data.frame(id = 1, time = c(0, 2, 4), dur = c(0, NA, NA), dose = c(100, NA, NA), input = c(1, NA, NA), out = c(NA, -1, -1), outeq = c(NA, 1, 1))
  df3 <- df2
  df3$id <- 2
  df3$outeq[2:3] <- 2
  s <- PM_sim$new(
    poppar = data.frame(ka = 1, ke = 0.2, v = 10), model = two_output_model(),
    data = PM_data$new(rbind(df2, df3), quiet = TRUE), quiet = TRUE, predInt = 1
  )
  for (i in c("1", "2")) {
    times <- with(s$data$obs[s$data$obs$id == i, ], split(time, outeq))
    expect_equal(sort(times[["1"]]), 1:4)
    expect_equal(sort(times[["2"]]), 1:4)
  }
  tmpl <- s$data$template$standard_data
  expect_true(all(tmpl$cens[tmpl$evid == 0] == "none"))
})

test_that("fuzz 60: compartment amounts are not duplicated per output", {
  df <- data.frame(id = 1, time = c(0, 1, 1), dur = c(0, NA, NA), dose = c(100, NA, NA), input = c(1, NA, NA), out = c(NA, -1, -1), outeq = c(NA, 1, 2))
  s <- PM_sim$new(poppar = data.frame(ka = 1, ke = 0.2, v = 10), model = two_output_model(), data = PM_data$new(df, quiet = TRUE), quiet = TRUE)
  amt <- s$data$amt
  expect_equal(nrow(amt), 2)
  # compartments are labels: "1" for x[1], "2" for x[2]
  expect_equal(sort(amt$comp), c("1", "2"))
})

test_that("fuzz 48: summary.PM_sim honours outeq", {
  m <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() { dx[1] <- b[1] - ke * x[1] },
    out = function() { y[1] <- x[1] / v; y[2] <- x[1] },
    err = list(additive(1, c(0.1, 0, 0, 0)), additive(1, c(0.1, 0, 0, 0), outeq = 2)), quiet = TRUE
  )
  d <- PM_data$new(data.frame(id = 1, time = c(0, 1, 1), evid = c(1, 0, 0), dose = c(100, NA, NA), dur = c(0, NA, NA), input = c(1, NA, NA), out = c(NA, -1, -1), outeq = c(NA, 1, 2)), quiet = TRUE)
  s <- PM_sim$new(poppar = list(wt = 1, mean = list(ke = 0.1, v = 10), cov = diag(c(1e-4, 1))), model = m, data = d, nsim = 5, quiet = TRUE, predInt = 0)
  obs <- s$data$obs
  s1 <- summary(s, outeq = 1)
  expect_equal(s1$out[s1$stat == "mean"], round(mean(obs$out[obs$outeq == 1]), getPMoptions("digits")))
  s2 <- s$summary(outeq = 2)
  expect_equal(s2$out[s2$stat == "max"], round(max(obs$out[obs$outeq == 2]), getPMoptions("digits")))
})

test_that("summary.PM_sim keeps its positional arguments", {
  m <- r_model_1cmt()
  s <- PM_sim$new(poppar = data.frame(ke = c(0.1, 0.2), v = c(10, 12)), model = m, data = num_data(), quiet = TRUE, predInt = 0)
  # outeq comes after digits, so statistics is still the sixth argument
  positional <- summary(s, , , "obs", NULL, "mean")
  expect_equal(positional, summary(s, statistics = "mean"))
})

# 57 ------------------------------------------------------------------------
test_that("fuzz 57: idelta predictions run to the last observation when tad = 0", {
  m <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() { dx[1] <- -ke * x[1] + b[1] }, out = function() { y[1] <- x[1] / v },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))), quiet = TRUE
  )
  df <- data.frame(id = 1, time = c(0, 1, 2, 4, 8), evid = c(1, 0, 0, 0, 0), dose = c(100, NA, NA, NA, NA), dur = c(0, NA, NA, NA, NA), input = c(1, NA, NA, NA, NA), out = c(NA, 8, 6, 4, 2), outeq = c(NA, 1, 1, 1, 1))
  r <- m$fit(data = PM_data$new(df, quiet = TRUE), path = tempfile(), cycles = 1, points = 10, report = "none", quiet = TRUE, idelta = 0.5)
  times <- sort(unique(r$pop$data$time))
  expect_true(all(c(0.5, 3.5, 7.5) %in% times))
  expect_true(max(times) <= 8 + 1e-8)
})

test_that("the idelta grid gap is taken per occasion", {
  gap <- getFromNamespace("pm_tad_to_last_obs", "Pmetrics")
  # occasion 1: dose at 0, observation at 12; EVID 4 starts occasion 2 at 24
  df <- data.frame(
    id = 1, time = c(0, 12, 24, 25), evid = c(1, 0, 4, 0),
    dose = c(100, NA, 100, NA), dur = c(0, NA, 0, NA), addl = NA, ii = NA
  )
  expect_equal(gap(df), 12)
  # occasions restarting at time 0 are measured on their own
  df$time <- c(0, 12, 0, 1)
  expect_equal(gap(df), 12)
  # a subject without doses is measured from time 0
  obs_only <- data.frame(id = 1, time = c(1, 5), evid = 0, dose = NA, dur = NA, addl = NA, ii = NA)
  expect_equal(gap(obs_only), 5)
})

test_that("fuzz 50: fit(quiet = TRUE) prints no progress bar or INFO/WARN logs", {
  # The progress bar is written by Rust straight to the process stdout, so the
  # fit runs in a child R process and everything it prints is inspected.
  rscript <- file.path(R.home("bin"), "Rscript")
  skip_if_not(file.exists(rscript) || file.exists(paste0(rscript, ".exe")))
  script <- tempfile(fileext = ".R")
  writeLines(c(
    sprintf(".libPaths(c(%s))", paste(deparse(.libPaths()), collapse = "")),
    "suppressPackageStartupMessages(library(Pmetrics))",
    "m <- PM_model$new(pri = list(ke = ab(0.01, 1), v = ab(1, 100)), eqn = function() { dx[1] <- b[1] - ke * x[1] }, out = function() { y[1] <- x[1] / v }, err = list(additive(1, c(0.1, 0, 0, 0))), quiet = TRUE)",
    "d <- PM_data$new(data.frame(id = rep(1:3, each = 3), time = rep(c(0, 1, 2), 3), evid = rep(c(1, 0, 0), 3), dose = rep(c(100, NA, NA), 3), dur = rep(c(0, NA, NA), 3), input = rep(c(1, NA, NA), 3), out = c(NA, 9, 8, NA, 8, 7, NA, 7, 6), outeq = rep(c(NA, 1, 1), 3)), quiet = TRUE)",
    "r <- m$fit(data = d, path = tempfile(), cycles = 1, points = 20, report = 'none', quiet = TRUE)",
    "cat('FIT-DONE', inherits(r, 'PM_result'), '\\n')"
  ), script)
  # R CMD check sets R_TESTS to a startup file the child cannot find, and puts
  # a wrapper Rscript first on the PATH, so call R's own Rscript without it.
  # system2(env =) does not set variables on Windows, so unset it here.
  withr::local_envvar(R_TESTS = NA)
  child <- suppressWarnings(system2(rscript, shQuote(script), stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("FIT-DONE TRUE", child)), info = paste(child, collapse = "\n"))
  expect_false(any(grepl("Progress:|Initializing model fit|\\[INFO\\]|\\[WARN\\]", child)))
})

test_that("from_dsl treats unannotated covariates as interpolated", {
  dsl <- one_cmt_iv_dsl(covariates = "wt, crcl @locf", out = "central / v * wt / crcl")
  m <- PM_model$from_dsl(dsl, pri = list(ke = ab(0, 1), v = ab(1, 100)), err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE)
  expect_equal(unname(m$arg_list$cov[c("wt", "crcl")]), c(1L, 0L))
})

test_that("the model, not the data, decides which covariates are carried forward", {
  mark <- getFromNamespace("pm_mark_locf_covariates_csv", "Pmetrics")
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("id,time,crcl!,wt,other!", "1,0,100,70,1"), path)
  mark(path, list(covariates = c("crcl", "wt"), covariate_interpolation = c("linear", "locf")))
  # crcl is interpolated by the model, wt carried forward; other is not a model covariate
  expect_equal(readLines(path)[1], "id,time,crcl,wt!,other!")
})

test_that("map() accepts a PM_result prior", {
  m <- r_model_1cmt()
  expect_no_error(tryCatch(
    m$map(prior = structure(list(), class = c("PM_result", "R6"))),
    error = function(e) {
      if (grepl("comparison|length|non-uniform prior", conditionMessage(e))) stop(e)
    }
  ))
})

test_that("fit(prior =) matches parameters whose names differ only by case exactly", {
  dsl <- paste0(
    "\nname = m\nkind = ode\nparams = K, k\n",
    "states = central\noutputs = cp\n",
    "dx(central) = infusion(iv) - k * central\n",
    "out(cp) = central / K\n"
  )
  m <- PM_model$from_dsl(dsl,
    pri = list(K = ab(1, 100), k = ab(0.01, 1)),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  prior <- data.frame(k = c(0.2, 0.3), K = c(10, 20), prob = c(0.5, 0.5))
  r <- suppressWarnings(m$fit(
    data = iv_data(), path = tempfile(), cycles = 0, prior = prior,
    report = "none", quiet = TRUE
  ))
  pts <- as.data.frame(r$final$popPoints)
  expect_equal(sort(pts$K), c(10, 20))
  expect_equal(sort(pts$k), c(0.2, 0.3))
})

test_that("fit() checks only the subjects left by include/exclude", {
  m <- r_model_1cmt()
  df <- data.frame(
    id = rep(1:2, each = 3), time = rep(c(0, 1, 2), 2), evid = rep(c(1, 0, 0), 2),
    dose = rep(c(100, NA, NA), 2), dur = 0, input = rep(c(1, NA, NA), 2),
    out = c(NA, 5, 3, NA, 5, 3), outeq = c(NA, 1, 1, NA, 2, 2)
  )
  dat <- PM_data$new(df, quiet = TRUE)
  expect_error(tiny_fit(m, dat), "OUTEQ|output")
  r <- tiny_fit(m, dat, include = 1)
  expect_s3_class(r, "PM_result")
})

test_that("compartment amounts keep observations of every occasion", {
  m <- r_model_1cmt()
  df <- data.frame(
    id = 1, time = c(0, 1, 0, 1), evid = c(1, 0, 4, 0), dose = c(100, NA, 200, NA),
    dur = 0, input = c(1, NA, 1, NA), out = -1, outeq = c(NA, 1, NA, 1)
  )
  s <- PM_sim$new(
    poppar = data.frame(ke = 0.2, v = 10), model = m,
    data = PM_data$new(df, quiet = TRUE), quiet = TRUE
  )
  amt <- s$data$amt
  expect_equal(nrow(amt), 2)
  expect_equal(sort(amt$out), sort(c(100, 200) * exp(-0.2)), tolerance = 1e-3)
})

test_that("the predInt grid covers model outputs the template does not observe", {
  df <- data.frame(id = 1, time = c(0, 2, 4), dur = c(0, NA, NA), dose = c(100, NA, NA), input = c(1, NA, NA), out = c(NA, -1, -1), outeq = c(NA, 1, 1))
  s <- PM_sim$new(
    poppar = data.frame(ka = 1, ke = 0.2, v = 10), model = two_output_model(),
    data = PM_data$new(df, quiet = TRUE), quiet = TRUE, predInt = 1
  )
  times <- split(s$data$obs$time, s$data$obs$outeq)
  expect_equal(sort(times[["1"]]), 1:4)
  expect_equal(sort(times[["2"]]), 1:4)
})
