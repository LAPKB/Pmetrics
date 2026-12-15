# Regression tests for downstream analysis bugs found by fuzzing
# (PM_valid, PM_opt, PM_compare, PM_data error file, PM_result, PM_pta, make_NCA).

testthat::skip_on_cran()

# small shared fixtures --------------------------------------------------------

fuzz_one_cmt_model <- function() {
  PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- rateiv[1] - ke * x[1] + b[1]
    },
    out = function() {
      y[1] <- x[1] / v
    },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
}

fuzz_iv_data <- function(n = 6, seed = 2) {
  set.seed(seed)
  df <- do.call(rbind, lapply(seq_len(n), function(i) {
    data.frame(
      id = i, time = c(0, 1, 2, 4, 8), dur = c(1, NA, NA, NA, NA),
      dose = c(100 * i, NA, NA, NA, NA), input = c(1, NA, NA, NA, NA),
      out = c(NA, 100 * i / runif(1, 8, 15) * exp(-runif(1, .1, .3) * c(1, 2, 4, 8))),
      outeq = c(NA, 1, 1, 1, 1)
    )
  }))
  PM_data$new(df, quiet = TRUE)
}

fuzz_fit <- function(model, data, ...) {
  suppressMessages(suppressWarnings(capture.output(
    res <- model$fit(data = data, report = "none", quiet = TRUE, ...)
  )))
  res
}

fuzz_cache <- new.env()
fuzz_iv_fit <- function() {
  if (is.null(fuzz_cache$iv)) {
    fuzz_cache$iv <- fuzz_fit(fuzz_one_cmt_model(), fuzz_iv_data(),
      cycles = 3, points = 30, path = tempfile()
    )
  }
  fuzz_cache$iv
}

quietly <- function(expr) {
  suppressMessages(suppressWarnings(capture.output(res <- expr)))
  res
}

# 23 ---------------------------------------------------------------------------

test_that("PM_valid NPDE ypred equals the mean of the simulations for each observation (#23)", {
  skip_if_not_installed("npde")
  skip_if_not_installed("mclust")
  fit <- fuzz_iv_fit()
  v <- quietly(PM_valid$new(fit, doseC = 1, timeC = 4, nsim = 50))
  expect_s4_class(v$npde[[1]], "NpdeObject")

  so <- v$simdata$data$obs
  sim_mean <- so |>
    dplyr::mutate(id = as.numeric(id)) |>
    dplyr::group_by(id, time) |>
    dplyr::summarize(m = mean(out), .groups = "drop") |>
    dplyr::arrange(id, time)
  res <- v$npde[[1]]@results@res
  expect_equal(nrow(res), nrow(sim_mean))
  expect_equal(res$ypred, sim_mean$m, tolerance = 1e-6)
  # different subjects have very different means (dose scales with id)
  expect_gt(max(res$ypred) / min(res$ypred), 5)
})

# 62 ---------------------------------------------------------------------------

test_that("PM_valid accepts quiet = TRUE and make_NCA gives no uninitialised column warnings (#62)", {
  skip_if_not_installed("npde")
  skip_if_not_installed("mclust")
  fit <- fuzz_iv_fit()
  expect_no_error(quietly(PM_valid$new(fit, doseC = 1, timeC = 4, nsim = 10, quiet = TRUE)))

  warns <- character()
  withCallingHandlers(
    capture.output(make_NCA(fit)),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("uninitialised column", warns)))
})

# 35 ---------------------------------------------------------------------------

test_that("validate() works with character subject IDs and does not cluster on id (#35)", {
  skip_if_not_installed("npde")
  skip_if_not_installed("mclust")
  df <- data.frame(
    id = rep(c("a", "b", "c"), each = 3), time = rep(c(0, 1, 4), 3),
    evid = rep(c(1, 0, 0), 3), dose = rep(c(100, NA, NA), 3), dur = rep(c(0, NA, NA), 3),
    input = rep(c(1, NA, NA), 3), out = c(NA, 8, 4, NA, 7, 3, NA, 9, 5),
    outeq = rep(c(NA, 1, 1), 3)
  )
  r <- fuzz_fit(fuzz_one_cmt_model(), PM_data$new(df, quiet = TRUE),
    cycles = 2, points = 20, path = tempfile()
  )
  quietly(r$validate(limits = NA, doseC = 1, timeC = 2, nsim = 20))
  expect_s3_class(r$valid, "PM_valid")
})

# 34 ---------------------------------------------------------------------------

test_that("PM_data with a dose-only subject reports no observations instead of crashing (#34)", {
  withr::local_dir(withr::local_tempdir())
  df <- data.frame(
    id = c(1, 1, 1, 2, 2), time = c(0, 1, 2, 0, 12), evid = c(1, 0, 0, 1, 1),
    dose = c(100, NA, NA, 100, 100), dur = c(0, NA, NA, 0, 0), input = c(1, NA, NA, 1, 1),
    out = c(NA, 5, 3, NA, NA), outeq = c(NA, 1, 1, NA, NA)
  )
  out <- capture.output(d <- PM_data$new(df, quiet = FALSE))
  expect_s3_class(d, "PM_data")
  expect_true(any(grepl("no observations", out)))
  expect_true(file.exists("errors.xlsx"))
})

# 32 ---------------------------------------------------------------------------

test_that("PM_compare regression columns use the requested outeq and icen (#32)", {
  set.seed(1)
  m <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- -ke * x[1] + b[1]
    },
    out = function() {
      y[1] <- x[1] / v
      y[2] <- 2 * x[1] / v
    },
    err = list(
      proportional(1, c(0.05, 0.05, 0, 0), outeq = 1),
      proportional(1, c(0.05, 0.05, 0, 0), outeq = 2)
    ),
    quiet = TRUE
  )
  rows <- lapply(1:8, function(i) {
    ke <- runif(1, 0.1, 0.8)
    v <- runif(1, 10, 40)
    data.frame(
      id = i, time = c(0, 1, 2, 4, 1, 2, 4), evid = c(1, 0, 0, 0, 0, 0, 0),
      dose = c(100, rep(NA, 6)), dur = c(0, rep(NA, 6)), input = c(1, rep(NA, 6)),
      out = c(NA, round(100 / v * exp(-ke * c(1, 2, 4)), 3), round(300 / v * exp(-ke * c(1, 2, 4)) + 1, 3)),
      outeq = c(NA, 1, 1, 1, 2, 2, 2)
    )
  })
  dat <- PM_data$new(do.call(rbind, rows), quiet = TRUE)
  p <- tempfile()
  dir.create(p)
  r1 <- fuzz_fit(m, dat, path = p, run = 1, cycles = 2, points = 30)
  r2 <- fuzz_fit(m, dat, path = p, run = 2, cycles = 3, points = 30)
  c1 <- quietly(PM_compare(r1, r2, outeq = 1))
  c2 <- quietly(PM_compare(r1, r2, outeq = 2))
  expect_false(isTRUE(all.equal(c1$popSl, c2$popSl)))

  op <- r1$op$data |> dplyr::filter(outeq == 2, icen == "median", pred.type == "post")
  expected <- lm(obs ~ pred, data = op)
  expect_equal(c2$postSl[1], unname(coef(expected)[2]), tolerance = 1e-8)
  expect_equal(c2$postR2[1], summary(expected)$r.squared, tolerance = 1e-8)
})

# 58 ---------------------------------------------------------------------------

test_that("PM_compare handles few support points and too few runs (#58)", {
  df <- data.frame(
    id = rep(1:3, each = 3), time = rep(c(0, 1, 4), 3), evid = rep(c(1, 0, 0), 3),
    dose = rep(c(100, NA, NA), 3), dur = rep(c(0, NA, NA), 3), input = rep(c(1, NA, NA), 3),
    out = c(NA, 8, 4, NA, 7, 3, NA, 9, 5), outeq = rep(c(NA, 1, 1), 3)
  )
  p <- tempfile()
  dir.create(p)
  dat <- PM_data$new(df, quiet = TRUE)
  m <- fuzz_one_cmt_model()
  r1 <- fuzz_fit(m, dat, path = p, run = 1, cycles = 2, points = 20)
  r2 <- fuzz_fit(m, dat, path = p, run = 2, cycles = 0, prior = r1)
  expect_lte(nrow(r1$final$popPoints), 3)

  cmp <- quietly(PM_compare(r1, r1))
  expect_s3_class(cmp, "PM_compare")
  expect_true(all(is.na(cmp$pval)))

  expect_error(
    suppressWarnings(PM_compare(r1, r2)),
    "At least two"
  )
})

# 59 ---------------------------------------------------------------------------

test_that("summary() of a PM_result summarizes op, final and cycle (#59)", {
  fit <- fuzz_iv_fit()
  s <- summary(fit)
  expect_s3_class(s, "summary.PM_result")
  expect_s3_class(s$op, "summary.PM_op")
  expect_s3_class(s$final, "summary.PM_final")
  expect_s3_class(s$cycle, "summary.PM_cycle")
})

# 38 ---------------------------------------------------------------------------

test_that("PM_opt works with data-frame poppar and auc/max/min weights (#38)", {
  mod <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- -ka * x[1] + b[1]
      dx[2] <- ka * x[1] - ke * x[2]
    },
    out = function() {
      y[1] <- x[2] / v
    },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  d <- PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2, 4, 8, 12), dur = c(0, NA, NA, NA, NA, NA),
    dose = c(100, NA, NA, NA, NA, NA), input = c(1, NA, NA, NA, NA, NA),
    out = c(NA, -1, -1, -1, -1, -1), outeq = c(NA, 1, 1, 1, 1, 1)
  ), quiet = TRUE)
  pts <- data.frame(ka = c(0.5, 1, 1.5), ke = c(0.1, 0.2, 0.3), v = c(8, 10, 15), prob = c(0.3, 0.4, 0.3))

  o1 <- quietly(PM_opt$new(pts, model = mod, data = d, nsamp = 1))
  expect_s3_class(o1, "PM_opt")
  expect_length(o1$sampleTime, 1)
  expect_true(is.finite(o1$bayesRisk))

  s <- quietly(PM_sim$new(poppar = pts[, 1:3], model = mod, data = d, quiet = TRUE))
  for (w in list(list(auc = 1), list(max = 1), list(min = 1))) {
    o2 <- quietly(PM_opt$new(s, nsamp = 1, weight = w))
    expect_s3_class(o2, "PM_opt")
  }

  # the probability column is found by name, wherever it is
  o3 <- quietly(PM_opt$new(pts[, c(4, 1:3)], model = mod, data = d, nsamp = 1))
  expect_equal(o3$sampleTime, o1$sampleTime)
  expect_equal(o3$bayesRisk, o1$bayesRisk)

  # a list of weights, means and covariance is sampled (nsim, 100 by default)
  prior <- list(
    wt = 1, mean = list(ka = 1, ke = 0.2, v = 10),
    cov = diag(c(0.01, 0.001, 1))
  )
  set.seed(1)
  o4 <- quietly(PM_opt$new(prior, model = mod, data = d, nsamp = 1, nsim = 20))
  expect_s3_class(o4, "PM_opt")
  expect_true(is.finite(o4$bayesRisk))

  # underlying errors are kept as the parent error
  err <- tryCatch(PM_opt$new(pts, model = mod, data = d, nsamp = 1, weight = list(auc = 2)), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err$parent), "do not sum to 1")
})

test_that("PM_opt takes mmInt pairs, weight sums near 1, and simulated poppar without data", {
  mod <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- -ka * x[1] + b[1]
      dx[2] <- ka * x[1] - ke * x[2]
    },
    out = function() {
      y[1] <- x[2] / v
    },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  two_subjects <- PM_data$new(data.frame(
    id = rep(c(1, 2), each = 6), time = rep(c(0, 1, 2, 4, 8, 12), 2),
    dur = rep(c(0, NA, NA, NA, NA, NA), 2),
    dose = rep(c(100, NA, NA, NA, NA, NA), 2), input = rep(c(1, NA, NA, NA, NA, NA), 2),
    out = rep(c(NA, -1, -1, -1, -1, -1), 2), outeq = rep(c(NA, 1, 1, 1, 1, 1), 2)
  ), quiet = TRUE)
  pts <- data.frame(ka = c(0.5, 1, 1.5), ke = c(0.1, 0.2, 0.3), v = c(8, 10, 15), prob = c(0.3, 0.4, 0.3))

  # a plain vector of start/stop pairs means the same as a list of intervals
  as_list <- quietly(PM_opt$new(pts, model = mod, data = two_subjects, nsamp = 1, mmInt = list(c(0, 2), c(6, 10))))
  as_pairs <- quietly(PM_opt$new(pts, model = mod, data = two_subjects, nsamp = 1, mmInt = c(0, 2, 6, 10)))
  expect_equal(as_pairs$sampleTime, as_list$sampleTime)
  expect_equal(as_pairs$mmInt, as_list$mmInt)
  expect_true(all(as_pairs$sampleTime <= 2 | (as_pairs$sampleTime >= 6 & as_pairs$sampleTime <= 10)))

  err <- tryCatch(PM_opt$new(pts, model = mod, data = two_subjects, nsamp = 1, mmInt = c(0, 2, 6)), error = function(e) e)
  expect_match(conditionMessage(err$parent), "start/stop pairs")
  err <- tryCatch(PM_opt$new(pts, model = mod, data = two_subjects, nsamp = 1, mmInt = c(100, 200)), error = function(e) e)
  expect_match(conditionMessage(err$parent), "No simulated observations")

  # weights that sum to 1 only up to floating point are accepted
  s <- quietly(PM_sim$new(poppar = pts[, 1:3], model = mod, data = two_subjects, quiet = TRUE))
  o <- quietly(PM_opt$new(s, nsamp = 1, weight = list(auc = 0.1, max = 0.2, none = 0.7)))
  expect_s3_class(o, "PM_opt")

  # an already simulated poppar needs no data: each subject keeps its row
  res <- quietly(o$.__enclos_env__$private$make(poppar = s, model = NULL, data = NULL, nsamp = 1))
  expect_equal(as.character(res$all_mm$id), c("1", "2"))
})

test_that("PM_opt with usePost = TRUE gives individual sampling times", {
  o <- quietly(PM_opt$new(NPex, usePost = TRUE, include = 1:2, nsamp = 1, predInt = 1))
  expect_s3_class(o, "PM_opt")
  expect_true(is.finite(o$bayesRisk))
  res <- quietly(o$.__enclos_env__$private$make(poppar = NPex, model = NULL, data = NULL, nsamp = 1, predInt = 1, usePost = TRUE, include = 1:2))
  expect_equal(as.character(res$all_mm$id), c("1", "2"))
  # the simulation is a real PM_sim, with its methods
  expect_true(inherits(o$simdata, "R6") && is.function(o$simdata$summary))
  expect_no_error(o$simdata$summary())
  # the simulation keeps each subject's parameter sets, so it can be reused
  expect_setequal(as.character(unique(o$simdata$data$parValues$id)), c("1", "2"))
  again <- quietly(PM_opt$new(o$simdata, nsamp = 1))
  # with the posterior probabilities kept, reuse gives the same answer
  expect_equal(again$bayesRisk, o$bayesRisk)
  expect_equal(again$sampleTime, o$sampleTime)
  expect_error(
    PM_opt$new(NPex, usePost = TRUE, include = 1:2, nsamp = 1, weight = list(auc = 1)),
    "Unable to calculate"
  )
})

# 61 ---------------------------------------------------------------------------

test_that("PM_pta accepts a plain list of PM_sim objects and rejects other lists clearly (#61)", {
  mod <- PM_model$new(
    pri = list(ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- rateiv[1] - ke * x[1]
    },
    out = function() {
      y[1] <- x[1] / v
    },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  d <- PM_data$new(data.frame(
    id = 1, time = c(0, 1, 2), dur = c(1, NA, NA), dose = c(100, NA, NA),
    input = c(1, NA, NA), out = c(NA, -1, -1), outeq = c(NA, 1, 1)
  ), quiet = TRUE)
  s <- quietly(PM_sim$new(poppar = data.frame(ke = c(0.2, 0.3), v = c(10, 12)), model = mod, data = d, quiet = TRUE))

  pta <- quietly(PM_pta$new(list(s, s), target = 1, target_type = "max", success = 1, outeq = 1))
  expect_s3_class(pta, "PM_pta")
  pta2 <- quietly(PM_pta$new(list(s, s), target = 1, target_type = "max", success = 1))
  expect_s3_class(pta2, "PM_pta")

  # each template of a simulation in the list is its own regimen
  d2 <- PM_data$new(data.frame(
    id = rep(1:2, each = 3), time = rep(c(0, 1, 2), 2), dur = rep(c(1, NA, NA), 2),
    dose = c(100, NA, NA, 1000, NA, NA), input = rep(c(1, NA, NA), 2),
    out = rep(c(NA, -1, -1), 2), outeq = rep(c(NA, 1, 1), 2)
  ), quiet = TRUE)
  s2 <- quietly(PM_sim$new(poppar = data.frame(ke = c(0.2, 0.3), v = c(10, 12)), model = mod, data = d2, quiet = TRUE))
  single <- quietly(PM_pta$new(s2, target = 20, target_type = "max", success = 1))
  listed <- quietly(PM_pta$new(list(s2), target = 20, target_type = "max", success = 1))
  expect_equal(listed$data$data$prop_success, single$data$data$prop_success)
  expect_equal(length(unique(listed$data$data$reg_num)), 2)

  expect_error(
    PM_pta$new(list(1, "a"), target = 1, target_type = "max", success = 1),
    "must contain only"
  )
})

test_that("PM_pta of a list of simulations defaults to the model's first output", {
  mod <- PM_model$new(
    pri = list(ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- rateiv[1] - ke * x[1]
    },
    out = function() {
      y[z] <- x[1] / v
      y[a] <- x[1]
    },
    err = list(z = proportional(2, c(0.1, 0.1, 0, 0)), a = proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  d <- PM_data$new(data.frame(
    id = 1, time = c(0, 1, 1, 2, 2), dur = c(1, NA, NA, NA, NA), dose = c(100, NA, NA, NA, NA),
    input = c(1, NA, NA, NA, NA), out = c(NA, -1, -1, -1, -1), outeq = c(NA, "z", "a", "z", "a")
  ), quiet = TRUE)
  s <- quietly(PM_sim$new(poppar = data.frame(ke = c(0.2, 0.3), v = c(10, 12)), model = mod, data = d, quiet = TRUE))
  single <- quietly(PM_pta$new(s, target = 50, target_type = "max", success = 1))
  listed <- quietly(PM_pta$new(list(s), target = 50, target_type = "max", success = 1))
  # concentration z peaks near 9 and amount a near 90, so they differ at 50
  expect_equal(listed$data$data$prop_success, single$data$data$prop_success)
  expect_equal(single$data$data$prop_success, quietly(PM_pta$new(s, target = 50, target_type = "max", success = 1, outeq = "z"))$data$data$prop_success)
})
