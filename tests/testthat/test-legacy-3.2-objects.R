# Objects saved by Pmetrics 3.2 (see fixtures/legacy-3.2/README.md). They hold
# 3.2 method bodies, so they are always rebuilt through `PM_model$new()` or
# `PM_sim$new()` (as PM_load, PM_result and PM_sim do) before use.

legacy_fixture <- function(name) {
  readRDS(testthat::test_path("fixtures", "legacy-3.2", name))
}

current_data <- function(outeq = "1") {
  PM_data$new(
    data.frame(
      id = "1", time = c(0, 1, 2), evid = c(1L, 0L, 0L), dose = c(100, NA, NA),
      dur = c(1, NA, NA), input = c("1", NA, NA), out = c(NA, 5, 3),
      outeq = c(NA, outeq, outeq)
    ),
    quiet = TRUE
  )
}

theta <- matrix(c(0.5, 10), nrow = 1, dimnames = list(NULL, c("k", "v")))

testthat::test_that("a 3.2 DSL model with input_N/outeq_N labels is upgraded when rebuilt", {
  old <- legacy_fixture("dsl_model.rds")
  testthat::expect_match(old$dsl, "outeq_1")
  testthat::expect_null(old$model_list$label_scheme)

  testthat::expect_message(model <- PM_model$new(old), "older Pmetrics")
  testthat::expect_false(grepl("outeq_1|input_1", model$dsl))
  testthat::expect_identical(model$model_list$outputs, "1")
  testthat::expect_identical(model$model_list$route_inputs$infusion, "1")
  testthat::expect_identical(unname(pm_err_labels(model$model_list$err)), "1")
  testthat::expect_identical(model$model_list$label_scheme, "exact")

  sim <- model$sim(current_data(), theta)
  testthat::expect_identical(unique(sim$outeq), "1")
  testthat::expect_true(all(is.finite(sim$pred)))
})

testthat::test_that("a 3.2 R-defined model is re-rendered without prefixes when rebuilt", {
  old <- legacy_fixture("r_model.rds")
  testthat::expect_match(old$dsl, "outeq_1")

  model <- PM_model$new(old, quiet = TRUE)
  testthat::expect_false(grepl("outeq_1|input_1", model$dsl))
  testthat::expect_identical(model$model_list$outputs, "1")

  sim <- model$sim(current_data(), theta)
  testthat::expect_identical(unique(sim$outeq), "1")
})

testthat::test_that("a 3.2 simulation maps stored output positions to named outputs", {
  old <- legacy_fixture("sim_named.rds")
  testthat::expect_type(old$data$obs$outeq, "double")

  loaded <- PM_sim$new(old)
  testthat::expect_identical(unique(loaded$data$obs$outeq), "cp")
  testthat::expect_s3_class(loaded$data, "PM_sim_data")
  testthat::expect_identical(loaded$data$model$model_list$label_scheme, "exact")

  # PM_upgrade() takes the same route, so the position is not lost to a plain
  # number-to-text conversion first.
  upgraded <- PM_upgrade(old)
  testthat::expect_identical(unique(upgraded$data$obs$outeq), "cp")
  testthat::expect_identical(unique(PM_upgrade(old$data)$obs$outeq), "cp")
})

testthat::test_that("copy() keeps the position binding of error models saved without outeq", {
  # Error models saved before Pmetrics 3.2 had no `outeq` field; their place in
  # `err` named the output.
  OldErr <- R6::R6Class("PM_err", public = list(
    type = NULL, initial = NULL, coeff = NULL, fixed = FALSE,
    initialize = function(type, initial, coeff) {
      self$type <- type
      self$initial <- initial
      self$coeff <- coeff
    }
  ))
  model <- PM_model$new(
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    eqn = function() {
      dx[1] <- rateiv[1] - k * x[1]
    },
    out = function() {
      y[1] <- x[1] / v
      y[2] <- 2 * x[1] / v
    },
    err = list(
      proportional(1, c(0.1, 0, 0, 0), outeq = 1),
      additive(2, c(0.2, 0, 0, 0), outeq = 2)
    ),
    compile = FALSE,
    quiet = TRUE
  )
  model$arg_list$err <- list(
    OldErr$new("proportional", 1, c(0.1, 0, 0, 0)),
    OldErr$new("additive", 2, c(0.2, 0, 0, 0))
  )
  # Force the printed fallback instead of the clipboard.
  testthat::local_mocked_bindings(write_clip = function(...) stop("no clipboard"), .package = "clipr")
  code <- paste(utils::capture.output(model$copy()), collapse = "\n")
  testthat::expect_match(code, "proportional\\(1, .*outeq = 1\\)")
  testthat::expect_match(code, "additive\\(2, .*outeq = 2\\)")
})

testthat::test_that("a 3.2 simulation maps stored compartment positions to state names", {
  old <- legacy_fixture("sim_named.rds")
  testthat::expect_type(old$data$amt$comp, "double")
  loaded <- PM_sim$new(old)
  testthat::expect_identical(unique(loaded$data$amt$comp), "central")
  testthat::expect_identical(unique(PM_upgrade(old)$data$amt$comp), "central")
})

testthat::test_that("PM_upgrade rebuilds standalone models and labels cycle outputs", {
  model <- PM_upgrade(legacy_fixture("r_model.rds"), warn = FALSE)
  testthat::expect_identical(unique(model$sim(current_data(), theta)$outeq), "1")
  cycle <- NPex$cycle$data
  cycle$gamlam$outeq <- as.numeric(cycle$gamlam$outeq)
  testthat::expect_type(PM_upgrade(cycle)$gamlam$outeq, "character")
})

testthat::test_that("PM_load restores output-specific errors without CSV files", {
  run <- list(data = NPex$data, op = NPex$op$clone(deep = TRUE), model = PM_model$new(
    pri = list(k = ab(0.01, 2)), eqn = function() dx[1] <- rateiv[1] - k * x[1],
    out = function() {
      y[1] <- x[1]
      y[2] <- 2 * x[1]
    },
    err = list(additive(1, c(2, 0, 0, 0), outeq = 2), additive(1, c(1, 0, 0, 0))),
    quiet = TRUE
  ))
  run$op$data$outeq <- run$op$outeq <- rep_len(c(1, 2), length(run$op$obs))
  path <- withr::local_tempdir()
  save(run, file = file.path(path, "PMout.Rdata"))
  op <- PM_load(path = path)$op
  testthat::expect_equal(op$obsSD, run$op$outeq)
  testthat::expect_equal(op$data$wd, op$d / op$obsSD)
  testthat::expect_equal(op$data$wds, op$wd^2)
})
