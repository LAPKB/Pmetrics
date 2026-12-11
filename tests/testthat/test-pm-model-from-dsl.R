simple_dsl <- "
name = simple_iv
kind = ode
params = k, v
states = central
outputs = cp
dx(central) = infusion(1) - k * central
out(cp) = central / v ~ continuous()
"

testthat::test_that("PM_model$from_dsl creates a model from DSL text", {
  model <- PM_model$from_dsl(
    simple_dsl,
    pri = list(v = ab(1, 100), k = ab(0.01, 2)),
    err = list(cp = proportional(1, c(0.1, 0, 0, 0))),
    solver = "TSIT45",
    quiet = TRUE
  )

  expect_s3_class(model, "PM_model")
  expect_identical(model$dsl, simple_dsl)
  expect_identical(model$model_list$parameters, c("k", "v"))
  expect_identical(names(model$model_list$pri), c("k", "v"))
  expect_identical(model$model_list$outputs, "cp")
  expect_identical(model$model_list$solver, "tsit45")
  expect_identical(model$model_list$route_inputs$infusion, "1")
  expect_identical(model$model_list$err[[1]]$outeq, "cp")
  expect_true(isTRUE(model$model_list$from_dsl))
})

testthat::test_that("PM_model$from_dsl accepts named routes and outputs without a mapping", {
  dsl <- "
name = named_routes
kind = ode
params = k
states = central
outputs = cp
dx(central) = bolus(oral) + infusion(iv) - k * central
out(cp) = central ~ continuous()
"

  model <- PM_model$from_dsl(
    dsl,
    pri = list(k = ab(0.01, 2)),
    err = list(cp = additive(1, c(1, 0, 0, 0))),
    quiet = TRUE
  )

  expect_identical(model$model_list$route_inputs$bolus, "oral")
  expect_identical(model$model_list$route_inputs$infusion, "iv")
  expect_identical(model$model_list$err[[1]]$outeq, "cp")

  # The data carries the same labels the DSL declares; nothing is renumbered.
  data <- PM_data$new(
    data.frame(
      id = c("1", "1"), time = c(0, 1), evid = c(1L, 0L),
      dose = c(100, NA), dur = c(0, NA), input = c("oral", NA),
      out = c(NA, 80), outeq = c(NA, "cp")
    ),
    quiet = TRUE
  )
  simulated <- model$sim(data, matrix(0.2, nrow = 1), quiet = TRUE)
  expect_equal(nrow(simulated), 1)

  run_root <- withr::local_tempdir(pattern = "from-dsl-fit-")
  fitted <- model$fit(
    data = data, path = run_root, run = 1, cycles = 1, points = 5,
    overwrite = TRUE, report = "none", quiet = TRUE
  )
  expect_s3_class(fitted, "PM_result")
})

testthat::test_that("PM_model$from_dsl validates Pmetrics settings", {
  expect_error(
    PM_model$from_dsl(
      simple_dsl,
      pri = list(k = ab(0.01, 2)),
      err = list(cp = proportional(1, c(0.1, 0, 0, 0))),
      quiet = TRUE
    ),
    "does not match the DSL parameters"
  )

  expect_error(
    PM_model$from_dsl(
      simple_dsl,
      pri = list(k = ab(0.01, 2), v = ab(1, 100)),
      err = list(wrong = proportional(1, c(0.1, 0, 0, 0))),
      quiet = TRUE
    ),
    "one error model for each DSL output"
  )
})

testthat::test_that("A numeric error model outeq matches a numeric output label", {
  numeric_output_dsl <- gsub("cp", "1", simple_dsl, fixed = TRUE)

  model <- PM_model$from_dsl(
    numeric_output_dsl,
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    err = list(proportional(1, c(0.1, 0, 0, 0), outeq = 1)),
    quiet = TRUE
  )

  expect_identical(model$model_list$outputs, "1")
  expect_identical(model$model_list$err[[1]]$outeq, "1")
  expect_identical(model$model_list$err[[1]]$flatten()$outeq, "1")
})

testthat::test_that("DSL models can be rebuilt", {
  model <- PM_model$from_dsl(
    simple_dsl,
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    err = list(cp = proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )

  rebuilt <- PM_model$new(model)
  expect_identical(rebuilt$dsl, model$dsl)
  expect_identical(rebuilt$model_list$parameters, model$model_list$parameters)
})

testthat::test_that("models saved by Pmetrics 3.2 with input_N/outeq_N labels are upgraded", {
  # Pmetrics 3.2 stored DSL with prefixed labels and prefixed the data to match.
  legacy_dsl <- "
name = legacy
kind = ode
params = k, v
states = central
outputs = outeq_1
dx(central) = infusion(input_1) - k * central
out(outeq_1) = central / v ~ continuous()
"
  current_dsl <- gsub("(input|outeq)_1", "1", legacy_dsl)
  model <- PM_model$from_dsl(
    current_dsl,
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    err = list(proportional(1, c(0.1, 0, 0, 0), outeq = 1)),
    quiet = TRUE
  )
  # Turn it into what a 3.2 object looked like after readRDS().
  model$dsl <- legacy_dsl
  model$model_list$outputs <- "outeq_1"
  model$model_list$routes <- "input_1"
  model$model_list$route_inputs <- list(bolus = character(0), infusion = "input_1")
  names(model$model_list$err) <- "outeq_1"
  model$model_list$err[[1]]$outeq <- "outeq_1"
  model$model_list$label_scheme <- NULL # 3.2 objects have no marker

  data <- PM_data$new(
    data.frame(
      id = c("1", "1"), time = c(0, 1), evid = c(1L, 0L),
      dose = c(100, NA), dur = c(1, NA), input = c("1", NA),
      out = c(NA, 1), outeq = c(NA, "1")
    ),
    quiet = TRUE
  )
  theta <- matrix(c(0.5, 10), nrow = 1, dimnames = list(NULL, c("k", "v")))

  expect_message(sim <- model$sim(data, theta), "older Pmetrics")
  expect_identical(unique(sim$outeq), "1")
  expect_false(grepl("outeq_1|input_1", model$dsl))
  expect_identical(model$model_list$outputs, "1")
  expect_identical(model$model_list$route_inputs$infusion, "1")
  expect_identical(model$model_list$err[[1]]$outeq, "1")
  expect_identical(names(model$model_list$err), "1")

  # A second call has nothing left to upgrade.
  expect_no_message(model$sim(data, theta))
})

testthat::test_that("R-defined models saved by Pmetrics 3.2 are re-rendered", {
  model <- PM_model$new(
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    eqn = function() {
      dx[1] <- rateiv[1] - k * x[1]
    },
    out = function() {
      y[1] <- x[1] / v
    },
    err = list(proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  model$dsl <- gsub("infusion\\(1\\)", "infusion(input_1)", model$dsl)
  model$dsl <- gsub("outputs = 1", "outputs = outeq_1", model$dsl)
  model$dsl <- gsub("out\\(1\\)", "out(outeq_1)", model$dsl)
  model$model_list$outputs <- NULL
  model$model_list$label_scheme <- NULL # 3.2 objects have no marker
  expect_match(model$dsl, "outeq_1")

  data <- PM_data$new(
    data.frame(
      id = c("1", "1"), time = c(0, 1), evid = c(1L, 0L),
      dose = c(100, NA), dur = c(1, NA), input = c("1", NA),
      out = c(NA, 1), outeq = c(NA, "1")
    ),
    quiet = TRUE
  )
  theta <- matrix(c(0.5, 10), nrow = 1, dimnames = list(NULL, c("k", "v")))

  expect_message(sim <- model$sim(data, theta), "older Pmetrics")
  expect_identical(unique(sim$outeq), "1")
  expect_false(grepl("outeq_1|input_1", model$dsl))
  expect_identical(model$model_list$outputs, "1")
})

testthat::test_that("current models may use input_N/outeq_N as ordinary labels", {
  dsl <- "
name = prefixed
kind = ode
params = k, v
states = central
outputs = outeq_1
dx(central) = infusion(input_1) - k * central
out(outeq_1) = central / v ~ continuous()
"
  model <- PM_model$from_dsl(
    dsl,
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    err = list(outeq_1 = proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  data <- PM_data$new(
    data.frame(
      id = c("1", "1"), time = c(0, 1), evid = c(1L, 0L),
      dose = c(100, NA), dur = c(1, NA), input = c("input_1", NA),
      out = c(NA, 1), outeq = c(NA, "outeq_1")
    ),
    quiet = TRUE
  )
  theta <- matrix(c(0.5, 10), nrow = 1, dimnames = list(NULL, c("k", "v")))

  expect_no_message(sim <- model$sim(data, theta))
  expect_identical(unique(sim$outeq), "outeq_1")
  expect_identical(model$dsl, dsl)
  expect_identical(PM_model$new(model, compile = FALSE)$model_list$outputs, "outeq_1")
})

testthat::test_that("DSL outputs that differ only in case keep their own error models", {
  dsl <- "
name = cased
kind = ode
params = k, v
states = central
outputs = cp, CP
dx(central) = infusion(1) - k * central
out(cp) = central / v ~ continuous()
out(CP) = 2 * central / v ~ continuous()
"
  named <- PM_model$from_dsl(
    dsl,
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    err = list(CP = additive(2, c(0.2, 0, 0, 0)), cp = proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  testthat::expect_identical(names(named$model_list$err), c("cp", "CP"))
  testthat::expect_identical(named$model_list$err$cp$type, "proportional")
  testthat::expect_identical(named$model_list$err$CP$type, "additive")

  unnamed <- PM_model$from_dsl(
    dsl,
    pri = list(k = ab(0.01, 2), v = ab(1, 100)),
    err = list(
      additive(2, c(0.2, 0, 0, 0), outeq = "CP"),
      proportional(1, c(0.1, 0, 0, 0), outeq = "cp")
    ),
    quiet = TRUE
  )
  testthat::expect_identical(unname(pm_err_labels(unnamed$model_list$err)), c("cp", "CP"))
  testthat::expect_identical(unnamed$model_list$err[[2]]$type, "additive")

  # A name that only matches by case is not the same output.
  testthat::expect_error(
    PM_model$from_dsl(
      dsl,
      pri = list(k = ab(0.01, 2), v = ab(1, 100)),
      err = list(Cp = additive(2, c(0.2, 0, 0, 0)), cp = proportional(1, c(0.1, 0, 0, 0))),
      quiet = TRUE
    ),
    "exactly"
  )
})
