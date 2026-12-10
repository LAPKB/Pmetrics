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
    "must match the DSL outputs"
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
