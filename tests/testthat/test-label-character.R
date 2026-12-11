# INPUT, OUTEQ and compartment labels are character from data to results.
# A number in a label is only a name: "1.5" stays "1.5", "01" stays "01".

label_col <- getFromNamespace("pm_label_col", "Pmetrics")

testthat::test_that("labels are written as given, never rounded", {
  testthat::expect_identical(label_col(c(1, 1.5, 2)), c("1", "1.5", "2"))
  testthat::expect_identical(label_col(1.123456789), "1.123456789")
  testthat::expect_identical(label_col(12345678), "12345678")
  testthat::expect_identical(label_col(c("01", "1.5", "cp")), c("01", "1.5", "cp"))
  # The one normalisation pharmsol also makes: a whole number written "1.0".
  testthat::expect_identical(label_col(c("1.0", "2.00")), c("1", "2"))
})

testthat::test_that("PM_data keeps a 1.5 label as 1.5", {
  data <- PM_data$new(data.frame(
    id = "1", time = c(0, 1), evid = c(1L, 0L), dose = c(100, NA), dur = c(0, NA),
    input = c(1, NA), out = c(NA, 5), outeq = c(NA, 1.5)
  ), quiet = TRUE)
  testthat::expect_identical(data$standard_data$outeq, c(NA, "1.5"))
  testthat::expect_identical(data$standard_data$input, c("1", NA))
})

testthat::test_that("an error model for output 1.5 is not bound to output 1", {
  err_label <- getFromNamespace("pm_err_label", "Pmetrics")
  testthat::expect_identical(err_label(additive(1, c(0.1, 0, 0, 0), outeq = 1.5), 1), "1.5")

  msgs <- testthat::capture_messages(model <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() dx[1] <- rateiv[1] - ke * x[1],
    out = function() y[1] <- x[1] / v,
    err = list(additive(1, c(0.1, 0, 0, 0), outeq = 1.5)),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("1.5", msgs, fixed = TRUE)))
  testthat::expect_null(model$dsl)
})

testthat::test_that("copy() quotes labels R would read back as a different number", {
  code <- getFromNamespace("pm_err_label_code", "Pmetrics")
  testthat::expect_identical(code(additive(1, c(0.1, 0, 0, 0), outeq = 1)), "1")
  testthat::expect_identical(code(additive(1, c(0.1, 0, 0, 0), outeq = "01")), "\"01\"")
  testthat::expect_identical(code(additive(1, c(0.1, 0, 0, 0), outeq = 1.5)), "\"1.5\"")
  testthat::expect_identical(code(additive(1, c(0.1, 0, 0, 0), outeq = "cp")), "\"cp\"")
})

testthat::test_that("settings.json binds error models only to an exact output label", {
  write_settings <- getFromNamespace("write_settings_json", "Pmetrics")
  path <- withr::local_tempfile(fileext = ".json")
  args <- list(
    path = path, param_ranges = list(ke = c(0.01, 1)),
    outputs = c("cp", "CP"), algorithm = "NPAG", cycles = 1, idelta = 0.1,
    tad = 0, prior = "sobol", points = 10, seed = 1
  )
  args$error_models <- list(
    additive(1, c(0.1, 0, 0, 0), outeq = "cp"),
    proportional(2, c(0.1, 0, 0, 0), outeq = "Cp")
  )
  testthat::expect_error(do.call(write_settings, args), "exactly")

  args$error_models[[2]] <- proportional(2, c(0.1, 0, 0, 0), outeq = "CP")
  do.call(write_settings, args)
  models <- jsonlite::read_json(path)$errormodels$models
  testthat::expect_setequal(names(models), c("cp", "CP"))
  testthat::expect_named(models$CP, "Proportional")
})

testthat::test_that("named labels stay character from fit to plots and simulation", {
  model <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() {
      dx[gut] <- -ka * x[gut] + b[tacrolimus]
      dx[central] <- ka * x[gut] + rateiv[tacrolimus] - ke * x[central]
    },
    out = function() {
      y[cp] <- x[central] / v
      y[10] <- x[gut] / v
    },
    err = list(
      proportional(2, c(0.1, 0.1, 0, 0), outeq = "cp"),
      additive(1, c(0.1, 0.1, 0, 0), outeq = 10)
    ),
    quiet = TRUE
  )
  data <- PM_data$new(data.frame(
    id = rep(c("a", "b"), each = 5),
    time = rep(c(0, 1, 1, 4, 4), 2),
    evid = rep(c(1L, 0L, 0L, 0L, 0L), 2),
    dose = rep(c(100, NA, NA, NA, NA), 2),
    dur = rep(c(0, NA, NA, NA, NA), 2),
    input = rep(c("tacrolimus", NA, NA, NA, NA), 2),
    out = c(NA, 5, 3, 2, 1, NA, 6, 4, 2.5, 1.2),
    outeq = rep(c(NA, "cp", "10", "cp", "10"), 2)
  ), quiet = TRUE)

  res <- model$fit(
    data = data, path = withr::local_tempdir(), cycles = 2, points = 20,
    report = "none", quiet = TRUE
  )

  label_tables <- list(
    data = res$data$standard_data, op = res$op$data, pop = res$pop$data,
    post = res$post$data, gamlam = res$cycle$data$gamlam
  )
  for (nm in names(label_tables)) {
    tbl <- label_tables[[nm]]
    testthat::expect_type(tbl$outeq, "character")
    labels <- unique(stats::na.omit(tbl$outeq))
    testthat::expect_true(all(labels %in% c("cp", "10")), info = nm)
  }
  testthat::expect_type(res$data$standard_data$input, "character")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (oq in c("cp", "10")) {
    testthat::expect_no_error(plot(res$op, outeq = oq, print = FALSE))
    testthat::expect_no_error(plot(res$data, outeq = oq, print = FALSE))
  }
  testthat::expect_error(plot(res$op, outeq = "1", print = FALSE), "not present")

  sim <- suppressMessages(PM_sim$new(poppar = res, nsim = 2, quiet = TRUE))
  testthat::expect_type(sim$data$obs$outeq, "character")
  testthat::expect_setequal(unique(sim$data$obs$outeq), c("cp", "10"))
  testthat::expect_type(sim$data$amt$comp, "character")
  testthat::expect_setequal(unique(sim$data$amt$comp), c("gut", "central"))
  testthat::expect_no_error(plot(sim, outeq = "10", print = FALSE))
  testthat::expect_error(plot(sim, outeq = "1", print = FALSE))
})

testthat::test_that("old simulations from R models keep their output numbers", {
  # `y[2]` declared before `y[1]`: the stored number is the label, not a
  # position in declaration order.
  model <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() dx[1] <- rateiv[1] - ke * x[1],
    out = function() {
      y[2] <- 2 * x[1] / v
      y[1] <- x[1] / v
    },
    err = list(
      proportional(2, c(0.1, 0, 0, 0), outeq = 2),
      proportional(2, c(0.1, 0, 0, 0), outeq = 1)
    ),
    compile = FALSE, quiet = TRUE
  )
  old <- simEx$clone(deep = TRUE)
  old$data$model <- model
  old$data$obs$outeq <- rep(c(1, 2), length.out = nrow(old$data$obs))
  loaded <- PM_sim$new(old)
  testthat::expect_identical(
    loaded$data$obs$outeq,
    as.character(rep(c(1, 2), length.out = nrow(old$data$obs)))
  )
})

testthat::test_that("upgrading leaves numeric parameter tables alone", {
  params <- data.frame(id = "1", nsim = 1, comp = 0.5, outeq = 2.5, input = 1)
  testthat::expect_identical(PM_upgrade(params), params)

  old <- simEx$clone(deep = TRUE)
  old$data$parValues$comp <- 0.25
  old$data$template$data$outeq <- as.numeric(old$data$template$data$outeq)
  loaded <- PM_sim$new(old)
  testthat::expect_type(loaded$data$parValues$comp, "double")
  testthat::expect_type(loaded$data$template$data$outeq, "character")
})

testthat::test_that("model indices keep labels exactly as written", {
  state_labels <- getFromNamespace("model_state_labels", "Pmetrics")
  state_ident <- getFromNamespace("pm_state_ident", "Pmetrics")
  arg_list <- list(
    eqn = function() {
      dx[1] <- -x[1]
      dx["01"] <- x[1] - x["01"]
      dx[10] <- x["01"]
      dx[2] <- 0
    },
    out = function() y[1] <- x[1]
  )
  testthat::expect_identical(state_labels(arg_list), c("01", "1", "2", "10"))
  testthat::expect_identical(state_ident(c("1", "01", "gut")), c("x1", "x01", "gut"))

  testthat::expect_error(
    suppressMessages(PM_model$new(
      pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
      eqn = function() dx[1] <- rateiv[1] - ke * x[1],
      out = function() y[1.5] <- x[1] / v,
      err = list(additive(1, c(0.1, 0, 0, 0), outeq = 1.5))
    )),
    "cannot be used as a label"
  )
})

testthat::test_that("op, pop and post summaries reject an unknown output label", {
  testthat::expect_error(summary(NPex$op, outeq = "01"), "not present")
  testthat::expect_error(summary(NPex$op, outeq = 1.5), "not present")
  testthat::expect_error(summary(NPex$pop, outeq = "Cp"), "not present")
  testthat::expect_error(summary(NPex$post, outeq = "2"), "not present")
  testthat::expect_no_error(summary(NPex$op, outeq = 1))
})
