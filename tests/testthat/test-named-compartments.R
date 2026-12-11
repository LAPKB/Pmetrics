# Compartments are labels, like inputs and outputs: `x[2]` is the compartment
# "2" and `x[gut]` the compartment "gut".

named_model <- function(...) {
  PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1), v = ab(1, 100), tlag = ab(0, 1)),
    eqn = function() {
      dx[gut] <- -ka * x[gut] + b[oral]
      dx[central] <- ka * x[gut] + rateiv[iv] - ke * x[central]
    },
    lag = function() lag[oral] <- tlag,
    out = function() y[cp] <- x[central] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = "cp")),
    quiet = TRUE,
    ...
  )
}

named_data <- function() {
  PM_data$new(data.frame(
    id = "1", time = c(0, 0, 1, 2), evid = c(1L, 1L, 0L, 0L),
    dose = c(100, 50, NA, NA), dur = c(0, 1, NA, NA),
    input = c("oral", "iv", NA, NA), out = c(NA, NA, -1, -1),
    outeq = c(NA, NA, "cp", "cp")
  ), quiet = TRUE)
}

named_theta <- matrix(c(1, 0.2, 10, 0.1), nrow = 1, dimnames = list(NULL, c("ka", "ke", "v", "tlag")))

testthat::test_that("named compartments become DSL states", {
  model <- named_model()
  testthat::expect_match(model$dsl, "states = gut, central", fixed = TRUE)
  testthat::expect_match(model$dsl, "dx(gut) = ", fixed = TRUE)
  testthat::expect_match(model$dsl, "out(cp) = central / v", fixed = TRUE)
  testthat::expect_identical(model$model_list$states, c("gut", "central"))
})

testthat::test_that("numbered and named compartments can be mixed", {
  model <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() {
      dx[gut] <- -ka * x[gut] + b[1]
      dx[2] <- ka * x[gut] - ke * x[2]
    },
    out = function() y[1] <- x[2] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  testthat::expect_match(model$dsl, "states = x2, gut", fixed = TRUE)
  testthat::expect_identical(model$model_list$states, c("2", "gut"))

  data <- PM_data$new(data.frame(
    id = "1", time = c(0, 1), evid = c(1L, 0L), dose = c(100, NA), dur = c(0, NA),
    input = c("1", NA), out = c(NA, -1), outeq = c(NA, "1")
  ), quiet = TRUE)
  theta <- matrix(c(1, 0.2, 10), nrow = 1, dimnames = list(NULL, c("ka", "ke", "v")))
  sim <- model$sim(data, theta)
  testthat::expect_type(sim$comp, "character")
  testthat::expect_setequal(unique(sim$comp), c("2", "gut"))
})

testthat::test_that("all-numbered models render as before", {
  model <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() dx[1] <- rateiv[1] - ke * x[1],
    out = function() y[1] <- x[1] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  testthat::expect_match(model$dsl, "states = x1\n", fixed = TRUE)
  testthat::expect_match(model$dsl, "dx(x1) = ", fixed = TRUE)
  testthat::expect_identical(model$model_list$states, "1")
})

testthat::test_that("simulations report compartments by label", {
  model <- named_model()
  sim <- model$sim(named_data(), named_theta)
  testthat::expect_identical(unique(sim$comp), c("gut", "central"))
  testthat::expect_false(any(c("state_index", "state_name") %in% names(sim)))

  ps <- PM_sim$new(
    poppar = data.frame(ka = 1, ke = 0.2, v = 10, tlag = 0.1),
    model = model, data = named_data(), quiet = TRUE
  )
  testthat::expect_identical(unique(ps$data$amt$comp), c("gut", "central"))
  # Observations appear once, not once per compartment.
  testthat::expect_equal(nrow(ps$data$obs), 2)
})

testthat::test_that("a compartment name must not reuse a variable or reserved name", {
  msgs <- testthat::capture_messages(bad <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1)),
    eqn = function() {
      dx[ka] <- -ke * x[ka] + b[1]
    },
    out = function() y[1] <- x[ka],
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("Compartment x[ka] has the same name as a parameter", msgs, fixed = TRUE)))

  # `x[x2]` would render as the same DSL state as `x[2]`.
  msgs <- testthat::capture_messages(PM_model$new(
    pri = list(ke = ab(0.01, 1)),
    eqn = function() {
      dx[2] <- -ke * x[2] + b[1]
      dx[x2] <- ke * x[2]
    },
    out = function() y[1] <- x[2],
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("x2", msgs)))

  msgs <- testthat::capture_messages(PM_model$new(
    pri = list(ke = ab(0.01, 1)),
    eqn = function() dx[time] <- -ke * x[time] + b[1],
    out = function() y[1] <- x[time],
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("time", msgs)))
})

testthat::test_that("analytical models reject named compartments", {
  testthat::expect_error(
    suppressMessages(PM_model$new(
      pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
      eqn = function() {
        one_comp_iv
      },
      out = function() y[1] <- x[central] / v,
      err = list(proportional(2, c(0.1, 0.1, 0, 0)))
    )),
    "numbered compartments"
  )
})

testthat::test_that("the model diagram uses compartment labels", {
  model <- named_model(compile = FALSE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  res <- suppressMessages(plot(model, print = FALSE))
  testthat::expect_identical(res$compartments, c("gut", "central"))
  elim <- Filter(function(c) is.na(c$to), res$connections)
  testthat::expect_identical(vapply(elim, `[[`, "", "from"), "central")
})

testthat::test_that("compartments become labels only in simulation amounts", {
  sim_data <- structure(
    list(amt = data.frame(id = "1", nsim = 1, time = 0, out = 1, comp = c(1, 2))),
    class = c("PM_sim_data", "list")
  )
  testthat::expect_identical(PM_upgrade(sim_data)$amt$comp, c("1", "2"))

  # In ordinary data `comp` may be a numeric covariate.
  data <- PM_data$new(data.frame(
    id = "1", time = c(0, 1), evid = c(1L, 0L), dose = c(100, NA), dur = c(0, NA),
    input = c(1, NA), out = c(NA, 5), outeq = c(NA, 1), comp = c(2.5, 2.5)
  ), quiet = TRUE)
  testthat::expect_type(data$standard_data$comp, "double")
})

testthat::test_that("compartment names keep their case in the diagram", {
  model <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() {
      dx[Gut] <- -ka * x[Gut] + b[1]
      dx[Central] <- ka * x[Gut] - ke * x[Central]
    },
    out = function() y[1] <- x[Central] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    compile = FALSE
  )
  testthat::expect_identical(model$model_list$states, c("Gut", "Central"))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  res <- suppressMessages(plot(model, print = FALSE))
  testthat::expect_identical(res$compartments, c("Gut", "Central"))
})

testthat::test_that("DSL keywords cannot name a compartment", {
  msgs <- testthat::capture_messages(PM_model$new(
    pri = list(ke = ab(0.01, 1)),
    eqn = function() dx[init] <- -ke * x[init] + b[1],
    out = function() y[1] <- x[init],
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("init", msgs)))
})

testthat::test_that("an invalid compartment name gets a clear message", {
  testthat::expect_error(
    suppressMessages(PM_model$new(
      pri = list(ke = ab(0.01, 1)),
      eqn = function() dx["my-gut"] <- -ke * x["my-gut"] + b[1],
      out = function() y[1] <- x["my-gut"],
      err = list(proportional(2, c(0.1, 0.1, 0, 0)))
    )),
    "cannot be used as a label"
  )
})

testthat::test_that("array states from a DSL model keep their declared order", {
  dsl <- "
name = transit
kind = ode
params = ktr, k, v
states = transit[2], central
outputs = cp
dx(transit[0]) = bolus(oral) - ktr * transit[0]
dx(transit[1]) = ktr * transit[0] - ktr * transit[1]
dx(central) = ktr * transit[1] - k * central
out(cp) = central / v ~ continuous()
"
  model <- PM_model$from_dsl(
    dsl,
    pri = list(ktr = ab(0.1, 2), k = ab(0.01, 1), v = ab(1, 100)),
    err = list(cp = proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  data <- PM_data$new(data.frame(
    id = "1", time = c(0, 1), evid = c(1L, 0L), dose = c(100, NA), dur = c(0, NA),
    input = c("oral", NA), out = c(NA, -1), outeq = c(NA, "cp")
  ), quiet = TRUE)
  ps <- PM_sim$new(poppar = data.frame(ktr = 1, k = 0.2, v = 10), model = model, data = data, quiet = TRUE)
  testthat::expect_identical(unique(ps$data$amt$comp), c("transit[0]", "transit[1]", "central"))
})

testthat::test_that("old simulations map compartment positions to array slots", {
  dsl <- "
name = transit
kind = ode
params = ktr, k, v
states = transit[2], central
outputs = cp
dx(transit[0]) = bolus(oral) - ktr * transit[0]
dx(transit[1]) = ktr * transit[0] - ktr * transit[1]
dx(central) = ktr * transit[1] - k * central
out(cp) = central / v ~ continuous()
"
  model <- PM_model$from_dsl(
    dsl,
    pri = list(ktr = ab(0.1, 2), k = ab(0.01, 1), v = ab(1, 100)),
    err = list(cp = proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  testthat::expect_identical(model$model_list$states, c("transit[0]", "transit[1]", "central"))
  data <- PM_data$new(data.frame(
    id = "1", time = c(0, 1), evid = c(1L, 0L), dose = c(100, NA), dur = c(0, NA),
    input = c("oral", NA), out = c(NA, -1), outeq = c(NA, "cp")
  ), quiet = TRUE)
  ps <- PM_sim$new(poppar = data.frame(ktr = 1, k = 0.2, v = 10), model = model, data = data, quiet = TRUE)
  old <- ps$clone(deep = TRUE)
  old$data$amt$comp <- match(old$data$amt$comp, model$model_list$states) + 0
  old$data$model$model_list$label_scheme <- NULL
  loaded <- PM_sim$new(old)
  testthat::expect_identical(loaded$data$amt$comp, ps$data$amt$comp)
})
