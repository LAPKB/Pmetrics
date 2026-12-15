library(Pmetrics)

# Regression tests for PM_model construction, from_dsl, print and plot issues
# found by fuzzing (fuzz report entries 25, 31, 33, 41, 44, 45, 49, 51, 52, 54,
# 55, 56).

fuzz_pri <- function() list(ka = ab(0, 3), ke = ab(0, 1), v = ab(1, 100))

fuzz_dsl_one_output <- "
name = an
kind = ode
params = ka, ke, v
states = gut, central
outputs = cp
dx(gut) = bolus(oral) - ka * gut
dx(central) = ka * gut - ke * central
out(cp) = central / v
"

test_that("PM_model$new signals an error instead of returning a half-built model (31, 41)", {
  # 31: fewer error models than outputs
  expect_error(
    PM_model$new(
      pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
      eqn = function() {
        dx[1] <- -ke * x[1] + b[1]
        dx[2] <- x[1] / v
      },
      out = function() {
        y[1] <- x[1] / v
        y[2] <- x[2]
      },
      err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = 1)),
      compile = FALSE
    ),
    "aborted due to 1 error.*one error model for each output"
  )

  # 41: reserved name; the error is catchable and no object is returned
  m <- tryCatch(
    PM_model$new(
      pri = list(p1 = ab(-10, 10)),
      sec = function() {
        a <- p1
        b <- p1 * 2
      },
      eqn = function() {
        dx[1] <- -x[1] + b[1]
      },
      out = function() {
        y[1] <- x[1] + a + b
      },
      err = list(additive(1, c(0, 0.1, 0, 0))),
      quiet = TRUE, compile = FALSE
    ),
    error = function(e) "caught"
  )
  expect_identical(m, "caught")

  # an output assigned more than once is still one output needing one error model
  mod <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- -ke * x[1] + b[1]
    },
    out = function() {
      y[1] <- x[1] / v
      y[1] <- y[1] * 2
    },
    err = list(additive(1, c(0.1, 0, 0, 0))),
    compile = FALSE
  )
  expect_equal(mod$model_list$n_out, 1)
})

test_that("PM_model$fit aborts with an error on preflight failures (31)", {
  mod <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() {
      dx[1] <- -ke * x[1] + b[1]
    },
    out = function() {
      y[1] <- x[1] / v
    },
    err = list(additive(1, c(0.1, 0, 0, 0))),
    compile = FALSE
  )
  dat <- PM_data$new(data.frame(
    id = 1, time = c(0, 1), evid = c(1, 0), dose = c(100, NA), dur = c(0, NA),
    input = c(1, NA), out = c(NA, 5), outeq = c(NA, 1)
  ), quiet = TRUE)
  expect_error(
    mod$fit(data = dat, cycles = -1, quiet = TRUE),
    "PM_model\\$fit\\(\\) aborted"
  )
})

test_that("the documented AUC example has one error model per output (25)", {
  mod_list <- list(
    pri = list(ka = ab(0, 3), ke = ab(0, 1), v = ab(1, 100)),
    eqn = function() {
      dx[1] <- -ka * x[1]
      dx[2] <- rateiv[1] + ka * x[1] - ke * x[2]
      dx[3] <- x[1] / v
    },
    out = function() {
      y[1] <- x[2] / v
      y[2] <- x[3]
    },
    err = list(
      proportional(2, c(0.1, 0.15, 0, 0), outeq = 1),
      additive(1, c(0, 0, 0, 0), outeq = 2)
    )
  )
  mod <- PM_model$new(mod_list, compile = FALSE)
  expect_equal(mod$model_list$n_out, 2)

  mod_list$err <- mod_list$err[1]
  expect_error(PM_model$new(mod_list, compile = FALSE), "one error model for each output")
})

test_that("analytical templates check their required parameters (33)", {
  expect_error(
    PM_model$new(
      pri = list(ka = ab(0.1, 3), ke = ab(0.05, 1), v = ab(5, 50)),
      eqn = function() {
        two_comp_bolus
      },
      out = function() {
        y[1] <- x[2] / v
      },
      err = list(proportional(2, c(0.1, 0.1, 0, 0))),
      compile = FALSE
    ),
    "two_comp_bolus.*requires.*k23.*k32"
  )

  # parameters defined in sec satisfy the check
  mod <- PM_model$new(
    pri = list(ka = ab(0.1, 3), ke = ab(0.05, 1), q = ab(0, 1), v = ab(5, 50)),
    sec = function() {
      k23 <- q
      k32 <- q
    },
    eqn = function() {
      two_comp_bolus
    },
    out = function() {
      y[1] <- x[2] / v
    },
    err = list(proportional(2, c(0.1, 0.1, 0, 0))),
    compile = FALSE
  )
  expect_equal(mod$model_list$type, "Analytical")
})

test_that("a template parameter used only by the library's default output is not required", {
  m <- PM_model$new(
    pri = list(ke = ab(0.01, 1)),
    eqn = function() {
      one_comp_iv
    },
    out = function() y[1] <- x[1],
    err = list(additive(1, c(0.1, 0, 0, 0))),
    compile = FALSE
  )
  expect_s3_class(m, "PM_model")
})

test_that("from_dsl rejects err names that conflict with an explicit outeq (44)", {
  dsl <- "name = a\nkind = ode\nparams = ke, v\nstates = central\noutputs = cp, 2\ndx(central) = bolus(1) - ke * central\nout(cp) = central / v\nout(2) = central\n"
  expect_error(
    PM_model$from_dsl(dsl,
      pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
      err = list(
        cp = additive(1, c(0.1, 0, 0, 0), outeq = 2),
        "2" = proportional(1, c(0.1, 0, 0, 0), outeq = "cp")
      ),
      quiet = TRUE
    ),
    "name different outputs"
  )

  m <- PM_model$from_dsl(dsl,
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    err = list(
      "2" = proportional(1, c(0.1, 0, 0, 0), outeq = 2),
      cp = additive(1, c(0.1, 0, 0, 0))
    ),
    quiet = TRUE
  )
  # error models are put in the order of the DSL outputs
  expect_equal(
    unname(vapply(m$model_list$err, function(e) e$type, character(1))),
    c("additive", "proportional")
  )
})

test_that("a brace-less library template in eqn works (45)", {
  mod <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() one_comp_iv,
    out = function() y[1] <- x[1] / v,
    err = list(additive(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  expect_equal(mod$model_list$type, "Analytical")
  expect_equal(mod$model_list$name, "one_comp_iv")
  expect_match(mod$dsl, "structure = one_compartment")
})

test_that("plot is refused for DSL models; analytical plot uses the user's outputs; print shows outeq (49, 54)", {
  m <- PM_model$from_dsl(fuzz_dsl_one_output,
    pri = fuzz_pri(),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  expect_error(m$plot(), "not available for DSL-defined models")
  expect_error(plot(m), "not available for DSL-defined models")
  printed <- cli::ansi_strip(paste(capture.output(print(m), type = "message"), collapse = "\n"))
  expect_match(printed, "Output \"cp\": Additive")

  an <- PM_model$new(
    pri = fuzz_pri(),
    eqn = function() {
      one_comp_bolus
    },
    out = function() {
      y[1] <- x[2] / v
      y[2] <- x[1]
    },
    err = list(
      additive(0, c(1, 0, 0, 0), outeq = 1),
      additive(0, c(1, 0, 0, 0), outeq = 2)
    ),
    quiet = TRUE
  )
  plotted <- cli::ansi_strip(paste(capture.output(an$plot(print = FALSE), type = "message"), collapse = "\n"))
  expect_match(plotted, "2 outputs")
})

test_that("from_dsl accepts parameters that differ only by case (51)", {
  dsl <- "
name = m
kind = ode
params = ke, v, K, k
states = central
outputs = cp
dx(central) = infusion(input_1) - ke * central
out(cp) = central / v * K / k
"
  m <- PM_model$from_dsl(dsl,
    pri = list(ke = ab(0, 1), v = ab(1, 10), k = ab(3, 4), K = ab(1, 2)),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  mins <- vapply(m$model_list$pri, function(p) p$min, numeric(1))
  expect_equal(mins, c(ke = 0, v = 1, K = 1, k = 3))

  # case-insensitive fallback still works when unambiguous
  m2 <- PM_model$from_dsl(fuzz_dsl_one_output,
    pri = list(KA = ab(0, 3), ke = ab(0, 1), V = ab(1, 100)),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  expect_equal(names(m2$model_list$pri), c("ka", "ke", "v"))
})

test_that("extra statements next to a template, or an upper-case template name, are rejected (52)", {
  P <- fuzz_pri()
  err <- list(additive(0, c(1, 0, 0, 0)))
  expect_error(
    PM_model$new(
      pri = P,
      eqn = function() {
        one_comp_bolus
        dx[2] <- ka * x[1] - 5 * ke * x[2]
      },
      out = function() {
        y[1] <- x[2] / v
      },
      err = err, quiet = TRUE, compile = FALSE
    ),
    "must be the only statement in `eqn`"
  )
  expect_error(
    PM_model$new(
      pri = list(ka = ab(0, 3), cl = ab(0, 10), v = ab(1, 100)),
      eqn = function() {
        ke <- cl / v
        one_comp_bolus
      },
      out = function() {
        y[1] <- x[2] / v
      },
      err = err, quiet = TRUE, compile = FALSE
    ),
    "Move derived values"
  )
  expect_error(
    PM_model$new(
      pri = P,
      eqn = function() {
        ONE_COMP_BOLUS
      },
      out = function() {
        y[1] <- x[2] / v
      },
      err = err, quiet = TRUE, compile = FALSE
    ),
    "did you mean `one_comp_bolus`"
  )
})

test_that("a bare error model (not in a list) is accepted (55)", {
  mod <- PM_model$new(
    pri = fuzz_pri(),
    eqn = function() {
      one_comp_bolus
    },
    out = function() {
      y[1] <- x[2] / v
    },
    err = additive(0, c(1, 0, 0, 0)),
    quiet = TRUE, compile = FALSE
  )
  expect_length(mod$model_list$err, 1)

  m <- PM_model$from_dsl(fuzz_dsl_one_output,
    pri = fuzz_pri(),
    err = additive(0, c(1, 0, 0, 0), outeq = "cp"), quiet = TRUE
  )
  expect_equal(names(m$model_list$err), "cp")
})

test_that("from_dsl reports backend diagnostics, kind-less routes and multi-model text clearly (56)", {
  # (a) the diagnostic keeps its core message and quotes the offending line
  msg <- tryCatch(
    suppressMessages(PM_model$from_dsl("
name = m
kind = ode
params = ke, v
states = central
outputs = cp
if ke > 0.5 {
  z = 1
}
dx(central) = infusion(input_1) - ke * central
out(cp) = central / v
", pri = list(ke = ab(0, 1), v = ab(1, 10)), err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE)),
    error = function(e) cli::ansi_strip(conditionMessage(e))
  )
  expect_match(msg, "DSL model preparation failed")
  expect_match(msg, "expected `\\(` after `if`")
  expect_match(msg, "From your model, if ke > 0.5")

  # (b) a canonical route without a kind accepts both bolus and infusion doses
  canonical <- "model c {
 kind ode
 parameters { ke, v }
 states { central }
 routes { oral -> central }
 dynamics { ddt(central) = -ke * central }
 outputs { cp = central / v }
}"
  m <- PM_model$from_dsl(canonical,
    pri = list(ke = ab(0, 1), v = ab(1, 10)),
    err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
  )
  expect_equal(m$model_list$route_inputs, list(bolus = "oral", infusion = "oral"))
  d <- data.frame(
    id = 1, time = c(0, 1), evid = c(1, 0), dose = c(100, NA), dur = c(0, NA),
    input = c("oral", NA), out = c(NA, -1), outeq = c(NA, "cp")
  )
  sim <- m$sim(data = PM_data$new(d, quiet = TRUE), theta = matrix(c(0.2, 5), 1), quiet = TRUE)
  expect_equal(sim$out[sim$time == 1], 100 / 5 * exp(-0.2), tolerance = 1e-4)

  # (c) more than one model in the text
  two <- paste(canonical, sub("model c", "model d", canonical), sep = "\n")
  expect_error(
    suppressMessages(PM_model$from_dsl(two,
      pri = list(ke = ab(0, 1), v = ab(1, 10)),
      err = list(cp = additive(0, c(1, 0, 0, 0))), quiet = TRUE
    )),
    "only one model per DSL string"
  )
})
