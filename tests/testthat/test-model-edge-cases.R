# Edge cases found by fuzzing the R model translator, label checks and
# simulation/fit preflight. Each test names the behaviour it protects.

edge_pri <- function() list(ke = ab(0.1, 1), v = ab(1, 100))
edge_err <- function() list(additive(1, c(0, 0.1, 0, 0)))
edge_data <- function() {
  PM_data$new(data.frame(
    id = 1, evid = c(1, 0), time = c(0, 1), dur = c(0, NA), dose = c(100, NA),
    addl = NA, ii = NA, input = c(1, NA), out = c(NA, -1), outeq = c(NA, 1)
  ), quiet = TRUE)
}
edge_model <- function(..., pri = edge_pri(), err = edge_err()) {
  args <- list(...)
  if (is.null(args$eqn)) args$eqn <- function() dx[1] <- -ke * x[1] + b[1]
  if (is.null(args$out)) args$out <- function() y[1] <- x[1] / v
  do.call(PM_model$new, c(list(pri = pri, err = err, quiet = TRUE), args))
}
edge_sim <- function(m, theta = c(0.5, 10)) {
  m$sim(data = edge_data(), theta = matrix(theta, 1), quiet = TRUE)$out[1]
}
# x[1] at t = 1 for ke = 0.5, v = 10 after a 100 bolus
edge_conc <- 100 * exp(-0.5) / 10

testthat::test_that("helpers needed by an if-statement condition come before the if", {
  testthat::skip_on_cran()
  m <- edge_model(sec = function() {
    if (round(v) > 5) {
      vv <- v
    } else {
      vv <- 5
    }
  }, out = function() y[1] <- x[1] / vv)
  dsl <- strsplit(m$dsl, "\n")[[1]]
  if_line <- grep("^if \\(", dsl)
  helper_lines <- grep("^_pmt", dsl)
  testthat::expect_true(length(helper_lines) > 0)
  testthat::expect_true(all(helper_lines < if_line[1]))
  testthat::expect_equal(edge_sim(m), edge_conc, tolerance = 1e-6)

  m <- edge_model(sec = function() if (trunc(v) == 10) a <- 1 else a <- 2, out = function() y[1] <- a)
  testthat::expect_equal(edge_sim(m), 1)
})

testthat::test_that("named arguments are matched by name, not position", {
  testthat::skip_on_cran()
  m <- edge_model(out = function() y[1] <- ifelse(v > 5, no = 1, yes = 2))
  testthat::expect_equal(edge_sim(m), 2)
  m <- edge_model(out = function() y[1] <- log(base = 2, x = 8))
  testthat::expect_equal(edge_sim(m), 3)
  m <- edge_model(out = function() y[1] <- round(digits = 1, x = v / 3))
  testthat::expect_equal(edge_sim(m), 3.3)
  m <- edge_model(out = function() y[1] <- max(v, ke, na.rm = TRUE))
  testthat::expect_equal(edge_sim(m), 10)
  testthat::expect_error(
    edge_model(out = function() y[1] <- exp(y = v)),
    "do not match exp"
  )
  testthat::expect_error(
    edge_model(out = function() y[1] <- log(v, foo = 2)),
    "do not match log"
  )
})

testthat::test_that("else-if chains and nested ifs are translated", {
  testthat::skip_on_cran()
  m <- edge_model(sec = function() {
    if (v < 5) {
      a <- 1
    } else if (v < 90) {
      a <- 2
    } else {
      a <- 3
    }
  }, out = function() y[1] <- a)
  testthat::expect_equal(edge_sim(m), 2)

  m <- edge_model(sec = function() {
    if (v > 1) {
      if (ke > 0.2) {
        a <- 1
      } else {
        a <- 2
      }
    } else {
      a <- 3
    }
  }, out = function() y[1] <- a)
  testthat::expect_equal(edge_sim(m), 1)
})

testthat::test_that("extra braces and parenthesised or divided doses are accepted", {
  testthat::skip_on_cran()
  m <- edge_model(eqn = function() {
    {
      dx[1] <- -ke * x[1] + b[1]
    }
  })
  testthat::expect_equal(edge_sim(m), edge_conc, tolerance = 1e-6)
  m <- edge_model(eqn = function() dx[1] <- -ke * x[1] + (b[1]))
  testthat::expect_equal(edge_sim(m), edge_conc, tolerance = 1e-6)
  m <- edge_model(eqn = function() dx[1] <- -ke * x[1] + b[1] / 2)
  testthat::expect_equal(edge_sim(m), edge_conc / 2, tolerance = 1e-6)
})

testthat::test_that("dose-term and conditional messages describe the actual problem", {
  testthat::expect_error(
    edge_model(sec = function() d <- r[1]),
    "can only appear in a `dx\\[...\\]` equation"
  )
  testthat::expect_error(
    edge_model(eqn = function() dx[1] <- -b[1] - ke * x[1]),
    "dx[1] <- ... + b[1]", fixed = TRUE
  )
  testthat::expect_error(
    edge_model(out = function() if (v > 5) y[1] <- x[1] / v else y[1] <- 0),
    "y[1] <- if (cond) a else b", fixed = TRUE
  )
  testthat::expect_error(
    edge_model(out = function() {
      y[cp] <- x[1] / v
      y[cp] <- y[cp] * 2
    }, err = list(additive(1, c(0.1, 0, 0, 0), outeq = "cp"))),
    "cannot be used as a value"
  )
})

testthat::test_that("x[] and y[1, 2] are rejected with a clear message", {
  testthat::expect_error(
    edge_model(eqn = function() dx[1] <- -ke * x[] + b[1]),
    "must have exactly one index"
  )
  testthat::expect_error(
    edge_model(out = function() y[1, 2] <- x[1] / v),
    "must have exactly one index"
  )
})

testthat::test_that("labels that are words of the model language are rejected in R", {
  for (lab in c("if", "exp", "t", "time", "true", "states")) {
    eqn <- eval(parse(text = sprintf("function() dx[1] <- -ke * x[1] + b[`%s`]", lab)))
    msgs <- testthat::capture_messages(edge_model(eqn = eqn, compile = FALSE))
    testthat::expect_true(
      any(grepl(sprintf("Input label \"%s\" is a reserved word", lab), msgs, fixed = TRUE)),
      info = lab
    )
  }
  # Compartment names are compared exactly: `T` is not the reserved `t`.
  testthat::skip_on_cran()
  m <- edge_model(
    eqn = function() dx[T] <- b[1] - ke * x[T],
    out = function() y[1] <- x[T] / v
  )
  testthat::expect_equal(edge_sim(m), edge_conc, tolerance = 1e-6)
})

testthat::test_that("label collisions name what the label collides with", {
  msgs <- testthat::capture_messages(edge_model(
    eqn = function() dx[cp] <- b[1] - ke * x[cp],
    out = function() y[cp] <- x[cp] / v,
    err = list(additive(1, c(0.1, 0, 0, 0), outeq = "cp")),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("Output label \"cp\" is also the name of compartment x[cp]", msgs, fixed = TRUE)))

  msgs <- testthat::capture_messages(edge_model(
    eqn = function() {
      dx[x2] <- b[1] - ke * x[x2]
      dx[2] <- -x[2]
    },
    out = function() y[1] <- x[x2] / v,
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("Compartment x[x2] has the name compartment x[2] gets", msgs, fixed = TRUE)))
})

testthat::test_that("names an analytical template defines cannot be reused", {
  msgs <- testthat::capture_messages(PM_model$new(
    pri = list(ke = ab(0, 1), k12 = ab(0, 1), k21 = ab(0, 1), v = ab(1, 10)),
    eqn = function() {
      two_comp_iv
    },
    out = function() y[kcp] <- x[1] / v,
    err = list(additive(0, c(1, 0, 0, 0), outeq = "kcp")),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("Output label \"kcp\" is also a name the two_comp_iv template defines", msgs, fixed = TRUE)))

  msgs <- testthat::capture_messages(PM_model$new(
    pri = list(ke = ab(0, 5), k12 = ab(0, 5), k21 = ab(0, 5), v = ab(1, 100), kcp = ab(0, 1)),
    eqn = function() {
      two_comp_iv
    },
    out = function() y[1] <- x[1] / v * kcp,
    err = list(additive(0, c(1, 0, 0, 0))),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("\"kcp\" is a name the two_comp_iv template defines", msgs, fixed = TRUE)))
})

testthat::test_that("lag must name a bolus input", {
  pri <- list(ke = ab(0.01, 1), v = ab(1, 100), tl = ab(0, 1))
  testthat::expect_error(
    edge_model(
      pri = pri, eqn = function() dx[1] <- rateiv[iv] - ke * x[1],
      lag = function() lag[iv] <- tl
    ),
    "is an infusion input; lag only applies to bolus doses"
  )
  testthat::expect_error(
    edge_model(pri = pri, lag = function() lag[nope] <- tl),
    "has no bolus term"
  )
})

testthat::test_that("an err name and an explicit outeq must agree", {
  out <- function() {
    y[cp] <- x[1] / v
    y[amt] <- x[1]
  }
  testthat::expect_error(
    edge_model(out = out, err = list(
      cp = additive(0, c(1, 0, 0, 0), outeq = "amt"),
      amt = proportional(1, c(0.1, 0, 0, 0), outeq = "cp")
    ), compile = FALSE),
    "name different"
  )
  # A name alone sets the output.
  m <- edge_model(out = out, err = list(
    amt = proportional(1, c(0.1, 0, 0, 0)),
    cp = additive(0, c(1, 0, 0, 0))
  ), compile = FALSE)
  testthat::expect_identical(Pmetrics:::pm_err_labels(m$model_list$err), c("amt", "cp"))

  dsl <- "name = a\nkind = ode\nparams = ke, v\nstates = central\noutputs = cp, 2\ndx(central) = bolus(1) - ke * central\nout(cp) = central / v\nout(2) = central\n"
  testthat::expect_error(
    PM_model$from_dsl(dsl,
      pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
      err = list(cp = additive(1, c(0.1, 0, 0, 0), outeq = 2), `2` = proportional(1, c(0.1, 0, 0, 0), outeq = "cp")),
      quiet = TRUE
    ),
    "name different"
  )
  m <- PM_model$from_dsl(dsl,
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    err = list(`2` = additive(1, c(0.1, 0, 0, 0)), cp = proportional(1, c(0.1, 0, 0, 0))),
    quiet = TRUE
  )
  types <- vapply(m$model_list$err, function(e) paste(e$type, e$outeq), character(1))
  testthat::expect_identical(unname(types), c("proportional cp", "additive 2"))
})

testthat::test_that("sim checks data INPUT and OUTEQ labels and route kinds", {
  testthat::skip_on_cran()
  mod <- PM_model$new(
    pri = list(ka = ab(0.1, 2), ke = ab(0.05, 0.5), v = ab(5, 50)),
    eqn = function() {
      dx[gut] <- -ka * x[gut] + b[oral]
      dx[central] <- ka * x[gut] + rateiv[iv] - ke * x[central]
    },
    out = function() y[cp] <- x[central] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = "cp")),
    quiet = TRUE
  )
  th <- data.frame(ka = 1, ke = 0.2, v = 10)
  mk <- function(input, dur, outeq = "cp") {
    PM_data$new(data.frame(
      id = 1, time = c(0, 1), dur = c(dur, NA), dose = c(100, NA),
      input = c(input, NA), out = c(NA, -1), outeq = c(NA, outeq)
    ), quiet = TRUE)
  }
  testthat::expect_error(PM_sim$new(poppar = th, model = mod, data = mk("ORAL", 0), quiet = TRUE), "INPUT \"ORAL\" in the data is not an input")
  testthat::expect_error(PM_sim$new(poppar = th, model = mod, data = mk("oral", 2), quiet = TRUE), "given as an infusion")
  testthat::expect_error(PM_sim$new(poppar = th, model = mod, data = mk("iv", 0), quiet = TRUE), "given as a bolus")
  testthat::expect_error(PM_sim$new(poppar = th, model = mod, data = mk("oral", 0, "CP"), quiet = TRUE), "OUTEQ \"CP\" in the data is not an output")
  testthat::expect_error(
    mod$sim(data = mk("iv", 0), theta = matrix(c(1, 0.2, 10), 1), quiet = TRUE),
    "given as a bolus"
  )

  iv <- PM_model$new(
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    eqn = function() {
      one_comp_iv
    },
    out = function() y[1] <- x[1] / v,
    err = edge_err(), quiet = TRUE
  )
  testthat::expect_error(edge_sim(iv, c(0.1, 10)), "one_comp_iv template takes infusions only")
})

testthat::test_that("fit checks data OUTEQ labels before running", {
  testthat::skip_on_cran()
  m <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() dx[1] <- -ke * x[1] + b[1],
    out = function() y[cp] <- x[1] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = "cp")),
    quiet = TRUE
  )
  df <- data.frame(
    id = rep(1:2, each = 2), time = rep(c(0, 1), 2), evid = rep(c(1, 0), 2),
    dose = rep(c(100, NA), 2), dur = rep(c(0, NA), 2), input = rep(c("1", NA), 2),
    out = c(NA, 8, NA, 7), outeq = rep(c(NA, "CP"), 2)
  )
  testthat::expect_error(
    m$fit(data = PM_data$new(df, quiet = TRUE), path = withr::local_tempdir(), cycles = 1, points = 10, report = "none", quiet = TRUE),
    "OUTEQ \"CP\" in the data is not an output"
  )
})

testthat::test_that("the default output is the model's first declared output", {
  testthat::skip_on_cran()
  dsl <- "name = pm\nkind = ode\nparams = ke, v, km\nstates = central, met\noutputs = parent, metabolite\ndx(central) = infusion(iv) - ke * central - km * central\ndx(met) = km * central - ke * met\nout(parent) = central / v ~ continuous()\nout(metabolite) = met / v ~ continuous()\n"
  mod <- PM_model$from_dsl(dsl,
    pri = list(ke = ab(0.05, 0.5), v = ab(5, 50), km = ab(0.01, 0.5)),
    err = list(parent = proportional(1, c(0.1, 0.1, 0, 0)), metabolite = proportional(1, c(0.1, 0.1, 0, 0))),
    quiet = TRUE
  )
  df <- data.frame(
    id = 1, time = c(0, 1, 1, 4, 4), dur = c(1, NA, NA, NA, NA), dose = c(100, NA, NA, NA, NA),
    input = c("iv", NA, NA, NA, NA), out = c(NA, -1, -1, -1, -1),
    outeq = c(NA, "parent", "metabolite", "parent", "metabolite")
  )
  s <- PM_sim$new(poppar = data.frame(ke = 0.2, v = 10, km = 0.1), model = mod, data = PM_data$new(df, quiet = TRUE), quiet = TRUE)
  testthat::expect_identical(s$data$obs$outeq[1:2], c("parent", "metabolite"))
  testthat::expect_identical(unique(s$auc()$outeq), "parent")
  parent_max <- max(s$data$obs$out[s$data$obs$outeq == "parent"])
  pta <- PM_pta$new(s, target = 1, target_type = "max", success = 1)
  testthat::expect_equal(unlist(pta$data[[1]]$pdi), parent_max)
})

testthat::test_that("a POSTPROB run is a posterior with a likelihood, and summaries work", {
  testthat::skip_on_cran()
  m <- PM_model$new(
    pri = list(ke = ab(0.05, 1), v = ab(5, 50)),
    eqn = function() dx[1] <- -ke * x[1] + b[1],
    out = function() y[cp] <- x[1] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = "cp")),
    quiet = TRUE
  )
  df <- data.frame(
    id = rep(1:3, each = 3), time = rep(c(0, 1, 4), 3), evid = rep(c(1, 0, 0), 3),
    dose = rep(c(100, NA, NA), 3), dur = rep(c(0, NA, NA), 3), input = rep(c("1", NA, NA), 3),
    out = c(NA, 8, 4, NA, 7, 3, NA, 9, 5), outeq = rep(c(NA, "cp", "cp"), 3)
  )
  dat <- PM_data$new(df, quiet = TRUE)
  p <- withr::local_tempdir()
  r1 <- suppressMessages(m$fit(data = dat, path = p, run = 1, cycles = 2, points = 20, report = "none", quiet = TRUE))
  r2 <- suppressMessages(m$fit(data = dat, path = p, run = 2, cycles = 0, prior = 1, report = "none", quiet = TRUE))
  testthat::expect_identical(r2$cycle$data$status, "Posterior")
  s2 <- summary(r2$cycle)
  testthat::expect_true(is.finite(s2$ll))
  testthat::expect_no_error(utils::capture.output(suppressMessages(print(s2))))
  testthat::expect_no_error(utils::capture.output(suppressMessages(print(s1 <- summary(r1$cycle)))))

  s1 <- summary(r1$cycle)
  testthat::expect_equal(s1$cycle, 2)
  testthat::expect_equal(nrow(s1$mean), 1)
  out <- testthat::capture_messages(utils::capture.output(print(s1)))
  testthat::expect_false(any(grepl("AIC::", out, fixed = TRUE)))
})

testthat::test_that("R's argument names, partial names and effect-function names still translate", {
  testthat::skip_on_cran()
  m <- edge_model(out = function() y[1] <- exp(x = 0) + sqrt(x = 4))
  testthat::expect_equal(edge_sim(m), 3)
  m <- edge_model(out = function() y[1] <- log(8, b = 2) + round(v / 3, dig = 1))
  testthat::expect_equal(edge_sim(m), 6.3)
  testthat::expect_match(
    Pmetrics:::expr_to_dsl(quote(estimate_effect_2(u = p1, v = p2, alpha = p3, h1 = 1, h2 = 1))),
    "estimate_effect_2(p1, p2, p3, 1.0, 1.0)", fixed = TRUE
  )
})

testthat::test_that("a braced value inside a conditional expression is its single value", {
  testthat::skip_on_cran()
  m <- edge_model(out = function() y[1] <- if (v > 5) { 7 } else { 3 })
  testthat::expect_equal(edge_sim(m), 7)
})

testthat::test_that("a dose times and divided by several scales is one scaled dose", {
  testthat::skip_on_cran()
  pri <- list(ke = ab(0.1, 1), v = ab(1, 100))
  m <- edge_model(pri = pri, eqn = function() dx[1] <- -ke * x[1] + 4 * b[1] / v)
  testthat::expect_equal(edge_sim(m), edge_conc * 4 / 10, tolerance = 1e-6)
  m <- edge_model(pri = pri, eqn = function() dx[1] <- -ke * x[1] + (b[1] * 2) / 4)
  testthat::expect_equal(edge_sim(m), edge_conc / 2, tolerance = 1e-6)
})

testthat::test_that("a scalar given a new value after an equation that reads it is rejected", {
  testthat::expect_error(
    edge_model(eqn = function() {
      k <- 1
      dx[1] <- -k * x[1] + b[1]
      if (v > 5) {
        k <- 2
      }
    }, compile = TRUE),
    "gets a new value after the equation"
  )
  testthat::expect_error(
    edge_model(out = function() {
      k <- 1
      y[1] <- x[1] * k
      k <- 2
    }, compile = TRUE),
    "gets a new value after the equation"
  )
})

testthat::test_that("an error model saved before outeq_given existed binds by its list name", {
  Old <- R6::R6Class("PM_err", public = list(
    type = NULL, initial = NULL, coeff = NULL, fixed = NULL, outeq = NULL,
    initialize = function(type, initial, coeff, fixed, outeq = 1) {
      self$type <- type; self$initial <- initial; self$coeff <- coeff
      self$fixed <- fixed; self$outeq <- outeq
    }
  ))
  err <- list(cp = Old$new("proportional", 1, c(0.1, 0, 0, 0), FALSE))
  bound <- Pmetrics:::pm_bind_err_names(err)
  testthat::expect_identical(Pmetrics:::pm_err_labels(bound), "cp")
})

testthat::test_that("from_dsl accepts an err list where only some elements are named", {
  dsl <- "name = a\nkind = ode\nparams = ke, v\nstates = central, auc\noutputs = cp, auc_out\ndx(central) = bolus(1) - ke * central\ndx(auc) = central\nout(cp) = central / v\nout(auc_out) = auc\n"
  m <- PM_model$from_dsl(dsl,
    pri = list(ke = ab(0.01, 1), v = ab(1, 100)),
    err = list(cp = proportional(2, c(0.1, 0.1, 0, 0)), additive(1, c(0, 0, 0, 0), fixed = TRUE, outeq = "auc_out")),
    quiet = TRUE
  )
  testthat::expect_identical(Pmetrics:::pm_err_labels(m$model_list$err), c("cp", "auc_out"))
})

testthat::test_that("an output label equal to an analytical template state is caught in R", {
  msgs <- testthat::capture_messages(PM_model$new(
    pri = list(ke = ab(0, 1), k12 = ab(0, 1), k21 = ab(0, 1), v = ab(1, 10)),
    eqn = function() {
      two_comp_iv
    },
    out = function() y[x2] <- x[1] / v,
    err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = "x2")),
    compile = FALSE
  ))
  testthat::expect_true(any(grepl("Output label \"x2\" is also the name of compartment x[2]", msgs, fixed = TRUE)))
})

testthat::test_that("numbered outputs keep numeric order as the default", {
  testthat::expect_identical(Pmetrics:::pm_order_labels(c("1", "2"), c("2", "1")), c("1", "2"))
  testthat::expect_identical(Pmetrics:::pm_order_labels(c("a", "b", "1"), c("b", "a")), c("1", "b", "a"))
  testthat::expect_identical(
    Pmetrics:::pm_resolve_labels(NULL, c("2", "1"), order = c("2", "1")),
    "1"
  )
})

testthat::test_that("the data label check covers EVID 4 doses and only included subjects", {
  testthat::skip_on_cran()
  m <- edge_model(compile = TRUE)
  std <- data.frame(
    id = c(1, 1, 1), evid = c(1, 4, 0), time = c(0, 5, 6), dur = c(0, 1, NA),
    dose = c(100, 100, NA), input = c("1", "1", NA), out = c(NA, NA, 1), outeq = c(NA, NA, "1")
  )
  probs <- Pmetrics:::pm_data_label_problems(m, std)
  testthat::expect_true(any(grepl("given as an infusion", probs)))

  df <- data.frame(
    id = rep(1:3, each = 2), time = rep(c(0, 1), 3), evid = rep(c(1, 0), 3),
    dose = rep(c(100, NA), 3), dur = rep(c(0, NA), 3), input = rep(c("1", NA), 3),
    out = c(NA, 6, NA, 5, NA, 7), outeq = c(NA, "1", NA, "1", NA, "2")
  )
  res <- suppressMessages(m$fit(
    data = PM_data$new(df, quiet = TRUE), exclude = 3, path = withr::local_tempdir(),
    cycles = 1, points = 10, report = "none", quiet = TRUE
  ))
  testthat::expect_s3_class(res, "PM_result")
})
