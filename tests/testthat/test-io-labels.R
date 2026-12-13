testthat::skip_on_cran()

pm_index_label <- getFromNamespace("pm_index_label", "Pmetrics")
model_to_dsl <- getFromNamespace("model_to_dsl", "Pmetrics")

testthat::test_that("Indices are labels: numbers, bare names and strings", {
    # Labels are plain names matched exactly; numbers are never prefixed.
    testthat::expect_identical(pm_index_label(1), "1")
    testthat::expect_identical(pm_index_label(10), "10")
    testthat::expect_identical(pm_index_label(quote(cp)), "cp")
    testthat::expect_identical(pm_index_label("Oral_1"), "Oral_1")
    # A non-literal index is not a label.
    testthat::expect_null(pm_index_label(quote(i + 1)))
    # A label the DSL cannot declare is rejected.
    testthat::expect_error(pm_index_label("my label"), "cannot be used")
    # 1.5 is kept as "1.5" and rejected, never dropped or rounded.
    testthat::expect_error(pm_index_label(1.5), "cannot be used")
})

testthat::test_that("Character labels in R models reach the DSL unchanged", {
    mod <- PM_model$new(
        list(
            pri = list(ke = ab(0.01, 5), V = ab(1, 100), ka = ab(0.1, 5)),
            eqn = function() {
                dx[1] <- -ka * x[1] + b[oral]
                dx[2] <- ka * x[1] + rateiv["iv"] - ke * x[2]
            },
            lag = function() {
                lag[oral] <- 0.5
            },
            out = function() {
                y[cp] <- x[2] / V
                y[2] <- x[1]
            },
            err = list(
                additive(1, c(0.1, 0, 0, 0), outeq = "cp"),
                proportional(1, c(0.1, 0, 0, 0), outeq = 2)
            )
        ),
        compile = FALSE
    )
    dsl <- model_to_dsl(mod)
    testthat::expect_match(dsl, "outputs = cp, 2", fixed = TRUE)
    testthat::expect_match(dsl, "bolus(oral)", fixed = TRUE)
    testthat::expect_match(dsl, "infusion(iv)", fixed = TRUE)
    testthat::expect_match(dsl, "lag(oral) = 0.5", fixed = TRUE)
    testthat::expect_match(dsl, "out(cp) =", fixed = TRUE)
    testthat::expect_match(dsl, "out(2) =", fixed = TRUE)
    testthat::expect_identical(mod$model_list$outputs, c("cp", "2"))
    testthat::expect_no_error(model_parameters(dsl))
})

testthat::test_that("A label that reuses a variable name is an error", {
    build <- function() {
        PM_model$new(
            list(
                pri = list(ke = ab(0.01, 5), V = ab(1, 100)),
                eqn = function() {
                    dx[1] <- rateiv[1] - ke * x[1]
                },
                out = function() {
                    y[ke] <- x[1] / V
                },
                err = list(additive(1, c(0.1, 0, 0, 0), outeq = "ke"))
            ),
            compile = FALSE
        )
    }
    testthat::expect_message(build(), "Output label \"ke\" is also a parameter")
})

testthat::test_that("An input driving both a bolus and an infusion keeps one label", {
    # pharmsol route labels are unique per kind, so input `1` may declare both a
    # bolus and an infusion. Nothing is renumbered and the data needs no remapping.
    mod <- PM_model$new(
        list(
            pri = list(ke = ab(0.01, 5), V = ab(1, 100)),
            eqn = function() {
                dx[1] <- b[1] + rateiv[1] - ke * x[1]
            },
            out = function() {
                y[1] <- x[1] / V
            },
            err = list(additive(1, c(0.1, 0, 0, 0)))
        ),
        compile = FALSE
    )
    mod$compile(quiet = TRUE)

    testthat::expect_match(mod$dsl, "bolus(1)", fixed = TRUE)
    testthat::expect_match(mod$dsl, "infusion(1)", fixed = TRUE)
    testthat::expect_false(grepl("->", mod$dsl, fixed = TRUE))
    testthat::expect_false(grepl("input_", mod$dsl, fixed = TRUE))
    # The shared label must be accepted by the pharmsol backend.
    testthat::expect_no_error(model_parameters(mod$dsl))
})

testthat::test_that("Error models carry the output label to the backend", {
    err <- proportional(2, c(0.1, 0.15, 0, 0), outeq = 2)
    testthat::expect_identical(err$flatten()$outeq, "2")

    named <- additive(1, c(0.2, 0, 0, 0), outeq = "cp")
    testthat::expect_identical(named$flatten()$outeq, "cp")
})

testthat::test_that("An error model for an unknown output is rejected", {
    build <- function() {
        PM_model$new(
            list(
                pri = list(ke = ab(0.01, 5), V = ab(1, 100)),
                eqn = function() {
                    dx[1] <- rateiv[1] - ke * x[1]
                },
                out = function() {
                    y[1] <- x[1] / V
                },
                err = list(additive(1, c(0.1, 0, 0, 0), outeq = 3))
            ),
            compile = FALSE
        )
    }

    testthat::expect_message(build(), "does not match any model output")
})

testthat::test_that("settings.json keys error models by output label, not by declaration order", {
    write_settings_json <- getFromNamespace("write_settings_json", "Pmetrics")
    path <- withr::local_tempfile(fileext = ".json")

    write_settings_json(
        path = path,
        param_ranges = list(ke = c(0, 5)),
        # Declared out of order to prove the label, not the position, binds the model.
        error_models = list(
            additive(1, c(0.2, 0, 0, 0), outeq = "cp"),
            proportional(2, c(0.1, 0, 0, 0), outeq = 1)
        ),
        outputs = c("1", "cp"),
        algorithm = "NPAG", cycles = 1, idelta = 0.5, tad = 0,
        prior = "sobol", points = 10, seed = 22
    )

    settings <- jsonlite::read_json(path)
    models <- settings$errormodels$models
    testthat::expect_setequal(names(models), c("1", "cp"))
    testthat::expect_true(!is.null(models[["1"]]$Proportional))
    testthat::expect_true(!is.null(models[["cp"]]$Additive))
    testthat::expect_false("None" %in% unlist(models))
})

testthat::test_that("PM_data stores input and outeq as character labels", {
    dat <- PM_data$new(
        data.frame(
            id = 1, time = c(0, 1, 2), dose = c(100, NA, NA), out = c(NA, 5, 3),
            input = c(1, NA, NA), outeq = c(NA, "1", "cp")
        ),
        quiet = TRUE
    )
    testthat::expect_type(dat$standard_data$input, "character")
    testthat::expect_type(dat$standard_data$outeq, "character")
    testthat::expect_identical(dat$standard_data$outeq[dat$standard_data$evid == 0], c("1", "cp"))
})

testthat::test_that("Output labels keep their case and survive copy()", {
    mod <- PM_model$new(
        list(
            pri = list(ke = ab(0.01, 5), V = ab(1, 100)),
            eqn = function() {
                dx[1] <- rateiv[1] - ke * x[1]
            },
            out = function() {
                y[CP] <- x[1] / V
            },
            err = list(additive(1, c(0.1, 0, 0, 0), outeq = "CP"))
        ),
        compile = FALSE
    )
    testthat::expect_identical(mod$model_list$outputs, "CP")
    testthat::expect_identical(getFromNamespace("model_output_labels", "Pmetrics")(mod), "CP")

    code <- getFromNamespace("pm_err_label_code", "Pmetrics")
    testthat::expect_identical(code(additive(1, c(0.1, 0, 0, 0), outeq = "CP")), '"CP"')
    testthat::expect_identical(code(additive(1, c(0.1, 0, 0, 0), outeq = 2)), "2")
})

testthat::test_that("Analytical models reject route properties for other inputs", {
    mod <- PM_model$new(
        list(
            pri = list(ka = ab(0.1, 5), ke = ab(0.01, 5), V = ab(1, 100), tlag = ab(0, 2)),
            eqn = function() {
                one_comp_bolus
            },
            lag = function() {
                lag[oral] <- tlag
            },
            out = function() {
                y[1] <- x[2] / V
            },
            err = list(additive(1, c(0.1, 0, 0, 0)))
        ),
        compile = FALSE
    )
    testthat::expect_error(model_to_dsl(mod), "single dose input")
})

testthat::test_that("A named input can drive both a bolus and an infusion", {
    # `b[tacrolimus]` and `rateiv[tacrolimus]` share one label, matched exactly
    # against INPUT = "tacrolimus" in the data, and lag/fa apply to its bolus.
    mod <- PM_model$new(
        pri = list(ka = ab(0.1, 2), ke = ab(0.01, 1), v = ab(1, 100), tlag = ab(0, 1), f = ab(0.1, 1)),
        eqn = function() {
            dx[gut] <- -ka * x[gut] + b[tacrolimus]
            dx[central] <- ka * x[gut] + rateiv[tacrolimus] - ke * x[central]
        },
        lag = function() lag[tacrolimus] <- tlag,
        fa = function() fa[tacrolimus] <- f,
        out = function() y[cp] <- x[central] / v,
        err = list(proportional(2, c(0.1, 0.1, 0, 0), outeq = "cp")),
        quiet = TRUE
    )
    testthat::expect_match(mod$dsl, "bolus(tacrolimus) * (f)", fixed = TRUE)
    testthat::expect_match(mod$dsl, "infusion(tacrolimus)", fixed = TRUE)
    testthat::expect_match(mod$dsl, "lag(tacrolimus) = tlag", fixed = TRUE)
    route_inputs <- getFromNamespace("eqn_route_inputs", "Pmetrics")
    testthat::expect_identical(route_inputs(mod$arg_list$eqn, "bolus"), "tacrolimus")
    testthat::expect_identical(route_inputs(mod$arg_list$eqn, "infusion"), "tacrolimus")

    data <- PM_data$new(data.frame(
        id = "1", time = c(0, 12, 13, 24), evid = c(1L, 1L, 0L, 0L),
        dose = c(5, 2, NA, NA), dur = c(0, 1, NA, NA),
        input = c("tacrolimus", "tacrolimus", NA, NA), out = c(NA, NA, -1, -1),
        outeq = c(NA, NA, "cp", "cp")
    ), quiet = TRUE)
    theta <- matrix(c(1, 0.2, 10, 0.5, 0.6), nrow = 1, dimnames = list(NULL, c("ka", "ke", "v", "tlag", "f")))
    sim <- mod$sim(data, theta)
    testthat::expect_identical(unique(sim$outeq), "cp")
    testthat::expect_true(all(is.finite(sim$out) & sim$out > 0))
})
