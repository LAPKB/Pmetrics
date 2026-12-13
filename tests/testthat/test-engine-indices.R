library(Pmetrics)

decode_error_model_rows <- getFromNamespace("decode_error_model_rows", "Pmetrics")
pm_label_col <- getFromNamespace("pm_label_col", "Pmetrics")
pm_sort_labels <- getFromNamespace("pm_sort_labels", "Pmetrics")
pm_resolve_labels <- getFromNamespace("pm_resolve_labels", "Pmetrics")

test_that("Label-keyed error models bind by label, not by order", {
  # PMcore keys error models by output label; JSON key order carries no meaning.
  models <- list(
    cp = list(Additive = list(poly = list(c0 = 0.5, c1 = 0, c2 = 0, c3 = 0))),
    `10` = list(Proportional = list(poly = list(c0 = 0, c1 = 0.3, c2 = 0, c3 = 0))),
    `2` = list(Proportional = list(poly = list(c0 = 0, c1 = 0.2, c2 = 0, c3 = 0)))
  )

  decoded <- decode_error_model_rows(models)

  expect_identical(decoded$outeq, c("2", "10", "cp"))
  expect_identical(decoded$type, c("Proportional", "Proportional", "Additive"))
  expect_equal(decoded$c1, c(0.2, 0.3, 0))
  expect_equal(decoded$c0[decoded$outeq == "cp"], 0.5)
})

test_that("Legacy slot arrays with a leading placeholder still decode", {
  models <- list(
    "None",
    list(Proportional = list(poly = list(c0 = 0, c1 = 0.1, c2 = 0, c3 = 0)))
  )

  decoded <- decode_error_model_rows(models, observed_outeq = c(0, 0, 0))

  expect_equal(nrow(decoded), 1)
  expect_identical(decoded$outeq, "1")
  expect_identical(decoded$type, "Proportional")
  expect_equal(decoded$c1, 0.1)
})

test_that("Legacy slot arrays without a placeholder still decode", {
  models <- list(
    list(Additive = list(poly = list(c0 = 0.5, c1 = 0, c2 = 0, c3 = 0))),
    list(Proportional = list(poly = list(c0 = 0, c1 = 0.2, c2 = 0, c3 = 0)))
  )

  decoded <- decode_error_model_rows(models, observed_outeq = c(1, 2))

  expect_identical(decoded$outeq, c("1", "2"))
  expect_identical(decoded$type, c("Additive", "Proportional"))
})

test_that("Label helpers keep labels as names", {
  expect_identical(pm_label_col(c(1, 2.0, NA, 10)), c("1", "2", NA, "10"))
  expect_identical(pm_label_col(c(" cp ", "", ".", "01")), c("cp", NA, NA, "01"))
  expect_identical(pm_label_col(factor(c("b", "a"))), c("b", "a"))
  # Like pharmsol, an integer with a zero fraction is the integer label.
  expect_identical(pm_label_col(c("1.0", "2.00", "1.5", "01")), c("1", "2", "1.5", "01"))
  expect_identical(pm_sort_labels(c("cp", "10", "2", "2", NA)), c("2", "10", "cp"))
  expect_identical(pm_resolve_labels(NULL, c("cp", "1")), "1")
  expect_identical(pm_resolve_labels(1, c("1", "cp")), "1")
  expect_error(pm_resolve_labels("01", c("1", "cp")), "not present")
})

testthat::test_that("validation matches predictions by subject, bin and output", {
  obs <- data.frame(id = c(1, 1, 2, 1, 1), timeBinMedian = c(1, 1, 1, median(c(0.1, 0.2)), 1),
                    outeq = c("ce", "cp", "cp", "cp", "cp"))
  sim <- data.frame(id = c("1", "1", "1", "2", "1"), time = c(1, 1, 0.15, 1, 1),
                    outeq = c("cp", "ce", "cp", "cp", "cp"), out = c(8, 16, 5, 7, 8))
  testthat::expect_equal(valid_bin_predictions(obs, sim), c(16, 8, 7, 5, 8))
  testthat::expect_error(valid_bin_predictions(obs, sim[-2, ]), "Missing prediction")
  sim$out[5] <- 9
  testthat::expect_error(valid_bin_predictions(obs, sim))
})
