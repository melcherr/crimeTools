library(dplyr)
library(testthat)
library(tibble)

data(HolzingerSwineford1939, package = "lavaan")

test_that("plot_scree returns a ggplot object", {
  # Create sample data for psych::fa.parallel()
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree works and returns a ggplot object
  p <- plot_scree(data = results, type = "both")
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles type = 'fa' correctly", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree works for FA only
  p <- plot_scree(data = results, type = "fa", fa_label = "FA Eigenvalues")
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles type = 'pc' correctly", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree works for PC only
  p <- plot_scree(data = results, type = "pc", pc_label = "PCA Eigenvalues")
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles invalid type parameter", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree throws error for invalid type
  expect_error(plot_scree(data = results, type = "invalid"), "type must be")
})


test_that("plot_scree handles invalid data class", {
  # Test that plot_scree throws error for non-parallel object
  invalid_data <- data.frame(x = 1:10)

  expect_error(plot_scree(data = invalid_data), "'data' must be an object of class 'psych' and 'parallel'")
})


test_that("plot_scree handles custom fa_label and pc_label", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree works with custom labels
  p <- plot_scree(
    data = results,
    type = "both",
    fa_label = "FA Analysis",
    pc_label = "PC Analysis"
  )
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles color parameter correctly", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree accepts color parameter
  p <- plot_scree(
    data = results,
    type = "both",
    color = c(fa_label = "green", pc_label = "blue")
  )
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles custom category_labels", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree accepts custom category labels
  p <- plot_scree(
    data = results,
    type = "both",
    category_labels = c("Observed values", "Simulated data", "Resampled data")
  )
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles custom eigen_label and factor_label", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree accepts custom labels for axes
  p <- plot_scree(
    data = results,
    type = "both",
    ylab = "EigVal",
    xlab = "PC/Factor"
  )
  expect_s3_class(p, "ggplot")
})


test_that("plot_scree handles optnumfac_label and optnumcomp_label", {
  set.seed(123)
  results <- psych::fa.parallel(HolzingerSwineford1939[,7:15], nfactors = 2) |>
    suppressWarnings()

  # Test that plot_scree accepts custom optimal number labels
  p <- plot_scree(
    data = results,
    type = "both",
    optnumfac_label = "Optimal Factors",
    optnumcomp_label = "Optimal Components"
  )
  expect_s3_class(p, "ggplot")
})
