test_that("check_weights() does not throw an error", {
  dep_var <- c(1, 3, 9, 16, 3, 7, 4, 9)
  weights <- c(2, 1, 3, 4, 4, 1, 6, 3)

  testthat::expect_error(check_weights(dep_var, weights), NA)
  testthat::expect_equal(check_weights(dep_var, weights), weights)
})


test_that("check_weights() works with weights = NULL", {
  dep_var <- c(1, 3, 9, 16, 3, 7, 4, 9)

  testthat::expect_error(check_weights(dep_var, weights = NULL), NA)
  testthat::expect_equal(check_weights(dep_var, weights = NULL), rep(1, length(dep_var)))
})


test_that("check_weights() rescales weights that sum to less than the number of observations", {
  dep_var <- c(1, 3, 9, 16, 3, 7, 4, 9)
  weights <- c(2, 1, 3, 4, 4, 1, 6, 3)

  testthat::expect_warning(rescaled <- check_weights(dep_var, weights / sum(weights)), "refactored")
  testthat::expect_equal(rescaled, weights / mean(weights))
})


test_that("Equal weights that sum to one give the same quantile RIF as no weights", {
  set.seed(1)
  for (n in c(30, 200, 333)) {
    dep_var <- rnorm(n)
    weights <- rep(1 / (2 * n), n)

    rif <- get_rif(dep_var, statistic = "quantiles", probs = c(0.1, 0.5, 0.9))
    rif_weights <- suppressWarnings(get_rif(dep_var, weights, statistic = "quantiles", probs = c(0.1, 0.5, 0.9)))
    testthat::expect_equal(rif_weights, rif)
  }
})
