test_that("non-finite expected instability raises an APS error", {
  expect_error(
    suppressWarnings(
      calculate_phi(matrix(c(1, 1, 2, 3), nrow = 2), c(Inf, Inf, Inf), "metric")
    ),
    "Expected instability is not finite"
  )
})

test_that("a missing observed instability yields a documented NA", {
  result <- capture_warnings(
    APS:::calculate_stability(
      matrix(c(Inf, 1), nrow = 1),
      c(1, 2),
      "metric",
      NULL,
      "description",
      "prediction_stability"
    )
  )

  expect_true(is.na(result$value$prediction_stability))
  expect_match(result$warnings, "Observed instability could not be computed")
})

test_that("the numerical-zero threshold is scale based", {
  k <- 3
  threshold <- k * .Machine$double.eps * 3

  info <- APS:::numerical_zero_threshold(
    c(threshold^2 * 0.99, threshold^2 * 1.01),
    c(1, 2, 3),
    "metric"
  )
  expect_equal(info$zero, c(TRUE, FALSE))
  expect_equal(info$k, 3)

  expect_true(APS:::numerical_zero_threshold(
    1e-20, c(1e6, 1e6 + 1, 1e6 + 2), "metric"
  )$zero)
  expect_false(APS:::numerical_zero_threshold(
    1e-10, c(1e6, 1e6 + 1, 1e6 + 2), "metric"
  )$zero)
})

test_that("near-zero expected instability does not produce astronomical stability", {
  near_constant <- c(1, 1 + 1e-16, 1 + 2e-16)
  result <- capture_warnings(
    calculate_phi(matrix(c(1, 100, 2, 99), nrow = 2), near_constant, "metric")
  )

  expect_lt(result$value$expected_instability, 1e-30)
  expect_true(is.na(result$value$prediction_stability))
  expect_equal(
    result$value$object_stability,
    c(object_1 = NA_real_, object_2 = NA_real_)
  )
  expect_true(any(grepl("numerically zero", result$warnings)))
})

test_that("meaningful small variation is not classified as zero", {
  small_variation <- c(1, 1 + 1e-10, 1 - 1e-10)
  result <- suppressWarnings(
    calculate_phi(matrix(c(1, 100, 2, 99), nrow = 2), small_variation, "metric")
  )

  expect_equal(result$expected_instability, var(small_variation))
  expect_false(is.na(result$prediction_stability))
  expect_equal(
    result$prediction_stability,
    1 - result$observed_instability / result$expected_instability
  )
})

test_that("exact zero expected instability keeps the documented conventions", {
  both_zero <- capture_warnings(
    calculate_phi(matrix(1, nrow = 2, ncol = 5), rep(1, 5), "metric")
  )
  expect_equal(both_zero$value$prediction_stability, 1)
  expect_true(any(grepl("numerically zero", both_zero$warnings)))

  zero_expected <- capture_warnings(
    calculate_phi(matrix(c(1, 2, 1, 2, 1), nrow = 1), rep(1, 5), "metric")
  )
  expect_true(is.na(zero_expected$value$prediction_stability))
  expect_true(any(grepl("undefined", zero_expected$warnings)))
})
