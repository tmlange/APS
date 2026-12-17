metric_matrix <- matrix(c(1, 3, 2, 5, 4, 6, 7, 8, 9, 10), nrow = 2)

test_that("training_observations rejects matrices and data frames", {
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, matrix(1:10, ncol = 1), "metric")),
    "must be a vector"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, data.frame(y = 1:10), "metric")),
    "must be a vector"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, matrix(1:10, nrow = 1), "metric")),
    "must be a vector"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, data.frame(y = 1:5, z = 6:10), "metric")),
    "must be a vector"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, list(1:10), "metric")),
    "must be a vector"
  )
})

test_that("training_observations accepts numeric, factor and ordered vectors", {
  expect_s3_class(
    suppressWarnings(calculate_phi(metric_matrix, 1:10, "metric")),
    "prediction_stability"
  )

  categorical_matrix <- rbind(
    c("A", "A", "B", "A", "B"),
    c("B", "A", "B", "A", "B")
  )
  expect_s3_class(
    suppressWarnings(
      calculate_phi(categorical_matrix, factor(c("A", "B", "A", "B")), "categorical")
    ),
    "prediction_stability"
  )

  ordinal_matrix <- rbind(
    c("low", "mid", "high", "low", "mid"),
    c("mid", "high", "low", "mid", "high")
  )
  expect_s3_class(
    suppressWarnings(
      calculate_phi(
        ordinal_matrix,
        ordered(c("low", "mid", "high", "mid"), levels = c("low", "mid", "high")),
        "ordinal",
        c("low", "mid", "high")
      )
    ),
    "prediction_stability"
  )
})

test_that("prediction_space still accepts matrices and data frames", {
  prediction_space <- matrix(1:20, nrow = 5)

  expect_s3_class(
    suppressWarnings(calculate_psi(metric_matrix, prediction_space, "metric")),
    "prediction_stability"
  )
  expect_s3_class(
    suppressWarnings(
      calculate_psi(metric_matrix, as.data.frame(prediction_space), "metric")
    ),
    "prediction_stability"
  )
})
