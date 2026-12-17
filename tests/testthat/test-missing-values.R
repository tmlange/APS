test_that("metric predictions with NAs use all non-missing repetitions per object", {
  prediction_matrix <- rbind(
    c(1, 2, 3, 4, 5),
    c(1, NA, 3, NA, 5),
    c(2, 2, NA, 4, 4),
    c(1, NA, NA, NA, 5),
    c(NA, NA, NA, NA, 7)
  )
  training <- 1:10

  result <- suppressWarnings(calculate_phi(prediction_matrix, training, "metric"))

  observed <- mean(c(
    var(c(1, 2, 3, 4, 5)),
    var(c(1, 3, 5)),
    var(c(2, 2, 4, 4)),
    var(c(1, 5))
  ))
  expected <- var(training)

  expect_equal(result$observed_instability, observed)
  expect_equal(result$expected_instability, expected)
  expect_equal(result$prediction_stability, 1 - observed / expected)
})

test_that("categorical and ordinal predictions with NAs are accepted", {
  categorical_matrix <- rbind(
    c("A", "A", "B", "A", "B"),
    c("A", NA, "A", NA, "A"),
    c("B", "B", NA, "B", "A")
  )
  categorical_training <- c("A", "B", "A", "B")
  categorical_space <- rbind(
    c("A", "B", "A", "B", "A"),
    c("B", "B", "B", "A", "B")
  )

  expect_s3_class(
    suppressWarnings(
      calculate_phi(categorical_matrix, categorical_training, "categorical")
    ),
    "prediction_stability"
  )
  expect_s3_class(
    suppressWarnings(
      calculate_psi(categorical_matrix, categorical_space, "categorical")
    ),
    "prediction_stability"
  )

  ordinal_matrix <- rbind(
    c("A", "B", "C", "A", "B"),
    c("A", NA, "B", NA, "C"),
    c("C", "C", NA, "B", "A")
  )
  ordinal_training <- c("A", "B", "C", "B")
  ordinal_space <- rbind(
    c("A", "B", "C", "A", "B"),
    c("C", "B", "B", "A", "C")
  )
  ordinal_levels <- c("A", "B", "C")

  expect_s3_class(
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", ordinal_levels)
    ),
    "prediction_stability"
  )
  expect_s3_class(
    suppressWarnings(
      calculate_psi(ordinal_matrix, ordinal_space, "ordinal", ordinal_levels)
    ),
    "prediction_stability"
  )
})

test_that("unusable objects produce exactly one aggregated warning", {
  prediction_matrix <- rbind(
    c(1, 2, 3, 4, 5),
    c(1, NA, NA, NA, NA),
    c(NA, NA, NA, NA, 7),
    c(2, 3, 4, 5, 6)
  )

  result <- capture_warnings(calculate_phi(prediction_matrix, 1:10, "metric"))
  exclusion_warnings <- grep("objects were excluded", result$warnings, value = TRUE)

  expect_length(exclusion_warnings, 1)
  expect_match(exclusion_warnings, "2 of 4 objects")
  expect_equal(
    result$value$observed_instability,
    mean(c(var(c(1, 2, 3, 4, 5)), var(c(2, 3, 4, 5, 6))))
  )
})

test_that("an all-unusable prediction matrix raises an APS error", {
  prediction_matrix <- rbind(
    c(1, NA, NA, NA, NA),
    c(NA, NA, NA, NA, 7)
  )

  expect_error(
    suppressWarnings(calculate_phi(prediction_matrix, 1:10, "metric")),
    "All objects .* fewer than two non-missing predictions"
  )
})

test_that("many unusable objects still produce one warning", {
  prediction_matrix <- rbind(c(1, 2), cbind(NA_real_, rep(1, 999)))

  result <- capture_warnings(calculate_phi(prediction_matrix, 1:10, "metric"))
  exclusion_warnings <- grep("objects were excluded", result$warnings, value = TRUE)

  expect_length(exclusion_warnings, 1)
  expect_match(exclusion_warnings, "999 of 1000 objects")
})

test_that("no exclusion warning is emitted when every object is usable", {
  result <- capture_warnings(calculate_phi(matrix(c(1, 2, 3, 4), nrow = 2), 1:4, "metric"))
  expect_length(grep("objects were excluded", result$warnings), 0)
})
