metric_matrix <- matrix(c(1, 3, 2, 5, 4, 6, 7, 8, 9, 10), nrow = 2)
metric_training <- 1:10

ordinal_matrix <- rbind(
  c("1", "2", "3", "1", "2"),
  c("2", "3", "1", "2", "3")
)
ordinal_training <- c("1", "2", "3", "1")
ordinal_levels <- c("1", "2", "3")

test_that("scale must be one non-missing value with an exact match", {
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, NULL)),
    "must be exactly one"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, NA_character_)),
    "must be exactly one"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, character(0))),
    "must be exactly one"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, c("metric", "ordinal"))),
    "must be exactly one"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, "met")),
    "must be exactly one"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, "Metric")),
    "must be exactly one"
  )
  expect_error(
    suppressWarnings(calculate_phi(metric_matrix, metric_training)),
    "must be provided"
  )
  expect_error(
    suppressWarnings(calculate_psi(metric_matrix, metric_matrix)),
    "must be provided"
  )
})

test_that("valid scales still work, including factor scale", {
  expect_s3_class(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, "metric")),
    "prediction_stability"
  )
  expect_s3_class(
    suppressWarnings(calculate_phi(metric_matrix, metric_training, factor("metric"))),
    "prediction_stability"
  )
})

test_that("ordinal_levels is only validated for the ordinal scale", {
  result <- capture_warnings(
    calculate_phi(metric_matrix, metric_training, "metric", ordinal_levels = c("a", "a"))
  )

  expect_true(any(grepl("ignored", result$warnings)))
  expect_s3_class(result$value, "prediction_stability")
})

test_that("ordinal_levels accepts character, numeric and factor representations", {
  character_result <- suppressWarnings(
    calculate_phi(ordinal_matrix, ordinal_training, "ordinal", ordinal_levels)
  )
  numeric_result <- suppressMessages(suppressWarnings(
    calculate_phi(ordinal_matrix, ordinal_training, "ordinal", 1:3)
  ))
  factor_result <- suppressWarnings(
    calculate_phi(ordinal_matrix, ordinal_training, "ordinal", factor(ordinal_levels))
  )
  ordered_result <- suppressWarnings(
    calculate_phi(
      ordinal_matrix, ordinal_training, "ordinal",
      ordered(ordinal_levels, levels = ordinal_levels)
    )
  )

  expect_equal(numeric_result, character_result)
  expect_equal(factor_result, character_result)
  expect_equal(ordered_result, character_result)
})

test_that("ordinal_levels rejects duplicates, missing values and too few levels", {
  expect_error(
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", c("1", "1", "2"))
    ),
    "duplicate"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", c(1, "1", 2))
    ),
    "duplicate"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", c("1", NA, "2"))
    ),
    "missing"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", character(0))
    ),
    "at least two"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", "1")
    ),
    "at least two"
  )
})

test_that("unused factor levels are kept and factor levels do not override ordinal_levels", {
  with_unused <- factor(c("1", "2"), levels = c("1", "2", "3"))
  explicit <- c("1", "2", "3")

  expect_equal(
    suppressWarnings(calculate_phi(ordinal_matrix, ordinal_training, "ordinal", with_unused)),
    suppressWarnings(calculate_phi(ordinal_matrix, ordinal_training, "ordinal", explicit))
  )

  reversed_training <- factor(
    ordinal_training,
    levels = rev(ordinal_levels)
  )
  expect_equal(
    suppressWarnings(
      calculate_phi(ordinal_matrix, reversed_training, "ordinal", ordinal_levels)
    ),
    suppressWarnings(
      calculate_phi(ordinal_matrix, ordinal_training, "ordinal", ordinal_levels)
    )
  )
})

test_that("training values must be represented in ordinal_levels", {
  expect_error(
    suppressWarnings(
      calculate_phi(ordinal_matrix, c("1", "2", "3", "4"), "ordinal", ordinal_levels)
    ),
    "ordinal_levels"
  )
})
