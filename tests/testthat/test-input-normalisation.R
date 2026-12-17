# Helpers -------------------------------------------------------------------

metric_matrix <- matrix(c(1, 3, 2, 5, 4, 6, 7, 8, 9, 10), nrow = 2)
metric_training <- 1:10

categorical_matrix <- matrix(
  c("A", "B", "A", "B", "A", "B", "A", "B", "A", "B"),
  nrow = 2
)
categorical_training <- c("A", "B", "A", "B")

ordinal_matrix <- matrix(
  c("low", "high", "mid", "high", "low", "mid", "mid", "low", "high", "mid"),
  nrow = 2
)
ordinal_training <- factor(c("low", "mid", "high", "mid"), levels = c("high", "mid", "low"))
ordinal_levels <- c("low", "mid", "high")

# C-01: matrix/data.frame equivalence ---------------------------------------

test_that("metric phi and psi are identical for matrix and data.frame input", {
  phi_matrix <- suppressWarnings(
    calculate_phi(metric_matrix, metric_training, scale = "metric")
  )
  phi_data_frame <- suppressWarnings(
    calculate_phi(as.data.frame(metric_matrix), metric_training, scale = "metric")
  )
  expect_equal(phi_data_frame, phi_matrix)

  prediction_space <- matrix(1:20, nrow = 5)
  psi_matrix <- suppressWarnings(
    calculate_psi(metric_matrix, prediction_space, scale = "metric")
  )
  psi_data_frame <- suppressWarnings(
    calculate_psi(
      as.data.frame(metric_matrix),
      as.data.frame(prediction_space),
      scale = "metric"
    )
  )
  expect_equal(psi_data_frame, psi_matrix)
})

test_that("categorical and ordinal results are identical for matrix and mixed data.frame input", {
  categorical_frame <- as.data.frame(categorical_matrix)
  categorical_frame[[1]] <- factor(categorical_frame[[1]])
  categorical_frame[[3]] <- factor(categorical_frame[[3]])

  expect_equal(
    suppressWarnings(calculate_phi(categorical_frame, factor(categorical_training), "categorical")),
    suppressWarnings(calculate_phi(categorical_matrix, categorical_training, "categorical"))
  )

  ordinal_frame <- as.data.frame(ordinal_matrix)
  ordinal_frame[[1]] <- factor(ordinal_frame[[1]])
  ordinal_frame[[3]] <- factor(ordinal_frame[[3]])

  expect_equal(
    suppressWarnings(calculate_phi(ordinal_frame, ordinal_training, "ordinal", ordinal_levels)),
    suppressWarnings(calculate_phi(ordinal_matrix, ordinal_training, "ordinal", ordinal_levels))
  )

  prediction_space <- matrix(
    c("low", "mid", "high", "low", "mid", "high", "low", "mid", "high", "low"),
    nrow = 5
  )
  expect_equal(
    suppressWarnings(calculate_psi(ordinal_frame, prediction_space, "ordinal", ordinal_levels)),
    suppressWarnings(calculate_psi(ordinal_matrix, prediction_space, "ordinal", ordinal_levels))
  )
})

# M-02: NA counts ------------------------------------------------------------

test_that("NA counts and percentages use the number of cells for data frames", {
  frame_with_nas <- data.frame(
    a = c(1, 2),
    b = c(NA, 3),
    c = c(4, NA),
    d = c(5, 6),
    e = c(7, 9),
    f = c(8, 10)
  )
  result <- capture_warnings(calculate_phi(frame_with_nas, 1:10, "metric"))
  expect_true(any(grepl("2 out of 12 values are missing \\(16.67% NAs\\)", result$warnings)))

  matrix_with_na <- matrix(c(1, 2, NA, 4, 5, 6), nrow = 3)
  result <- capture_warnings(calculate_phi(matrix_with_na, 1:6, "metric"))
  expect_true(any(grepl("1 out of 6 values are missing \\(16.67% NAs\\)", result$warnings)))

  result <- capture_warnings(APS:::prediction_matrix_helper(matrix(NA_real_, 2, 2)))
  expect_true(any(grepl("4 out of 4 values are missing \\(100% NAs\\)", result$warnings)))
})

# M-10: type compatibility ---------------------------------------------------

test_that("categorical accepts equivalent factor, character and ordered representations", {
  factor_training <- factor(categorical_training)
  ordered_training <- ordered(categorical_training, levels = c("A", "B"))

  base_result <- suppressWarnings(
    calculate_phi(categorical_matrix, categorical_training, "categorical")
  )
  expect_equal(
    suppressWarnings(calculate_phi(categorical_matrix, factor_training, "categorical")),
    base_result
  )
  expect_equal(
    suppressWarnings(calculate_phi(categorical_matrix, ordered_training, "categorical")),
    base_result
  )
})

test_that("ordinal accepts ordered and unordered factors and uses ordinal_levels for order", {
  unordered_training <- factor(as.character(ordinal_training))

  ordered_result <- suppressWarnings(
    calculate_phi(ordinal_matrix, ordinal_training, "ordinal", ordinal_levels)
  )
  unordered_result <- suppressWarnings(
    calculate_phi(ordinal_matrix, unordered_training, "ordinal", ordinal_levels)
  )
  expect_equal(unordered_result, ordered_result)
})

test_that("integer and double inputs are equivalent", {
  integer_result <- suppressWarnings(
    calculate_phi(matrix(1:10, 2), 1:10, "metric")
  )
  double_result <- suppressWarnings(
    calculate_phi(matrix(as.numeric(1:10), 2), as.numeric(1:10), "metric")
  )
  expect_equal(double_result, integer_result)
})

test_that("logical is accepted for categorical and ordinal but rejected for metric", {
  logical_matrix <- matrix(c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE), nrow = 2)

  expect_error(
    suppressWarnings(calculate_phi(logical_matrix, c(TRUE, FALSE), "metric")),
    "metric.*numeric"
  )
  expect_s3_class(
    suppressWarnings(calculate_phi(logical_matrix, c(TRUE, FALSE), "categorical")),
    "prediction_stability"
  )
  expect_s3_class(
    suppressWarnings(
      calculate_phi(logical_matrix, c(TRUE, FALSE), "ordinal", c(FALSE, TRUE))
    ),
    "prediction_stability"
  )
})

test_that("metric rejects non-numeric inputs with an APS-specific message", {
  expect_error(
    suppressWarnings(calculate_phi(matrix(c("a", "b", "a", "b"), nrow = 2), 1:4, "metric")),
    "metric.*numeric"
  )
  expect_error(
    suppressWarnings(calculate_phi(data.frame(a = c(1, 2), b = c("x", "y")), 1:4, "metric")),
    "metric.*numeric"
  )
})

test_that("ordinal_levels may be a factor and its levels are used", {
  repeated_levels <- factor(
    rep(ordinal_levels, 10),
    levels = ordinal_levels
  )

  expect_equal(
    suppressWarnings(calculate_phi(ordinal_matrix, ordinal_training, "ordinal", repeated_levels)),
    suppressWarnings(calculate_phi(ordinal_matrix, ordinal_training, "ordinal", ordinal_levels))
  )
})

test_that("prediction_space accepts bare factor vectors", {
  prediction_matrix <- rbind(
    c("A", "A", "B", "A", "B"),
    c("B", "A", "B", "A", "B")
  )
  factor_space <- factor(c("A", "B", "A", "B", "A", "B"), levels = c("A", "B"))

  factor_result <- suppressWarnings(
    calculate_psi(prediction_matrix, factor_space, "categorical")
  )
  character_result <- suppressWarnings(
    calculate_psi(prediction_matrix, as.character(factor_space), "categorical")
  )
  matrix_result <- suppressWarnings(
    calculate_psi(
      prediction_matrix,
      matrix(as.character(factor_space), ncol = 2),
      "categorical"
    )
  )

  expect_equal(factor_result, character_result)
  expect_equal(factor_result, matrix_result)

  ordinal_matrix <- rbind(
    c("low", "mid", "high", "low", "mid"),
    c("mid", "high", "low", "mid", "high")
  )
  ordinal_space <- factor(
    c("low", "mid", "high", "low", "mid", "high"),
    levels = c("low", "mid", "high")
  )
  ordinal_levels <- c("low", "mid", "high")

  ordinal_factor <- suppressWarnings(
    calculate_psi(ordinal_matrix, ordinal_space, "ordinal", ordinal_levels)
  )
  ordinal_character <- suppressWarnings(
    calculate_psi(ordinal_matrix, as.character(ordinal_space), "ordinal", ordinal_levels)
  )
  ordinal_frame <- suppressWarnings(
    calculate_psi(
      ordinal_matrix,
      as.data.frame(matrix(as.character(ordinal_space), ncol = 2)),
      "ordinal",
      ordinal_levels
    )
  )

  expect_equal(ordinal_factor, ordinal_character)
  expect_equal(ordinal_factor, ordinal_frame)
})

test_that("prediction_space still rejects unsupported shapes", {
  prediction_matrix <- matrix(c(1, 2, 3, 4, 5, 6), nrow = 2)

  expect_error(
    suppressWarnings(calculate_psi(prediction_matrix, list(1:6), "metric")),
    "must be provided"
  )
  expect_error(
    suppressWarnings(calculate_psi(prediction_matrix, array(1:6, dim = c(1, 2, 3)), "metric")),
    "must be provided"
  )
})
