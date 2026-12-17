test_that("numeric Inf, -Inf and NaN are rejected in the prediction matrix", {
  expect_error(
    suppressWarnings(
      calculate_phi(matrix(c(Inf, 1, 2, 3, 4, 5), nrow = 2), 1:6, "metric")
    ),
    "non-finite"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(matrix(c(-Inf, 1, 2, 3, 4, 5), nrow = 2), 1:6, "metric")
    ),
    "non-finite"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(matrix(c(NaN, 1, 2, 3, 4, 5), nrow = 2), 1:6, "metric")
    ),
    "non-finite"
  )
  expect_error(
    suppressWarnings(
      calculate_phi(
        data.frame(a = c(Inf, 1), b = c(2, 3), c = c(4, 5)),
        1:6,
        "metric"
      )
    ),
    "non-finite"
  )
})

test_that("character Inf and NaN labels remain valid categorical and ordinal values", {
  label_matrix <- matrix(c("Inf", "NaN", "Inf", "NaN"), nrow = 2)

  expect_s3_class(
    suppressWarnings(
      calculate_phi(label_matrix, c("Inf", "NaN"), "categorical")
    ),
    "prediction_stability"
  )
  expect_s3_class(
    suppressWarnings(
      calculate_phi(label_matrix, c("Inf", "NaN"), "ordinal", c("Inf", "NaN"))
    ),
    "prediction_stability"
  )
})

test_that("ordinary NA is still treated as missing and logical data is finite", {
  expect_s3_class(
    suppressWarnings(
      calculate_phi(matrix(c(NA, 1, 2, 3), nrow = 2), 1:4, "metric")
    ),
    "prediction_stability"
  )

  logical_matrix <- matrix(c(TRUE, FALSE, TRUE, FALSE), nrow = 2)
  expect_s3_class(
    suppressWarnings(calculate_phi(logical_matrix, c(TRUE, FALSE), "categorical")),
    "prediction_stability"
  )
})
