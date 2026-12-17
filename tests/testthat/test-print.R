make_result <- function(stability = 0.8434112, observed = 0.1, expected = 0.2) {
  structure(
    list(
      prediction_stability = stability,
      description = "Test stability",
      observed_instability = observed,
      expected_instability = expected
    ),
    class = "prediction_stability"
  )
}

test_that("print uses five significant digits by default", {
  output <- capture.output(print(make_result()))
  expect_true(any(grepl("Prediction stability: 0.84341", output, fixed = TRUE)))
  expect_true(any(grepl("Observed instability: 0.1", output, fixed = TRUE)))
  expect_true(any(grepl("Expected instability: 0.2", output, fixed = TRUE)))
})

test_that("print honours the digits argument", {
  output_two <- capture.output(print(make_result(), digits = 2))
  expect_true(any(grepl("Prediction stability: 0.84", output_two, fixed = TRUE)))

  output_eight <- capture.output(print(make_result(), digits = 8))
  expect_true(any(grepl("Prediction stability: 0.8434112", output_eight, fixed = TRUE)))
})

test_that("print handles NA, NaN, Inf and negative values", {
  values <- c(NA_real_, NaN, Inf, -1)
  output <- capture.output(print(make_result(stability = values)))

  expect_true(any(grepl("NA", output, fixed = TRUE)))
  expect_true(any(grepl("NaN", output, fixed = TRUE)))
  expect_true(any(grepl("Inf", output, fixed = TRUE)))
  expect_true(any(grepl("-1", output, fixed = TRUE)))
})

test_that("print returns the object invisibly", {
  result <- make_result()
  printed <- capture.output(returned <- withVisible(print(result)))

  expect_false(returned$visible)
  expect_identical(returned$value, result)
})
