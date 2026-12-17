test_that("the package exports the public API", {
  expect_true(is.function(calculate_phi))
  expect_true(is.function(calculate_psi))
})

test_that("the shipped datasets are available and have the documented shape", {
  expect_true(is.matrix(example_prediction_matrix))
  expect_true(is.matrix(example_prediction_space))
  expect_equal(dim(example_prediction_matrix), c(50L, 10L))
  expect_equal(dim(example_prediction_space), c(200L, 10L))
  expect_s3_class(phenotype, "data.frame")
  expect_s3_class(genotype, "data.frame")
  expect_equal(nrow(phenotype), 250L)
  expect_equal(nrow(genotype), 250L)
})
