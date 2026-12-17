test_that("phenotype has the documented structure", {
  expect_s3_class(phenotype, "data.frame")
  expect_equal(dim(phenotype), c(250L, 4L))
  expect_equal(names(phenotype), c("ID", "yield", "leafblight", "maturityclass"))

  expect_type(phenotype$ID, "character")
  expect_true(is.numeric(phenotype$yield))
  expect_s3_class(phenotype$leafblight, "ordered")
  expect_s3_class(phenotype$maturityclass, "ordered")
  expect_equal(nlevels(phenotype$leafblight), 9L)
  expect_equal(nlevels(phenotype$maturityclass), 5L)
  expect_equal(levels(phenotype$maturityclass), c("Very_Early", "Early", "Mid_Early", "Mid_Late", "Late"))

  expect_false(anyNA(phenotype))
  expect_equal(anyDuplicated(phenotype$ID), 0L)
})

test_that("genotype has the documented structure", {
  expect_s3_class(genotype, "data.frame")
  expect_equal(dim(genotype), c(250L, 5001L))
  expect_type(genotype$ID, "character")
  expect_identical(genotype$ID, phenotype$ID)
  expect_false(anyNA(genotype))

  marker_names <- names(genotype)[-1]
  expect_true(all(vapply(genotype[-1], is.numeric, logical(1))))
  expect_true(all(grepl("^SNP_(YLD|LBS|MAT|LD|RND)_", marker_names)))

  expect_equal(sum(grepl("^SNP_YLD_", marker_names)), 20L)
  expect_equal(sum(grepl("^SNP_LBS_", marker_names)), 12L)
  expect_equal(sum(grepl("^SNP_MAT_", marker_names)), 4L)
  expect_equal(sum(grepl("^SNP_LD_", marker_names)), 360L)
  expect_equal(sum(grepl("^SNP_RND_", marker_names)), 4604L)
})

test_that("example prediction matrices have the documented structure", {
  expect_true(is.matrix(example_prediction_matrix))
  expect_true(is.matrix(example_prediction_space))
  expect_equal(dim(example_prediction_matrix), c(50L, 10L))
  expect_equal(dim(example_prediction_space), c(200L, 10L))
  expect_true(is.numeric(example_prediction_matrix))
  expect_true(is.numeric(example_prediction_space))
  expect_false(anyNA(example_prediction_matrix))
  expect_false(anyNA(example_prediction_space))
})
