reference_ordinal_delta2 <- function(freqs) {
  K <- length(freqs)
  delta2 <- matrix(0, K, K)
  for (c in seq_len(K - 1)) {
    for (k in (c + 1):K) {
      distance <- sum(freqs[c:k]) - (freqs[c] + freqs[k]) / 2
      delta2[c, k] <- distance^2
      delta2[k, c] <- distance^2
    }
  }
  delta2
}

test_that("metric phi returns only object_stability as the new field", {
  prediction_matrix <- rbind(
    A = c(1, 2, 3, 4, 5),
    B = c(2, 2, 4, 4, 4),
    C = c(NA, NA, 1, NA, NA)
  )
  training <- 1:10

  result <- suppressWarnings(calculate_phi(prediction_matrix, training, "metric"))

  D_i <- c(
    A = var(c(1, 2, 3, 4, 5)),
    B = var(c(2, 2, 4, 4, 4)),
    C = NA_real_
  )
  D_exp <- var(training)
  expected_stability <- c(
    A = 1 - D_i[["A"]] / D_exp,
    B = 1 - D_i[["B"]] / D_exp,
    C = NA_real_
  )

  expect_named(
    result,
    c(
      "prediction_stability", "description", "observed_instability",
      "expected_instability", "object_stability"
    )
  )
  expect_false("object_instability" %in% names(result))
  expect_null(result$object_instability)
  expect_equal(result$observed_instability, mean(D_i[1:2]))
  expect_equal(result$expected_instability, D_exp)
  expect_equal(result$prediction_stability, 1 - mean(D_i[1:2]) / D_exp)
  expect_equal(result$object_stability, expected_stability)
})

test_that("row names from matrices and data frames are preserved", {
  matrix_input <- rbind(first = c(1, 2, 3, 4, 5), second = c(2, 3, 4, 5, 6))
  matrix_result <- suppressWarnings(calculate_phi(matrix_input, 1:10, "metric"))
  expect_equal(names(matrix_result$object_stability), c("first", "second"))

  data_frame_input <- as.data.frame(matrix_input)
  data_frame_result <- suppressWarnings(calculate_phi(data_frame_input, 1:10, "metric"))
  expect_equal(names(data_frame_result$object_stability), c("first", "second"))
})

test_that("fallback names are used when row names are absent", {
  no_names <- matrix(c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10), nrow = 2)
  result <- suppressWarnings(calculate_phi(no_names, 1:10, "metric"))
  expect_equal(names(result$object_stability), c("object_1", "object_2"))

  default_names <- as.data.frame(no_names)
  result <- suppressWarnings(calculate_phi(default_names, 1:10, "metric"))
  expect_equal(names(result$object_stability), c("object_1", "object_2"))

  empty_names <- no_names
  rownames(empty_names) <- c("", "")
  result <- suppressWarnings(calculate_phi(empty_names, 1:10, "metric"))
  expect_equal(names(result$object_stability), c("object_1", "object_2"))
})

test_that("excluded objects stay at their positions with NA stability", {
  prediction_matrix <- rbind(
    A = c(1, 2, 3, 4, 5),
    B = c(NA, NA, 1, NA, NA),
    C = c(2, 3, 4, 5, 6)
  )
  result <- suppressWarnings(calculate_phi(prediction_matrix, 1:10, "metric"))

  expect_equal(names(result$object_stability), c("A", "B", "C"))
  expect_true(is.na(result$object_stability[["B"]]))
  expect_false(is.na(result$object_stability[["A"]]))
  expect_false(is.na(result$object_stability[["C"]]))
})

test_that("object_stability follows the degenerate expected-instability rules", {
  prediction_matrix <- rbind(
    A = c(1, 1, 1, 1, 1),
    B = c(1, 2, 1, 2, 1)
  )
  result <- capture_warnings(
    calculate_phi(prediction_matrix, rep(1, 5), "metric")
  )

  expect_equal(result$value$object_stability, c(A = 1, B = NA_real_))
  expect_equal(result$value$observed_instability, mean(c(0, var(c(1, 2, 1, 2, 1)))))
  expect_true(is.na(result$value$prediction_stability))

  single_zero <- capture_warnings(
    calculate_phi(rbind(A = c(1, 1, 1, 1, 1)), rep(1, 5), "metric")
  )
  expect_equal(single_zero$value$object_stability, c(A = 1))
  expect_equal(single_zero$value$prediction_stability, 1)
})

test_that("categorical object_stability matches the pairwise disagreement", {
  prediction_matrix <- rbind(
    A = c("x", "x", "y", "x", "y"),
    B = c("y", "y", "x", "y", "x"),
    C = c(NA, NA, "x", NA, NA)
  )
  training <- c("x", "y", "x", "y")

  result <- suppressWarnings(calculate_phi(prediction_matrix, training, "categorical"))

  D_i <- c(
    A = 12 / 20,
    B = 12 / 20,
    C = NA_real_
  )
  D_exp <- 0.5
  expect_equal(result$object_stability, 1 - D_i / D_exp)
})

test_that("ordinal object_stability uses the ordinal distance", {
  training <- c("a", "b", "c", "b")
  levels_in_order <- c("a", "b", "c")
  prediction_matrix <- rbind(
    A = c("a", "b", "c", "a", "b"),
    B = c("b", "b", "b", "b", "b"),
    C = c(NA, NA, "b", NA, NA)
  )

  result <- suppressWarnings(
    calculate_phi(prediction_matrix, training, "ordinal", levels_in_order)
  )

  training_codes <- match(training, levels_in_order)
  delta2 <- reference_ordinal_delta2(as.numeric(table(factor(training_codes, levels = 1:3))))
  P_c <- as.numeric(prop.table(table(factor(training_codes, levels = 1:3))))
  D_exp <- sum(delta2 * outer(P_c, P_c))

  object_A <- match(prediction_matrix["A", ], levels_in_order)
  pair_sum <- 0
  for (r in 1:4) {
    for (s in (r + 1):5) {
      pair_sum <- pair_sum + delta2[object_A[r], object_A[s]]
    }
  }
  D_A <- 2 / (5 * 4) * pair_sum

  expect_equal(result$expected_instability, D_exp)
  expect_equal(result$object_stability[["A"]], 1 - D_A / D_exp)
  expect_equal(result$object_stability[["B"]], 1)
  expect_true(is.na(result$object_stability[["C"]]))
})

test_psi_object_values <- function(prediction_space) {
  prediction_matrix <- rbind(
    A = c(1, 2, 3, 4, 5),
    B = c(2, 3, 4, 5, 6)
  )
  result <- suppressWarnings(calculate_psi(prediction_matrix, prediction_space, "metric"))
  D_i <- c(A = var(prediction_matrix["A", ]), B = var(prediction_matrix["B", ]))
  D_exp <- var(as.vector(as.matrix(prediction_space)))
  list(result = result, expected = 1 - D_i / D_exp)
}

test_that("psi returns object_stability for matrices and data frames", {
  prediction_space <- matrix(1:20, nrow = 5)
  matrix_check <- test_psi_object_values(prediction_space)
  expect_equal(matrix_check$result$object_stability, matrix_check$expected)
  expect_equal(names(matrix_check$result$object_stability), c("A", "B"))

  data_frame_check <- test_psi_object_values(as.data.frame(prediction_space))
  expect_equal(data_frame_check$result$object_stability, data_frame_check$expected)
})

test_that("psi categorical object_stability uses pairwise disagreement", {
  prediction_matrix <- rbind(
    A = c("x", "x", "y", "x", "y"),
    B = c("y", "y", "x", "y", "x")
  )
  prediction_space <- rbind(
    c("x", "y", "x", "y"),
    c("y", "x", "y", "x")
  )

  result <- suppressWarnings(
    calculate_psi(prediction_matrix, prediction_space, "categorical")
  )

  D_i <- c(A = 12 / 20, B = 12 / 20)
  P_c <- as.numeric(prop.table(table(as.vector(prediction_space))))
  D_exp <- 1 - sum(P_c^2)

  expect_equal(result$expected_instability, D_exp)
  expect_equal(result$object_stability, 1 - D_i / D_exp)
})

test_that("psi ordinal object_stability uses the ordinal distance", {
  levels_in_order <- c("a", "b", "c")
  prediction_matrix <- rbind(
    A = c("a", "a", "b", "a", "b"),
    B = c("c", "c", "b", "c", "b")
  )
  prediction_space <- rbind(
    c("a", "b", "c", "a"),
    c("c", "b", "a", "c")
  )

  result <- suppressWarnings(
    calculate_psi(prediction_matrix, prediction_space, "ordinal", levels_in_order)
  )

  space_codes <- match(as.character(prediction_space), levels_in_order)
  freqs <- as.numeric(table(factor(space_codes, levels = seq_along(levels_in_order))))
  delta2 <- reference_ordinal_delta2(freqs)
  P_c <- freqs / sum(freqs)
  D_exp <- sum(delta2 * outer(P_c, P_c))

  object_instability <- function(values) {
    codes <- match(values, levels_in_order)
    pair_sum <- 0
    for (r in 1:4) {
      for (s in (r + 1):5) {
        pair_sum <- pair_sum + delta2[codes[r], codes[s]]
      }
    }
    2 / (5 * 4) * pair_sum
  }

  expect_equal(result$expected_instability, D_exp)
  expect_equal(
    result$object_stability,
    c(
      A = 1 - object_instability(prediction_matrix["A", ]) / D_exp,
      B = 1 - object_instability(prediction_matrix["B", ]) / D_exp
    )
  )
})
