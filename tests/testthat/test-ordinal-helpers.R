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

reference_expected_ordinal <- function(freqs) {
  P_c <- freqs / sum(freqs)
  delta2 <- reference_ordinal_delta2(freqs)
  sum(delta2 * outer(P_c, P_c))
}

test_that("the ordinal distance matrix matches the independent reference", {
  frequency_vectors <- list(
    c(2, 3, 5),
    c(10, 1, 1, 1),
    c(2, 0, 5, 1),
    c(1, 1),
    c(4, 4, 4, 4, 4)
  )

  for (freqs in frequency_vectors) {
    x <- rep(seq_along(freqs), freqs)
    expected <- reference_ordinal_delta2(freqs)
    actual <- APS:::build_ordinal_dist_matrix(x, length(freqs))

    expect_equal(actual, expected, tolerance = 1e-12)
    expect_equal(actual, t(actual))
    expect_equal(diag(actual), rep(0, length(freqs)))
  }
})

test_that("the expected ordinal instability matches the independent reference", {
  frequency_vectors <- list(
    c(2, 3, 5),
    c(10, 1, 1, 1),
    c(2, 0, 5, 1),
    c(1, 1),
    c(4, 4, 4, 4, 4)
  )

  for (freqs in frequency_vectors) {
    x <- rep(seq_along(freqs), freqs)
    expect_equal(
      APS:::calculate_expected_instability(x, "ordinal", length(freqs)),
      reference_expected_ordinal(freqs),
      tolerance = 1e-12
    )
  }
})

test_that("the ordinal helpers support a single level", {
  expect_equal(
    APS:::build_ordinal_dist_matrix(rep(1, 3), 1),
    matrix(0, 1, 1)
  )
  expect_equal(
    APS:::calculate_expected_instability(rep(1, 3), "ordinal", 1),
    0
  )
})
