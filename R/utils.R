scale_helper <- function(scale){
  choices <- c("metric", "ordinal", "categorical")

  if (length(scale) != 1L || is.na(scale)) {
    stop(
      "'scale' must be exactly one of \"metric\", \"ordinal\" or \"categorical\".",
      call. = FALSE
    )
  }

  scale <- as.character(scale)
  if (!(scale %in% choices)) {
    stop(
      "'scale' must be exactly one of \"metric\", \"ordinal\" or \"categorical\".",
      call. = FALSE
    )
  }

  scale
}

#' Returns the type of the vector
#'
#' @param x Vector
#' @returns String specifying the type of the vector
#' @noRd
get_vector_type <- function(x){
  if(is.ordered(x)) return("ordered")
  if(is.factor(x)) return("factor")
  if(is.numeric(x)) return("numeric")
  if(is.character(x)) return("character")
  if(is.logical(x)) return("logical")
  return("unknown")
}

#' Rejects non-finite numeric values while leaving ordinary NA as missing
#'
#' @param x Vector, matrix or data.frame.
#' @param arg Name of the argument for the error message.
#' @noRd
check_nonfinite <- function(x, arg){
  if(is.data.frame(x)){
    values <- unlist(
      lapply(x, function(column) if(is.numeric(column)) as.vector(column) else NULL),
      use.names = FALSE
    )
  } else if(is.numeric(x)){
    values <- as.vector(x)
  } else{
    return(invisible(NULL))
  }

  invalid <- is.nan(values) | is.infinite(values)
  if(any(invalid)){
    stop(
      "'", arg, "' contains ", sum(invalid),
      " non-finite value(s) (Inf, -Inf or NaN). Only NA is treated as missing; please remove or replace them.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Verifies that prediction_matrix has the correct type and performs basic checks on its structure
#'
#' @param prediction_matrix Matrix or data.frame containing R predictions for N objects
#' @returns The type of values in the prediction_matrix
#' @noRd
prediction_matrix_helper <- function(prediction_matrix){
  if(is.null(prediction_matrix)){
    stop("'prediction_matrix' must be provided.")
  }

  if(!is.matrix(prediction_matrix) && !is.data.frame(prediction_matrix)){
    stop("'prediction_matrix' must be either a matrix or a data.frame.")
  }

  check_nonfinite(prediction_matrix, "prediction_matrix")

  if(is.data.frame(prediction_matrix)){
    col_classes <- vapply(prediction_matrix, get_vector_type, character(1))
    if(any(col_classes == "unknown")){
      stop("All values in 'prediction_matrix' must be numeric, factor, character, or logical.")
    }
    variable_type <- col_classes[1]
  } else{
    variable_type <- get_vector_type(prediction_matrix[,1])
    if(variable_type == "unknown"){
      stop("All values in 'prediction_matrix' must be numeric, factor, character, or logical.")
    }
  }

  if(ncol(prediction_matrix) < 2){
    stop("'prediction_matrix' must contain predictions from at least two repetitions (columns).")
  }
  if(nrow(prediction_matrix) < 1){
    stop("'prediction_matrix' must contain at least one object (row).")
  }

  if(anyNA(prediction_matrix)) {
    countMissing <- sum(is.na(prediction_matrix))
    n_values <- nrow(prediction_matrix) * ncol(prediction_matrix)
    warning(paste0("'prediction_matrix' contains missing values (NAs).\n", countMissing, " out of ", n_values, " values are missing (",round(countMissing/n_values*100,2),"% NAs)"))
  }

  row_unique <- apply(prediction_matrix, 1, function(x) length(unique(na.omit(x))))
  if(all(row_unique <= 1)){
    warning("Predictions are identical across repetitions for all objects.")
  }

  if (ncol(prediction_matrix) < 5) {
    warning("'prediction_matrix' contains fewer than 5 repeated predictions.\nStability estimates may be unreliable.")
  }

  return(variable_type)
}

#' Verifies that prediction_space has the correct type and performs basic checks on its structure
#'
#' @param prediction_space Matrix or data.frame containing R predictions for training data
#' @return The type of values in the prediction_space
#' @noRd
prediction_space_helper <- function(prediction_space){

  if(is.data.frame(prediction_space) | is.matrix(prediction_space)){
    col_unique <- apply(prediction_space, 2, function(x) length(unique(na.omit(x))))
    if(length(unique(col_unique)) == 1 &&
       all(apply(prediction_space, 1, function(x) length(unique(na.omit(x)))) == 1)){
      warning("Predictions appear identical across repetitions. Model may not be non-deterministic.")
    }
  }
  
  if(is.data.frame(prediction_space)){
    col_classes <- vapply(prediction_space, get_vector_type, character(1))
    if(any(col_classes == "unknown")){
      stop("All values in 'prediction_space' must be numeric, factor, character, or logical.")
    }
    variable_type <- col_classes[1]
  } else{
    variable_type <- get_vector_type(prediction_space[,1])
    if(variable_type == "unknown"){
      stop("All values in 'prediction_space' must be numeric, factor, character, or logical.")
    }
  }
  
  return(variable_type)
}

#' Normalises the prediction matrix to a single internal representation
#'
#' Metric predictions are numeric; categorical and ordinal predictions are
#' character labels. Data frames are normalised column by column before
#' combining so that mixed factor/character columns are supported.
#'
#' @param prediction_matrix Matrix or data.frame of repeated predictions.
#' @param scale One of "metric", "ordinal" or "categorical".
#' @returns A matrix with the canonical type for the scale.
#' @noRd
normalise_prediction_matrix <- function(prediction_matrix, scale){
  if(is.data.frame(prediction_matrix)){
    if(scale != "metric" &&
       any(vapply(prediction_matrix, function(x) is.numeric(x) && !is.logical(x), logical(1)))){
      message("Numeric values converted to characters for ", scale, " scale")
    }

    object_names <- rownames(prediction_matrix)
    if (!is.null(object_names) &&
        identical(object_names, as.character(seq_len(nrow(prediction_matrix))))) {
      object_names <- NULL
    }

    columns <- lapply(prediction_matrix, function(column){
      column_type <- get_vector_type(column)
      if(scale == "metric"){
        if(column_type != "numeric"){
          stop("'scale' = 'metric' requires numeric predictions in every column of 'prediction_matrix'.")
        }
        as.numeric(column)
      } else{
        as.character(column)
      }
    })

    prediction_matrix <- do.call(cbind, columns)
    if(!is.null(object_names)){
      rownames(prediction_matrix) <- object_names
    } else{
      rownames(prediction_matrix) <- NULL
    }
    return(prediction_matrix)
  }

  prediction_type <- get_vector_type(prediction_matrix[, 1])

  if(scale == "metric"){
    if(prediction_type != "numeric"){
      stop("'scale' = 'metric' requires numeric predictions in 'prediction_matrix'.")
    }
    return(prediction_matrix)
  }

  if(prediction_type != "character"){
    if(prediction_type == "numeric"){
      message("Numeric values converted to characters for ", scale, " scale")
    }
    prediction_matrix <- matrix(
      as.character(prediction_matrix),
      nrow = nrow(prediction_matrix),
      dimnames = dimnames(prediction_matrix)
    )
  }

  prediction_matrix
}

#' Normalises the training data to the internal representation of a scale
#'
#' @param training_data Vector, matrix or data.frame of training observations
#'   or out-of-sample predictions.
#' @param scale One of "metric", "ordinal" or "categorical".
#' @returns A numeric or character vector.
#' @noRd
normalise_training_data <- function(training_data, scale){
  if(is.data.frame(training_data)){
    if(scale != "metric" &&
       any(vapply(training_data, function(x) is.numeric(x) && !is.logical(x), logical(1)))){
      message("Numeric values converted to characters for ", scale, " scale")
    }

    columns <- lapply(training_data, function(column){
      column_type <- get_vector_type(column)
      if(column_type == "unknown"){
        stop("All values in the training data must be numeric, factor, character, or logical.")
      }
      if(scale == "metric"){
        if(column_type != "numeric"){
          stop("'scale' = 'metric' requires numeric training data.")
        }
        as.numeric(column)
      } else{
        as.character(column)
      }
    })

    return(as.vector(do.call(cbind, columns)))
  }

  training_type <- get_vector_type(training_data)
  if(training_type == "unknown"){
    stop("All values in the training data must be numeric, factor, character, or logical.")
  }

  if(scale == "metric"){
    if(training_type != "numeric"){
      stop("'scale' = 'metric' requires numeric training data.")
    }
    return(as.vector(training_data))
  }

  if(training_type == "numeric"){
    message("Numeric values converted to characters for ", scale, " scale")
  }
  as.character(training_data)
}

#' Numerical-zero threshold for expected instability
#'
#' Expected instability is compared with the rounding error of the reference
#' data. The threshold is scale based:
#' `sqrt(D_exp) <= k * .Machine$double.eps * scale_ref`, where
#' `k = max(1, length(reference))` and `scale_ref` is the magnitude of the
#' reference values (metric), 1 (categorical) or the number of reference
#' observations (ordinal).
#'
#' @param D_exp Expected instability.
#' @param reference Reference values used to compute `D_exp`.
#' @param scale One of "metric", "ordinal" or "categorical".
#' @returns A list with `zero`, `threshold`, `scale_ref` and `k`.
#' @noRd
numerical_zero_threshold <- function(D_exp, reference, scale){
  k <- max(1, length(reference))
  scale_ref <- switch(
    scale,
    metric = max(abs(reference)),
    categorical = 1,
    ordinal = length(reference),
    stop("Unknown scale")
  )

  threshold <- k * .Machine$double.eps * scale_ref
  list(
    zero = sqrt(D_exp) <= threshold,
    threshold = threshold,
    scale_ref = scale_ref,
    k = k
  )
}

#' @noRd
calculate_object_stability <- function(D_i, D_exp, numerically_zero){
  stability <- rep(NA_real_, length(D_i))
  names(stability) <- names(D_i)

  for (i in seq_along(D_i)) {
    if (is.na(D_i[i])) {
      next
    }
    if (numerically_zero) {
      if (D_i[i] == 0) {
        stability[i] <- 1
      }
    } else {
      stability[i] <- 1 - D_i[i] / D_exp
    }
  }

  stability
}

#' @noRd
calculate_stability <- function(prediction_matrix, training_data, scale, num_levels, description, class_name){
  observed <- calculate_observed_instability(prediction_matrix, training_data, scale, num_levels)
  D_obs <- observed$observed_instability
  D_i_obs <- observed$instability_by_object
  D_exp <- calculate_expected_instability(training_data, scale, num_levels)

  if (!is.finite(D_exp)) {
    stop(
      "Expected instability is not finite. Please check the training data for non-finite values or a degenerate distribution.",
      call. = FALSE
    )
  }
  if (D_exp < 0) {
    stop("Expected instability must be non-negative.", call. = FALSE)
  }

  zero_info <- numerical_zero_threshold(D_exp, training_data, scale)
  object_stability <- calculate_object_stability(D_i_obs, D_exp, zero_info$zero)

  if (!is.finite(D_obs)) {
    warning("Observed instability could not be computed; prediction stability is NA.", call. = FALSE)
    stability <- NA_real_
  } else if (zero_info$zero) {
    if (D_obs == 0) {
      warning("Both expected and observed instability are numerically zero.\n",
              "Stability is set to 1 (perfect stability).\n",
              "This may indicate that the model collapsed to a single value")
      stability <- 1
    } else {
      warning("Expected instability is numerically zero but observed is not. Stability undefined (NA).")
      stability <- NA_real_
    }
  } else{
    stability <- 1 - D_obs / D_exp
  }

  output <- list(
    prediction_stability = stability,
    description = description,
    observed_instability = D_obs,
    expected_instability = D_exp,
    object_stability = object_stability
  )
  class(output) <- class_name
  output
}

#' @importFrom stats na.omit
#' @noRd
calculate_observed_instability <- function(prediction_matrix, training_data, scale, num_levels = NULL) {
  if(scale == "ordinal"){
    delta2 <- build_ordinal_dist_matrix(training_data, num_levels)
  }

  N <- nrow(prediction_matrix)
  D_i_obs <- numeric(N)
  n_unusable <- 0L

  for (i in 1:N) {
    preds_i <- stats::na.omit(prediction_matrix[i, ])
    R <- length(preds_i)

    if(R < 2){
      D_i_obs[i] <- NA_real_
      n_unusable <- n_unusable + 1L
      next
    }

    if(scale == "categorical") {
      D_i_obs[i] <- sum(outer(preds_i, preds_i, "!=")) / (R * (R - 1))
    }

    if(scale == "ordinal") {
      sum_d <- 0
      for(r in 1:(R-1)){
        for(s in (r + 1):R){
          sum_d <- sum_d + delta2[preds_i[r], preds_i[s]]
        }
      }
      D_i_obs[i] <- (2 / (R * (R - 1))) * sum_d
    }

    if(scale == "metric") {
      D_i_obs[i] <- stats::var(preds_i)
    }
  }

  if(n_unusable == N){
    stop(
      "All objects in 'prediction_matrix' have fewer than two non-missing predictions; prediction stability cannot be calculated.",
      call. = FALSE
    )
  }
  if(n_unusable > 0){
    warning(
      n_unusable, " of ", N,
      " objects were excluded from the stability calculation because they had fewer than two non-missing predictions.",
      call. = FALSE
    )
  }

  object_names <- rownames(prediction_matrix)
  if (is.null(object_names) || length(object_names) != N || any(!nzchar(object_names))) {
    object_names <- paste0("object_", seq_len(N))
  }
  names(D_i_obs) <- object_names

  D_obs <- mean(D_i_obs, na.rm = TRUE)
  list(
    observed_instability = D_obs,
    instability_by_object = D_i_obs
  )
}

#' @noRd
calculate_expected_instability <- function(x, scale, num_levels = NULL) {
  if (scale == "categorical") {
    P_c <- prop.table(table(x))
    return(1 - sum(P_c^2))
  }

  if (scale == "ordinal") {
    P_c <- as.numeric(prop.table(table(factor(x, levels = 1:num_levels))))
    delta2 <- build_ordinal_dist_matrix(x, num_levels)
    return(drop(t(P_c) %*% delta2 %*% P_c))
  }

  if (scale == "metric") {
    return(stats::var(x))
  }

  stop("Unknown scale")
}

#' @noRd
build_ordinal_dist_matrix <- function(x, num_levels){
  freqs <- as.numeric(table(factor(x, levels = 1:num_levels)))
  midpoints <- cumsum(freqs) - freqs / 2
  outer(midpoints, midpoints, function(a, b) (a - b)^2)
}


#' Validates the input arguments
#'
#' @param prediction_matrix Matrix or data.frame containing R predictions for N objects
#' @param training_data Either a vector or a matrix or a data.frame. Correct type for phi and psi functions is checked previously
#' @param scale The scale that should be used to calculate the stability. One of 'metric', 'ordinal' or 'categorical'.
#' @param ordinal_levels Vector containing the values of the ordinal variable in the correct order
#'
#' @return List containing the prediction_matrix, training_data, and optionally num_levels.
#' @importFrom stats na.omit
#' @noRd
check_input <- function(prediction_matrix, training_data, scale, ordinal_levels){
  if (scale != "ordinal" && !is.null(ordinal_levels)) {
    warning(
      "'ordinal_levels' is only used when 'scale' = 'ordinal'; it is ignored.",
      call. = FALSE
    )
  }

  if (scale == "ordinal") {
    if (is.null(ordinal_levels)) {
      stop(
        "'scale' = 'ordinal' requires setting 'ordinal_levels' to a vector containing the levels in the correct order.",
        call. = FALSE
      )
    }

    if (is.factor(ordinal_levels)) {
      ordinal_levels <- levels(ordinal_levels)
    }

    if (!is.atomic(ordinal_levels) || !is.null(dim(ordinal_levels))) {
      stop(
        "'ordinal_levels' must be a character, numeric or factor vector.",
        call. = FALSE
      )
    }

    ordinal_levels <- as.character(ordinal_levels)

    if (length(ordinal_levels) < 2L) {
      stop("'ordinal_levels' must contain at least two levels.", call. = FALSE)
    }
    if (anyNA(ordinal_levels)) {
      stop("'ordinal_levels' must not contain missing values.", call. = FALSE)
    }
    if (anyDuplicated(ordinal_levels)) {
      stop("'ordinal_levels' must not contain duplicate levels.", call. = FALSE)
    }
  }

  prediction_matrix_helper(prediction_matrix)
  prediction_matrix <- normalise_prediction_matrix(prediction_matrix, scale)

  if(is.matrix(training_data) || is.data.frame(training_data)){
    prediction_space_helper(training_data)
  }
  training_data <- normalise_training_data(training_data, scale)

  num_levels <- NULL

  if(scale == "categorical"){
    categories_in_training_data <- unique(training_data[!is.na(training_data)])
    prediction_values <- as.vector(prediction_matrix)
    prediction_values <- prediction_values[!is.na(prediction_values)]
    if (!all(prediction_values %in% categories_in_training_data)) {
      stop("Some prediction values do not occur in the training data.")
    }
  }
  if(scale == "ordinal"){
    values_in_prediction_matrix <- unique(as.vector(prediction_matrix))
    values_in_prediction_matrix <- values_in_prediction_matrix[!is.na(values_in_prediction_matrix)]
    values_in_training_data <- unique(training_data)

    if(!all(values_in_prediction_matrix %in% values_in_training_data)) {
      stop("Some prediction values do not occur in the training data.")
    }
    if(!all(values_in_training_data %in% ordinal_levels)){
      stop("Some values do not occur in 'ordinal_levels'.")
    }
    ordinal_levels <- as.character(ordinal_levels)
    num_levels <- length(ordinal_levels)

    training_data <- match(training_data, ordinal_levels)
    prediction_matrix <- matrix(
      match(as.vector(prediction_matrix), ordinal_levels),
      nrow = nrow(prediction_matrix),
      dimnames = dimnames(prediction_matrix)
    )
  }

  if(anyNA(training_data)) {
    countMissing <- sum(is.na(training_data))
    warning(paste0("Training data contains missing values (NAs).\n", countMissing, " out of ", length(training_data), " values are missing (",round(countMissing/length(training_data)*100,2),"% NAs)"))
    training_data <- na.omit(training_data)
  }
  if(length(training_data) < 2) {
    stop("The training data ('training_observations' or 'prediction_space') must contain at least two elements.")
  }
  return(list(
    prediction_matrix = prediction_matrix,
    training_data = training_data,
    num_levels = num_levels
  ))
}


#' Print a prediction stability result
#'
#' @param x A prediction stability result.
#' @param digits Number of significant digits used when printing the values.
#' @param ... Ignored.
#' @noRd
#' @export
print.prediction_stability <- function(x, digits = 5, ...) {
  cat("\n")
  cat(x$description, "\n")
  cat(rep("-", nchar(x$description)), "\n", sep = "")

  format_value <- function(value) trimws(formatC(value, digits = digits, format = "g"))

  cat("Prediction stability:", format_value(x$prediction_stability), "\n")
  cat("Observed instability:", format_value(x$observed_instability), "\n")
  cat("Expected instability:", format_value(x$expected_instability), "\n")

  cat("\n")
  invisible(x)
}