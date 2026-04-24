#' @param prediction_matrix A matrix or data frame containing repeated predictions for the objects in the test data set. Rows correspond to objects (e.g., samples or individuals), columns correspond to predictions for same set of objects in repetitions of the model training and the prediction process using the same non-deterministic prediction model.
#' @param ordinal_levels If an ordinal scale is used, the levels of the ordinal variable need to be given as a vector in the correct order
#' @name shared_parameters
NULL

#' @param scale A value specifying the measurement scale of the predictions. Allowed values are "metric", "ordinal", and "categorical".
scale_helper = function(scale = c("metric", "ordinal", "categorical")){
  return(match.arg(scale))
}

#' Returns the type of the vector
#'
#' @param x Vector
#' @returns String specifying the type of the vector
#' @noRd
get_vector_type = function(x){
  if(is.ordered(x)) return("ordered")
  if(is.factor(x)) return("factor")
  if(is.numeric(x)) return("numeric")
  if(is.character(x)) return("character")
  if(is.logical(x)) return("logical")
  return("unknown")
}

#' Verifies that prediction_matrix has the correct type and performs basic checks on its structure
#'
#' @param prediction_matrix Matrix or data.frame containing R predictions for N objects
#' @returns The type of values in the prediction_matrix
#' @noRd
prediction_matrix_helper = function(prediction_matrix){
  if(is.null(prediction_matrix)){
    stop("'prediction_matrix' must be provided.")
  }

  if(!is.matrix(prediction_matrix) && !is.data.frame(prediction_matrix)){
    stop("'prediction_matrix' must be either a matrix or a data.frame.")
  }

  if(is.data.frame(prediction_matrix)){
    col_classes = vapply(prediction_matrix, get_vector_type, character(1))
    if(length(unique(col_classes)) > 1) {
      stop("All prediction repetitions (columns) must have the same data type.")
    }
    if(any(col_classes == "unknown")){
      stop("All values in 'prediction_matrix' must be numeric, factor, character, or logical.")
    }
    variable_type = col_classes[1]
  } else{
    variable_type = get_vector_type(prediction_matrix[,1])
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
    countMissing = sum(is.na(prediction_matrix))
    warning(paste0("'prediction_matrix' contains missing values (NAs).\n", countMissing, " out of ", length(prediction_matrix), " values are missing (",round(countMissing/length(prediction_matrix)*100,2),"% NAs)"))
  }

  row_unique = apply(prediction_matrix, 1, function(x) length(unique(na.omit(x))))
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
prediction_space_helper = function(prediction_space){

  if(is.data.frame(prediction_space) | is.matrix(prediction_space)){
    col_unique = apply(prediction_space, 2, function(x) length(unique(na.omit(x))))
    if(length(unique(col_unique)) == 1 &&
       all(apply(prediction_space, 1, function(x) length(unique(na.omit(x)))) == 1)){
      warning("Predictions appear identical across repetitions. Model may not be non-deterministic.")
    }
  }
  
  if(is.data.frame(prediction_space)){
    col_classes = vapply(prediction_space, get_vector_type, character(1))
    if(length(unique(col_classes)) > 1) {
      stop("All prediction repetitions (columns) must have the same data type.")
    }
    if(any(col_classes == "unknown")){
      stop("All values in 'prediction_space' must be numeric, factor, character, or logical.")
    }
    variable_type = col_classes[1]
  } else{
    variable_type = get_vector_type(prediction_space[,1])
    if(variable_type == "unknown"){
      stop("All values in 'prediction_space' must be numeric, factor, character, or logical.")
    }
  }
  
  return(variable_type)
}

#' @noRd
calculate_stability = function(prediction_matrix, training_data, scale, num_levels, description, class_name){
  D_obs = calculate_observed_instability(prediction_matrix, training_data, scale, num_levels)
  D_exp = calculate_expected_instability(training_data, scale, num_levels)

  if (D_exp == 0) {
    if (D_obs == 0) {
      warning("Both expected and observed instability are zero.\n",
              "Stability is set to 1 (perfect stability).\n",
              "This may indicate that the model collapsed to a single value")
      stability = 1
    } else {
      warning("Expected instability is zero but observed is not. Stability undefined.")
      stability = NA
    }
  } else{
    stability = 1 - D_obs / D_exp
  }

  output = list(
    prediction_stability = stability,
    description = description,
    observed_instability = D_obs,
    expected_instability = D_exp)
  class(output) = class_name
  return(output)
}

#' @importFrom stats na.omit
#' @noRd
calculate_observed_instability = function(prediction_matrix, training_data, scale, num_levels = NULL) {
  if(scale == "ordinal"){
    delta2 = build_ordinal_dist_matrix(training_data, num_levels)
  }

  N = nrow(prediction_matrix)
  D_i_obs = numeric(N)

  for (i in 1:N) {
    preds_i = stats::na.omit(prediction_matrix[i, ])
    R = length(preds_i)

    if(R < 2){
      D_i_obs[i] = NA
      warning(paste0("Row ", i, " is excluded from stability calculation as it has less than two non-missing values"))
      next
    }

    if(scale == "categorical") {
      D_i_obs[i] = sum(outer(preds_i, preds_i, "!=")) / (R * (R - 1))
    }

    if(scale == "ordinal") {
      sum_d = 0
      for(r in 1:(R-1)){
        for(s in (r + 1):R){
          sum_d = sum_d + delta2[preds_i[r], preds_i[s]]
        }
      }
      D_i_obs[i] = (2 / (R * (R - 1))) * sum_d
    }

    if(scale == "metric") {
      D_i_obs[i] = stats::var(preds_i)
    }
  }

  D_obs = mean(D_i_obs, na.rm = TRUE)
  return(D_obs)
}

#' @noRd
calculate_expected_instability = function(x, scale, num_levels = NULL) {
  if (scale == "categorical") {
    P_c <- prop.table(table(x))
    return(1 - sum(P_c^2))
  }

  if (scale == "ordinal") {
    P_c <- as.numeric(prop.table(table(factor(x, levels = 1:num_levels))))
    delta2 = build_ordinal_dist_matrix(x, num_levels)
    D_exp = 0
    for(c in 1:length(P_c)){
      for(cp in 1:length(P_c)){
        D_exp = D_exp + delta2[c, cp] * P_c[c] * P_c[cp]
      }
    }
    return(D_exp)
  }

  if (scale == "metric") {
    return(stats::var(x))
  }

  stop("Unknown scale")
}

#' @noRd
build_ordinal_dist_matrix = function(x, num_levels){
  freqs = table(factor(x, levels = 1:num_levels))
  K = length(freqs)
  delta2 = matrix(0, K, K)

  for (k in 2:K) {
    for (c in 1:(k - 1)) {
      d = freqs[c] / 2
      if(k > c +1){
        for(g in (c+1):(k-1)){
          d = d+freqs[g]
        }
      }
      d = d + freqs[k] / 2
      d = d^2

      delta2[c,k] = d
      delta2[k,c] = d
    }
  }
  return(delta2)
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
check_input = function(prediction_matrix, training_data, scale, ordinal_levels){
  # If scale is ordinal the ordinal_levels need to be provided
  if(scale == "ordinal" && (is.null(ordinal_levels) || !is.vector(ordinal_levels))){
    stop("'scale' = 'ordinal' requires setting 'ordinal_levels' to a vector containing the factor levels in the correct order")
  }

  prediction_matrix_type = prediction_matrix_helper(prediction_matrix)

  if(is.matrix(training_data) || is.data.frame(training_data)){
    training_data_type = prediction_space_helper(training_data)
  } else{
    training_data_type = get_vector_type(training_data)
  }

  if(prediction_matrix_type != training_data_type){
    stop(paste0("Type mismatch between the prediction matrix and the training data\nprediction_matrix is ", prediction_matrix_type,"\ntraining data is ", training_data_type))
  }

  num_levels = NULL

  if(scale == "metric"){
    if(prediction_matrix_type != "numeric"){
      stop(paste0("'scale' = 'metric' doesn't match the data type which is '", prediction_matrix_type,"'"))
    }
    training_data = as.vector(as.matrix(training_data))
  }
  if(scale == "categorical"){
    if(prediction_matrix_type == "logical" || prediction_matrix_type == "numeric"){
      if(prediction_matrix_type == "numeric") message("Numeric values converted to characters for categorical scale")
      if(is.data.frame(prediction_matrix)){
        prediction_matrix = apply(prediction_matrix, 2, as.character)
      } else{
        storage.mode(prediction_matrix) = "character"
      }
    } else{
      prediction_matrix = as.matrix(prediction_matrix)
    }
    training_data = as.character(as.matrix(training_data))
    categories_in_training_data = unique(training_data)
    if (!all(prediction_matrix %in% categories_in_training_data)) {
      stop("Some prediction values do not occur in the training data.")
    }
  }
  if(scale == "ordinal"){
    if(prediction_matrix_type == "logical" || prediction_matrix_type == "numeric"){
      if(is.data.frame(prediction_matrix)){
        prediction_matrix = apply(prediction_matrix, 2, as.character)
      } else{
        storage.mode(prediction_matrix) = "character"
      }
    } else{
      prediction_matrix = as.matrix(prediction_matrix)
    }

    values_in_prediction_matrix = unique(as.character(prediction_matrix))
    training_data = as.character(as.matrix(training_data))
    values_in_training_data = unique(training_data)

    if(!all(values_in_prediction_matrix %in% values_in_training_data)) {
      stop("Some prediction values do not occur in the training data.")
    }
    if(!all(values_in_training_data %in% ordinal_levels)){
      stop("Some values do not occur in 'ordinal_levels'.")
    }
    ordinal_levels = as.character(ordinal_levels)
    num_levels = length(ordinal_levels)

    training_data = match(training_data, ordinal_levels)
    prediction_matrix = matrix(match(prediction_matrix, ordinal_levels), nrow = nrow(prediction_matrix))
  }

  if(anyNA(training_data)) {
    countMissing = sum(is.na(training_data))
    warning(paste0("Training data contains missing values (NAs).\n", countMissing, " out of ", length(training_data), " values are missing (",round(countMissing/length(training_data)*100,2),"% NAs)"))
    training_data = na.omit(training_data)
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


#' @export
print.prediction_stability <- function(x, ...) {
  cat("\n")
  cat(x$description, "\n")
  cat(rep("-", nchar(x$description)), "\n", sep = "")
  
  cat("Prediction stability:", formatC(x$prediction_stability, digits = 5), "\n")
  cat("Observed instability:", formatC(x$observed_instability, digits = 5), "\n")
  cat("Expected instability:", formatC(x$expected_instability, digits = 5), "\n")
  
  cat("\n")
  invisible(x)
}