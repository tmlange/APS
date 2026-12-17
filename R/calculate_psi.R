#' @title Calculate the model-based prediction stability (psi)
#'
#' @description Calculate the model-based prediction stability (psi) for a non-deterministic prediction model
#'
#' @param prediction_matrix A matrix or data frame containing repeated predictions for the objects in the test data set. Rows correspond to objects (e.g., samples or individuals), columns correspond to predictions for same set of objects in repetitions of the model training and the prediction process using the same non-deterministic prediction model. Missing predictions (\code{NA}) are ignored within each object.
#' @param prediction_space A vector, matrix, or data frame containing out-of-sample predictions for the training data (e.g., from cross-validation or OOB). In-sample predictions are optimistically biased.
#' @param scale Measurement scale of the predictions: \code{"metric"} for numeric predictions, \code{"categorical"} for unordered labels, or \code{"ordinal"} for ordered labels (requires \code{ordinal_levels}). Must be exactly one of these values.
#' @param ordinal_levels For \code{scale = "ordinal"}, a vector containing all levels in the correct order. Character, numeric and factor vectors are accepted; for factors the declared levels are used. Levels must be unique, non-missing, and at least two in number. This order defines the ordinal scale; factor levels of the data do not override it.
#'
#' @details
#' Prediction stability is defined as
#' \code{1 - observed_instability / expected_instability}.
#'
#' The observed instability is the mean over objects of the pairwise
#' disagreement between repeated predictions. For each object the disagreement
#' is averaged over all pairs of repetitions. Objects with fewer than two
#' non-missing predictions are excluded. The expected instability is the
#' disagreement expected under a reference distribution. For \code{psi} the
#' reference distribution is given by the predictions in
#' \code{prediction_space}.
#'
#' The disagreement function depends on \code{scale}:
#' \itemize{
#'   \item \code{"metric"}: the variance of the repeated predictions.
#'   \item \code{"categorical"}: the probability that two distinct repeated
#'     predictions differ, an unbiased estimator of the Gini impurity.
#'   \item \code{"ordinal"}: the squared ordinal distance between predictions,
#'     weighted by the frequencies in the reference distribution. The order is
#'     defined by \code{ordinal_levels}.
#' }
#'
#' Stability is at most 1. A value of 1 indicates perfectly stable predictions,
#' 0 indicates instability equal to that of the reference distribution, and
#' negative values indicate more instability than the reference. \code{NA}
#' indicates that stability is undefined.
#'
#' Missing predictions (\code{NA}) in \code{prediction_matrix} are ignored
#' within each object. If objects are excluded, one warning reports how many.
#' An error is raised if no object is usable. Numeric \code{Inf}, \code{-Inf}
#' and \code{NaN} in \code{prediction_matrix} are rejected.
#'
#' If the expected instability is zero or numerically indistinguishable from
#' zero, stability is set to 1 when the observed instability is also zero, and
#' to \code{NA} otherwise. Both cases produce a warning.
#'
#' @return A list of class \code{prediction_stability} with elements:
#' \describe{
#'   \item{\code{prediction_stability}}{Aggregate stability over all usable objects.}
#'   \item{\code{description}}{Description of the measure.}
#'   \item{\code{observed_instability}}{Aggregate observed instability.}
#'   \item{\code{expected_instability}}{Expected instability under the reference distribution.}
#'   \item{\code{object_stability}}{Named numeric vector with one stability value per row of \code{prediction_matrix}. Names are taken from the row names, or are \code{object_1}, \code{object_2}, ... when row names are absent. Excluded objects are \code{NA}; a non-excluded object is also \code{NA} when its stability is undefined. In degenerate zero-expected-instability cases, the aggregate is not necessarily the mean of these values.}
#' }
#'
#' @examples
#' # Load example data included in the package
#' data(example_prediction_matrix)
#' data(example_prediction_space)
#' 
#' # Calculate the model-based prediction stability (psi)
#' stability_results <- calculate_psi(example_prediction_matrix, 
#'                                   example_prediction_space, scale = "metric")
#' 
#' # Print the results
#' stability_results
#' 
#' # Extract the prediction stability value
#' stability_results$prediction_stability
#'
#' # Categorical predictions
#' prediction_matrix_cat <- rbind(
#'   c("A", "A", "A", "B", "A"),
#'   c("B", "B", "A", "B", "B")
#' )
#' prediction_space_cat <- rbind(
#'   c("A", "B", "A", "B"),
#'   c("B", "A", "B", "A")
#' )
#' calculate_psi(
#'   prediction_matrix_cat, prediction_space_cat,
#'   scale = "categorical"
#' )
#'
#' # Ordinal predictions: ordinal_levels defines the order
#' prediction_matrix_ord <- matrix(
#'   c("low", "mid", "high", "low", "mid", "high",
#'     "mid", "low", "high", "mid", "low", "high"),
#'   nrow = 2
#' )
#' prediction_space_ord <- rbind(
#'   c("low", "mid", "high", "low", "mid"),
#'   c("mid", "high", "low", "mid", "high"),
#'   c("high", "low", "mid", "high", "low")
#' )
#' calculate_psi(
#'   prediction_matrix_ord, prediction_space_ord,
#'   scale = "ordinal",
#'   ordinal_levels = c("low", "mid", "high")
#' )
#'
#' \donttest{
#' # Constructing a prediction matrix and training prediction matrix using random forest as example
#' 
#' if(requireNamespace("ranger", quietly = TRUE)){
#'   
#'   # Load the ranger package for random forest 
#'   library(ranger)
#'   
#'   # Load the data sets included in the package
#'   data(genotype)
#'   data(phenotype)
#'   test_IDs <- genotype[201:250, 1]
#'   training_IDs <- genotype[1:200, 1]
#'   X_Test <- genotype[201:250, -1]
#'   X_Training <- genotype[1:200, -1]
#'   y_Training <- phenotype[1:200, 2]
#'   
#'   # Create the data frames to save the results
#'   D_preds_test <- data.frame(test_IDs)
#'   D_preds_train <- data.frame(training_IDs)
#'   
#'   # Set a seed for reproducibility
#'   set.seed(123)
#'   for(rep in 1:10){
#'   
#'     # Repeatedly fit the model to the training data 
#'     RFmodel <- ranger(x = X_Training, y = y_Training, verbose = FALSE)
#'     
#'     # Save the predictions for the test objects
#'     test_predictions <- predict(RFmodel, data = X_Test)$predictions
#'     D_preds_test <- cbind(D_preds_test, test_predictions)
#'     names(D_preds_test)[rep+1] <- paste0("predictions_", sprintf("%02d", rep))
#'   
#'     # Save the OOB predictions from random forest
#'     training_predictions <- RFmodel$predictions
#'     D_preds_train <- cbind(D_preds_train, training_predictions)
#'     names(D_preds_train)[rep+1] <- paste0("predictions_", sprintf("%02d", rep))
#'   }
#' 
#'   # Create the prediction matrices
#'   prediction_matrix <- as.matrix(D_preds_test[, -1])
#'   prediction_space <- as.matrix(D_preds_train[, -1])
#' 
#'   # Run the calculate_psi function and store the results
#'   stability_results <- calculate_psi(prediction_matrix, 
#'                                     prediction_space, scale = "metric")
#'   
#'   # Print the results
#'   stability_results
#' 
#'   # Extract the prediction stability value
#'   stability_results$prediction_stability
#'   }
#' }
#' 
#' @export
calculate_psi <- function(prediction_matrix, prediction_space, scale, ordinal_levels=NULL){

  if (missing(scale)) {
    stop(
      "'scale' must be provided and be exactly one of \"metric\", \"ordinal\" or \"categorical\".",
      call. = FALSE
    )
  }

  if(is.null(prediction_space) ||
     ((!is.atomic(prediction_space) || !is.null(dim(prediction_space))) &&
       !is.matrix(prediction_space) && !is.data.frame(prediction_space))){
    stop("A 'prediction_space' vector, matrix, or data.frame must be provided.")
  }

  scale <- scale_helper(scale)

  input_list <- check_input(prediction_matrix, prediction_space, scale, ordinal_levels)

  calculate_stability(
    prediction_matrix = input_list$prediction_matrix,
    training_data = input_list$training_data,
    scale = scale,
    num_levels = input_list$num_levels,
    description = "Model-based prediction stability (psi)",
    class_name = "prediction_stability"
  )
}
