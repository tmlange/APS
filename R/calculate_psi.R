#' @title Calculate the model-based prediction stability (psi)
#'
#' @description Calculate the model-based prediction stability (psi) for a non-deterministic prediction model
#'
#' @inheritParams scale_helper
#' @inheritParams shared_parameters
#' @param prediction_space A vector, matrix, or data frame containing
#'   out-of-sample predictions for the training data (e.g., from cross-validation or OOB). 
#'   
#' @return The function returns a list containing the calculated prediction stability, describing the derived measure (phi or psi), as well as the calculated observed and expected instability of the prediction model.
#'
#' @examples
#' # Load example data included in the package
#' data(example_prediction_matrix)
#' data(example_prediction_space)
#' 
#' # Calculate the model-based prediction stability (psi)
#' stability_results = calculate_psi(example_prediction_matrix, 
#'                                   example_prediction_space, scale = "metric")
#' 
#' # Print the results
#' stability_results
#' 
#' # Extract the prediction stability value
#' stability_results$prediction_stability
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
#'   training_IDs = genotype[1:200, 1]
#'   X_Test <- genotype[201:250, -1]
#'   X_Training <- genotype[1:200, -1]
#'   y_Training <- phenotype[1:200, 2]
#'   
#'   # Create the data frames to save the results
#'   D_preds_test <- data.frame(test_IDs)
#'   D_preds_train = data.frame(training_IDs)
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
#'     names(D_preds_test)[rep+1] = paste0("predictions_", sprintf("%02d", rep))
#'   
#'     # Save the OOB predictions from random forest
#'     training_predictions <- RFmodel$predictions
#'     D_preds_train <- cbind(D_preds_train, training_predictions)
#'     names(D_preds_train)[rep+1] = paste0("predictions_", sprintf("%02d", rep))
#'   }
#' 
#'   # Create the prediction matrices
#'   prediction_matrix <- as.matrix(D_preds_test[, -1])
#'   prediction_space <- as.matrix(D_preds_train[, -1])
#' 
#'   # Run the calculate_psi function and store the results
#'   stability_results = calculate_psi(prediction_matrix, 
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
#' @usage calculate_psi(prediction_matrix, prediction_space, scale, ordinal_levels = NULL)
#'
#' @export
calculate_psi = function(prediction_matrix, prediction_space, scale, ordinal_levels=NULL){

  if(is.null(prediction_space) || (!is.vector(prediction_space) && !is.matrix(prediction_space) && !is.data.frame(prediction_space))){
    stop("A 'prediction_space' vector, matrix, or data.frame must be provided.")
  }

  scale = scale_helper(scale)

  input_list = check_input(prediction_matrix, prediction_space, scale, ordinal_levels)

  calculate_stability(
    prediction_matrix = input_list$prediction_matrix,
    training_data = input_list$training_data,
    scale = scale,
    num_levels = input_list$num_levels,
    description = "Model-based prediction stability (psi)",
    class_name = "prediction_stability"
  )
}
