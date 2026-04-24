#' @title Calculate the data-based prediction stability (phi)
#'
#' @description Calculate the data-based prediction stability (phi) for a non-deterministic prediction model
#'
#' @inheritParams scale_helper
#' @inheritParams shared_parameters
#' @param training_observations A vector with the observations in the training data set used to train the prediction model.
#'
#' @return The function returns a list containing the calculated prediction stability, describing the derived measure (phi), as well as the calculated observed and expected instability of the prediction model.
#'
#' @examples
#' # Load example data included in the package
#' data(example_prediction_matrix)
#' data(phenotype)
#' y_Training <- phenotype[1:200, 2]
#' 
#' # Calculate the data-based prediction stability (phi)
#' stability_results = calculate_phi(example_prediction_matrix, y_Training, scale = "metric")
#' 
#' # Print the results
#' stability_results
#' 
#' # Extract the prediction stability value
#' stability_results$prediction_stability
#'
#' \donttest{
#' # Example: Constructing a prediction matrix using using random forest as example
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
#'   X_Test <- genotype[201:250, -1]
#'   X_Training <- genotype[1:200, -1]
#'   y_Training <- phenotype[1:200, 2]
#' 
#'   # Create a data frame to save the results
#'   D_preds_test <- data.frame(test_IDs)
#' 
#'   # Set a seed for reproducibility
#'   set.seed(123)
#'   for(rep in 1:10){
#'     
#'     # Repeatedly fit the model to the training data 
#'     RFmodel <- ranger(x = X_Training, y = y_Training, verbose = FALSE)
#'     
#'     # Predict the response of the test objects
#'     test_predictions <- predict(RFmodel, data = X_Test)$predictions
#'     
#'     # Save the predictions for the test objects
#'     D_preds_test <- cbind(D_preds_test, test_predictions)
#'     names(D_preds_test)[rep+1] = paste0("predictions_", sprintf("%02d", rep))
#'   }
#' 
#'   # Create the prediction matrix
#'   prediction_matrix <- as.matrix(D_preds_test[, -1])
#'   
#'   # Run the calculate_phi function and store the results
#'   stability_results = calculate_phi(prediction_matrix, y_Training, scale = "metric")
#' 
#'   # Print the results
#'   stability_results
#' 
#'   # Extract the prediction stability value
#'   stability_results$prediction_stability
#'   }
#' }
#'
#' @usage calculate_phi(prediction_matrix, training_observations, scale, ordinal_levels = NULL)
#'
#' @export
calculate_phi = function(prediction_matrix, training_observations, scale, ordinal_levels=NULL){
  
  if(is.null(training_observations)){
    stop("A 'training_observations' vector must be provided.")
  }
  
  scale = scale_helper(scale)
  
  input_list = check_input(prediction_matrix, training_observations, scale, ordinal_levels)
  
  calculate_stability(
    prediction_matrix = input_list$prediction_matrix,
    training_data = input_list$training_data,
    scale = scale,
    num_levels = input_list$num_levels,
    description = "Data-based prediction stability (phi)",
    class_name = "prediction_stability"
  )
}
