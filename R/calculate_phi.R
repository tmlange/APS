#' @title Calculate the data-based prediction stability (phi)
#'
#' @description Calculate the data-based prediction stability (phi) for a non-deterministic prediction model
#'
#' @inheritParams scale_helper
#' @inheritParams shared_parameters
#' @param training_observations A vector with the observations in the training data set used to train the prediction model.
#'
#' @return The function returns a list containing the calculated prediction stability, describing the derived measure (phi or psi), as well as the calculated observed and expected instability of the prediction model.
#'
#' @examples
#' \dontrun{
#' # load the ranger package to use random forest as an example of a non-deterministic prediction model
#' library(ranger)
#'
#' # create example data from the MaizeBreedingTrial data set
#' test_IDs = genotype[201:250, 1]
#' X_Test = genotype[201:250, -1]
#' X_Training = genotype[1:200, -1]
#' y_Training = phenotype[1:200, 3]
#'
#' # create a prediction matrix from repeated predictions of the test data
#' D_preds_test = data.frame(test_IDs)
#' for(rep in 1:10){    # Repeat the prediction process any number of times (ten are recommended)
#'   RFmodel = ranger(x = X_Training, y = y_Training,
#'                     verbose = FALSE)
#'   test_predictions = predict(RFmodel, data = X_Test)$predictions
#'   D_preds_test = cbind(D_preds_test, test_predictions)
#' }
#' prediction_matrix = as.matrix(D_preds_test[,-1])
#'
#' # use the calculate_phi function to calculate the data-based prediction stability
#' prediction_stability = calculate_phi(prediction_matrix, y_Training, scale="categorical")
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
    class_name = "prediction_stability_phi"
  )
}
