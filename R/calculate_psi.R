#' @title Calculate the model-based prediction stability (psi)
#'
#' @description Calculate the model-based prediction stability (psi) for a non-deterministic prediction model
#'
#' @inheritParams scale_helper
#' @inheritParams shared_parameters
#' @param training_prediction_matrix A matrix or data frame containing repeated predictions for the objects in the training data set. Rows correspond to objects (e.g., samples or individuals), columns correspond to predictions for same set of objects in repetitions of the model training and the prediction process using the same non-deterministic prediction model.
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
#' training_IDs = genotype[1:200, 1]
#' X_Training = genotype[1:200, -1]
#' y_Training = phenotype[1:200, 2]
#'
#' # create a prediction matrix from repeated predictions of the test data
#' # also create a training prediction matrix from repeated predictions of the training data
#' D_preds_test = data.frame(test_IDs)
#' D_preds_train = data.frame(training_IDs)
#' for(rep in 1:10){    # Repeat the prediction process any number of times (ten are recommended)
#'   RFmodel = ranger(x = X_Training, y = y_Training,
#'                     verbose = FALSE)
#'   test_predictions = predict(RFmodel, data = X_Test)$predictions
#'   D_preds_test = cbind(D_preds_test, test_predictions)
#'   training_predictions = predict(RFmodel, data = X_Training)$predictions
#'   D_preds_train = cbind(D_preds_train, training_predictions)
#' }
#' prediction_matrix = D_preds_test[,-1]
#' prediction_matrix = as.matrix(prediction_matrix)
#' training_prediction_matrix = D_preds_train[,-1]
#' training_prediction_matrix = as.matrix(training_prediction_matrix)
#'
#' # use the calculate_phi function to calculate the data-based prediction stability
#' prediction_stability = calculate_psi(prediction_matrix, training_prediction_matrix, scale="metric")
#' }
#' 
#' @usage calculate_psi(prediction_matrix, training_prediction_matrix, scale, ordinal_levels = NULL)
#'
#' @export
calculate_psi = function(prediction_matrix, training_prediction_matrix, scale, ordinal_levels=NULL){

  if(is.null(training_prediction_matrix) || (!is.matrix(training_prediction_matrix) && !is.data.frame(training_prediction_matrix))){
    stop("A 'training_prediction_matrix' matrix or data.frame must be provided.")
  }

  scale = scale_helper(scale)

  input_list = check_input(prediction_matrix, training_prediction_matrix, scale, ordinal_levels)

  calculate_stability(
    prediction_matrix = input_list$prediction_matrix,
    training_data = input_list$training_data,
    scale = scale,
    num_levels = input_list$num_levels,
    description = "Model-based prediction stability (psi)",
    class_name = "prediction_stability_psi"
  )
}
