# Regenerate the example prediction matrices.
#
# Run from anywhere inside the package: Rscript data-raw/example_prediction_matrix.R
# Requires: ranger, usethis.
# Seeds are set below, but exact .rda bytes depend on R, ranger and RNG versions.
# See data-raw/README.md for details.

# Load the ranger package for random forest 
library(ranger)

# Load the data sets included in the package
load(usethis::proj_path("data", "genotype.rda"))
load(usethis::proj_path("data", "phenotype.rda"))
test_IDs <- genotype[201:250, 1]
training_IDs <- genotype[1:200, 1]
X_Test <- genotype[201:250, -1]
X_Training <- genotype[1:200, -1]
y_Training <- phenotype[1:200, 2]

# Create the data frames to save the results
D_preds_test <- data.frame(test_IDs)
D_preds_train <- data.frame(training_IDs)

# Set a seed for reproducibility
set.seed(123)
for(rep in 1:10){
  
  # Repeatedly fit the model to the training data 
  RFmodel <- ranger(x = X_Training, y = y_Training, verbose = FALSE)
  
  # Save the predictions for the test objects
  test_predictions <- predict(RFmodel, data = X_Test)$predictions
  D_preds_test <- cbind(D_preds_test, test_predictions)
  names(D_preds_test)[rep+1] <- paste0("predictions_", sprintf("%02d", rep))
  
  # Save the predictions for the training objects
  training_predictions <- RFmodel$predictions
  D_preds_train <- cbind(D_preds_train, training_predictions)
  names(D_preds_train)[rep+1] <- paste0("predictions_", sprintf("%02d", rep))
}

# Create the prediction matrices
example_prediction_matrix <- as.matrix(D_preds_test[, -1])
example_prediction_space <- as.matrix(D_preds_train[, -1])

# Finally, export the data
