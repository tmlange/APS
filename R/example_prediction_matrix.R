#' Example prediction matrices for non-deterministic models
#'
#' Precomputed prediction matrices generated from repeated predictions
#' of a non-deterministic model (random forest) applied to the
#' \code{genotype} and \code{phenotype} data sets included in the package.
#'
#' @aliases example_prediction_space
#' 
#' @details
#' - \code{example_prediction_matrix}: Predictions for test objects.
#'   The matrix has 50 rows (one per test object) and 10 columns
#'   (one per repeated prediction).
#' - \code{example_prediction_space}: Predictions for training objects.
#'   The matrix has 200 rows (one per training object) and 10 columns
#'   (one per repeated prediction). 
#'
#' @format
#' \describe{
#'   \item{example_prediction_matrix}{A numeric matrix with 50 rows and 10 columns.}
#'   \item{example_prediction_space}{A numeric matrix with 200 rows and 10 columns.}
#' }
#'
#' @source Created from the \code{genotype} and \code{phenotype} data sets
#'   included in the package, using repeated random forest predictions
#'   (10 repetitions, seed set to 123 for reproducibility).
#'
#' @usage
#' example_prediction_matrix
#' example_prediction_space
"example_prediction_matrix"
"example_prediction_space"