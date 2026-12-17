#' APS: Analysing Prediction Stability of Non-Deterministic Prediction Models
#'
#' APS implements data-based (`phi`) and model-based (`psi`) prediction
#' stability for non-deterministic prediction models. Stability is defined as
#' one minus the ratio of observed to expected instability, where the expected
#' instability is derived from the training responses (`phi`) or from the
#' model's out-of-sample prediction space (`psi`).
#'
#' @details
#' The package supports metric, categorical and ordinal predictions. For
#' ordinal predictions, `ordinal_levels` defines the order of the levels. The
#' main functions are \code{\link{calculate_phi}()} and
#' \code{\link{calculate_psi}()}; their results have class
#' `prediction_stability` and a print method.
#'
#' @references
#' Lange, T. M., Schmitt, A. O., & Heinrich, F. A General Framework for
#' Stability Assessment of Non-Deterministic Prediction Models. Preprint.
#' \doi{10.21203/rs.3.rs-10317283/v1}
#'
#' @keywords internal
"_PACKAGE"
