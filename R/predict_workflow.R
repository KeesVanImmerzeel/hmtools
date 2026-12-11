#==============================================================================
# Prediction workflow utilities
#------------------------------------------------------------------------------
# Shared helpers for all prediction methods in hmtools.
#
# Each prediction method lives in its own file:
#   predict_rf.R         — Random Forest  (ranger)
#   predict_svm.R        — SVM            (e1071)       [future]
#   predict_xgb.R        — XGBoost        (xgboost)     [future]
#
# This file contains:
#   - hm_predict_prepare()  : shared data preparation
#   - hm_predict_accuracy() : shared accuracy assessment (confusion matrix)
#   - hm_predict_raster()   : write any integer prediction vector to a raster
#
#==============================================================================


#' Prepare modelling data from an hm object
#'
#' Shared helper used by all prediction methods. Extracts a clean
#' \code{data.frame} with complete cases for the target and predictors.
#'
#' @param hm         Object of class \code{hm}.
#' @param target     Name of the target layer.
#' @param predictors Character vector of predictor layer names.
#'
#' @return A list with:
#'   \describe{
#'     \item{\code{data}}{Complete-case data.frame ready for modelling.}
#'     \item{\code{cell_ids}}{CellIDs of the rows retained.}
#'     \item{\code{target}}{Name of the target column.}
#'     \item{\code{predictors}}{Names of predictor columns.}
#'   }
#'
#' @export
hm_predict_prepare <- function(
    hm,
    target,
    predictors
) {

  stopifnot(inherits(hm, "hm"))

  df <- hm_to_dataframe(
    hm,
    remove_na  = TRUE,
    include_xy = TRUE
  )

  # Validate columns
  missing <- setdiff(c(target, predictors), names(df))
  if (length(missing) > 0) {
    stop(sprintf(
      "Variable(s) not found in hm object: %s",
      paste(missing, collapse = ", ")
    ))
  }

  keep_cols   <- c("CellID", target, predictors)
  df_model    <- df[, keep_cols, drop = FALSE]
  complete    <- stats::complete.cases(df_model)
  df_model    <- df_model[complete, , drop = FALSE]

  list(
    data       = df_model[, c(target, predictors), drop = FALSE],
    cell_ids   = df_model$CellID,
    target     = target,
    predictors = predictors
  )

}


#' Write a prediction vector to a raster
#'
#' Generic helper that places a vector of predicted integer codes into a
#' \code{SpatRaster} aligned with the hm object.
#'
#' @param hm       Object of class \code{hm}.
#' @param preds    Integer vector of predicted class codes.
#' @param cell_ids Integer vector of CellIDs corresponding to \code{preds}.
#' @param name     Name for the raster layer. Default \code{"Predicted"}.
#'
#' @return A \code{SpatRaster}.
#'
#' @export
hm_predict_to_raster <- function(
    hm,
    preds,
    cell_ids,
    name = "Predicted"
) {

  template <- hm_get_layer(
    hm,
    names(hm_as_raster(hm))[1]
  )

  out_values <- rep(NA_integer_, terra::ncell(template))
  out_values[cell_ids] <- as.integer(preds)

  terra::values(template) <- out_values
  names(template)         <- name

  template

}


#' Compute prediction accuracy
#'
#' Compares predicted class codes to observed class codes and returns
#' overall accuracy and a confusion matrix.
#'
#' @param observed  Integer or factor vector of observed classes.
#' @param predicted Integer or factor vector of predicted classes.
#'
#' @return A list with \code{accuracy} (numeric 0-1) and \code{confusion}
#'   (table).
#'
#' @export
hm_predict_accuracy <- function(
    observed,
    predicted
) {

  confusion <- table(
    Observed  = observed,
    Predicted = predicted
  )

  accuracy <- sum(diag(confusion)) / sum(confusion)

  list(
    accuracy  = accuracy,
    confusion = confusion
  )

}
