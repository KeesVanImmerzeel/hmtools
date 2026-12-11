#==============================================================================
# Random Forest prediction for categorical map units
#------------------------------------------------------------------------------
# Predicts a categorical target variable from predictor layers stored in
# an hm object using the Random Forest algorithm (ranger package).
#
# Workflow:
#   1. hm_rf()              - train a Random Forest model
#   2. hm_rf_raster()       - apply the model to produce a prediction raster
#   3. hm_rf_importance()   - extract variable importance scores
#   4. hm_rf_plot_importance() - plot variable importance
#   5. hm_rf_predict()      - high-level wrapper: trains + predicts in one call
#
# Returns an object of class hm_rf_result.
#
# EXAMPLE
#
#   result <- hm_rf_predict(
#     hm,
#     target     = "Habitattype_ID",
#     predictors = c("Bodem_ID", "Landgebruik_ID", "AHN", "Slope"),
#     num_trees  = 500
#   )
#
#   terra::plot(result$raster)
#   print(result)
#   hm_rf_plot_importance(result)
#
#==============================================================================


#==============================================================================
# Train a Random Forest model
#------------------------------------------------------------------------------
#' Train a Random Forest model on an hm object
#'
#' Extracts pixel data from the hm object and trains a Random Forest
#' classifier using the \pkg{ranger} package.
#'
#' @param hm        Object of class \code{hm}.
#' @param target    Name of the layer to predict (categorical, stored as
#'                  integer ID, e.g. \code{"Habitattype_ID"}).
#' @param predictors Character vector of predictor layer names.
#'   If \code{NULL} all layers except \code{target} and helper layers
#'   are used.
#' @param num_trees Number of trees (default \code{500}).
#' @param importance Variable importance mode: \code{"impurity"} (Gini,
#'   fast) or \code{"permutation"} (more reliable, slower). Default
#'   \code{"impurity"}.
#' @param seed      Random seed for reproducibility. Default \code{42}.
#'
#' @return A trained \code{ranger} model object with attributes
#'   \code{hm_predictors} and \code{hm_cat_predictors} storing the
#'   predictor names and categorical predictor names respectively.
#'
#' @export
hm_rf <- function(
    hm,
    target,
    predictors = NULL,
    num_trees  = 500,
    importance = "impurity",
    seed       = 42
) {

  stopifnot(inherits(hm, "hm"))

  #----------------------------------------------------------------------------
  # Build training data frame
  #----------------------------------------------------------------------------
  df <- hm_to_dataframe(
    hm,
    remove_na  = TRUE,
    include_xy = FALSE
  )

  #----------------------------------------------------------------------------
  # Resolve predictors
  #----------------------------------------------------------------------------
  helper_cols <- c("X", "Y", "CellID")

  if (is.null(predictors)) {
    predictors <- setdiff(
      names(df),
      c(target, helper_cols)
    )
  }

  # Validate
  missing <- setdiff(c(target, predictors), names(df))
  if (length(missing) > 0) {
    stop(sprintf(
      "Variable(s) not found in hm object: %s",
      paste(missing, collapse = ", ")
    ))
  }

  #----------------------------------------------------------------------------
  # Prepare modelling data
  #----------------------------------------------------------------------------
  model_df <- df[, c(target, predictors), drop = FALSE]
  model_df  <- model_df[stats::complete.cases(model_df), , drop = FALSE]

  # Target must be a factor for classification
  model_df[[target]] <- as.factor(model_df[[target]])

  # Identify categorical predictors using layer_info and convert to factor
  cat_layers <- hm$layer_info$name[hm$layer_info$type == "categorical"]
  cat_preds  <- intersect(predictors, cat_layers)       # ← store for later

  for (col in cat_preds) {
    model_df[[col]] <- as.factor(model_df[[col]])
  }

  n_cells <- nrow(model_df)

  message(sprintf(
    "Training Random Forest: target = '%s', predictors = %d, cells = %s, trees = %d.",
    target,
    length(predictors),
    format(n_cells, big.mark = ","),
    num_trees
  ))

  #----------------------------------------------------------------------------
  # Train model
  #----------------------------------------------------------------------------
  set.seed(seed)

  formula_obj <- stats::as.formula(
    sprintf("`%s` ~ .", target)
  )

  rf <- ranger::ranger(
    formula     = formula_obj,
    data        = model_df,
    num.trees   = num_trees,
    importance  = importance,
    probability = FALSE
  )

  # Store metadata AFTER rf exists                       ← fix for Bug 1 & 2
  attr(rf, "hm_predictors")     <- predictors
  attr(rf, "hm_cat_predictors") <- cat_preds

  message(sprintf(
    "Done. OOB accuracy: %.1f%%.",
    (1 - rf$prediction.error) * 100
  ))

  rf

}

#==============================================================================
# Apply a trained model to produce a prediction raster
#------------------------------------------------------------------------------
#' Apply a Random Forest model and return a prediction raster
#'
#' Uses a trained \code{ranger} model to predict the target class for every
#' cell in the hm object and returns the result as a \code{SpatRaster}.
#'
#' @param hm  Object of class \code{hm}.
#' @param rf  Trained model returned by \code{hm_rf()}.
#'
#' @return A \code{SpatRaster} with predicted class codes (integer).
#'
#' @export
hm_rf_raster <- function(
    hm,
    rf
) {

  stopifnot(inherits(hm, "hm"))

  # Read metadata stored by hm_rf()
  predictors <- attr(rf, "hm_predictors")
  cat_preds  <- attr(rf, "hm_cat_predictors")

  #----------------------------------------------------------------------------
  # Full pixel data frame
  #----------------------------------------------------------------------------
  df_full <- hm_to_dataframe(
    hm,
    remove_na  = TRUE,
    include_xy = TRUE
  )

  complete_mask <- stats::complete.cases(
    df_full[, predictors, drop = FALSE]
  )

  pred_df <- df_full[complete_mask, predictors, drop = FALSE]

  #----------------------------------------------------------------------------
  # Convert categorical predictors to factor - must match training data
  #----------------------------------------------------------------------------
  for (col in cat_preds) {
    pred_df[[col]] <- as.factor(pred_df[[col]])
  }

  #----------------------------------------------------------------------------
  # Predict
  #----------------------------------------------------------------------------
  preds    <- stats::predict(rf, data = pred_df)$predictions
  pred_int <- as.integer(as.character(preds))

  #----------------------------------------------------------------------------
  # Build output raster
  #----------------------------------------------------------------------------
  template <- hm_get_layer(
    hm,
    names(hm_as_raster(hm))[1]
  )

  out_values <- rep(NA_integer_, terra::ncell(template))
  out_values[df_full$CellID[complete_mask]] <- pred_int

  pred_raster <- template
  terra::values(pred_raster) <- out_values
  names(pred_raster)         <- "Predicted"

  pred_raster

}

#==============================================================================
# Extract variable importance
#------------------------------------------------------------------------------
#' Get variable importance from a Random Forest model
#'
#' Returns a data frame with variable importance scores, sorted from most
#' to least important.
#'
#' @param rf Trained model returned by \code{hm_rf()}.
#'
#' @return A \code{data.frame} with columns \code{Variable} and
#'   \code{Importance}.
#'
#' @export
hm_rf_importance <- function(rf) {

  imp <- ranger::importance(rf)

  df <- data.frame(
    Variable   = names(imp),
    Importance = as.numeric(imp),
    stringsAsFactors = FALSE
  )

  df[order(df$Importance, decreasing = TRUE), ]

}


#==============================================================================
# Plot variable importance
#------------------------------------------------------------------------------
#' Plot variable importance of a Random Forest model
#'
#' Produces a horizontal bar chart of variable importance scores.
#'
#' @param result Object of class \code{hm_rf_result} or a trained
#'   \code{ranger} model returned by \code{hm_rf()}.
#' @param top_n  Maximum number of variables to display. Default \code{20}.
#'
#' @return A \code{ggplot2} object (invisibly).
#'
#' @export
hm_rf_plot_importance <- function(
    result,
    top_n = 20
) {

  # Accept both hm_rf_result and raw ranger model
  rf <- if (inherits(result, "hm_rf_result")) result$rf else result

  imp_df <- hm_rf_importance(rf)
  imp_df <- utils::head(imp_df, top_n)

  # Order bars by importance
  imp_df$Variable <- factor(
    imp_df$Variable,
    levels = rev(imp_df$Variable)
  )

  p <- ggplot2::ggplot(
    imp_df,
    ggplot2::aes(
      x = .data$Importance,
      y = .data$Variable
    )
  ) +
    ggplot2::geom_col(fill = "#2E86AB") +
    ggplot2::labs(
      title = "Random Forest - Variable Importance",
      x     = "Importance (Mean Decrease in Impurity)",
      y     = NULL
    ) +
    ggplot2::theme_minimal()

  print(p)

  invisible(p)

}


#==============================================================================
# High-level wrapper: train + predict in one call
#------------------------------------------------------------------------------
#' Full Random Forest prediction workflow
#'
#' Trains a Random Forest model and applies it to generate a prediction
#' raster in a single call. Returns an \code{hm_rf_result} object.
#'
#' @param hm        Object of class \code{hm}.
#' @param target    Name of the target layer (categorical ID, e.g.
#'   \code{"Habitattype_ID"}).
#' @param predictors Character vector of predictor layer names. If
#'   \code{NULL} all non-target, non-helper layers are used.
#' @param num_trees Number of trees. Default \code{500}.
#' @param importance Importance mode: \code{"impurity"} or
#'   \code{"permutation"}. Default \code{"impurity"}.
#' @param seed      Random seed. Default \code{42}.
#'
#' @return Object of class \code{hm_rf_result} with elements:
#'   \describe{
#'     \item{\code{rf}}{Trained \code{ranger} model.}
#'     \item{\code{raster}}{Prediction \code{SpatRaster}.}
#'     \item{\code{importance}}{Variable importance \code{data.frame}.}
#'     \item{\code{target}}{Name of the target variable.}
#'     \item{\code{predictors}}{Names of the predictor variables used.}
#'     \item{\code{oob_accuracy}}{Out-of-bag accuracy (0-1).}
#'   }
#'
#' @export
hm_rf_predict <- function(
    hm,
    target,
    predictors = NULL,
    num_trees  = 500,
    importance = "impurity",
    seed       = 42
) {

  rf     <- hm_rf(hm, target, predictors, num_trees, importance, seed)
  raster <- hm_rf_raster(hm, rf)
  imp    <- hm_rf_importance(rf)

  structure(
    list(
      rf          = rf,
      raster      = raster,
      importance  = imp,
      target      = target,
      predictors  = attr(rf, "hm_predictors"),
      oob_accuracy = 1 - rf$prediction.error
    ),
    class = "hm_rf_result"
  )

}


#==============================================================================
# print method for hm_rf_result
#==============================================================================

#' Print an hm_rf_result
#'
#' @param x   Object of class \code{hm_rf_result}.
#' @param ...  Ignored.
#'
#' @return Invisibly returns \code{x}.
#'
#' @export
print.hm_rf_result <- function(x, ...) {

  cat("\n")
  cat("hm Random Forest result\n")
  cat("-----------------------\n")
  cat(sprintf("Target       : %s\n", x$target))
  cat(sprintf("Predictors   : %s\n", paste(x$predictors, collapse = ", ")))
  cat(sprintf("Trees        : %d\n", x$rf$num.trees))
  cat(sprintf("OOB accuracy : %.1f%%\n", x$oob_accuracy * 100))
  cat("\nTop variable importance:\n")
  print(utils::head(x$importance, 10), row.names = FALSE)
  cat("\n")

  invisible(x)

}
