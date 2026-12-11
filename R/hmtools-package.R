#' hmtools: Tools for Creating and Analyzing Habitat Maps from Raster Data
#'
#' Provides an S3 class \code{hm} and a set of functions for building,
#' inspecting, and analyzing raster-based habitat maps. Vector attributes are
#' rasterized onto a reference grid and stored together with lookup tables and
#' layer metadata. Spatial data can be exported as a tidy data frame suitable
#' for statistical modelling. Clustering workflows are supported through
#' k-means helpers including elbow-curve analysis for selecting the number of
#' clusters. Supervised classification is supported via Random Forest
#' (ranger package).
#'
#' @section Creating and persisting a habitat map:
#' \itemize{
#'   \item \code{\link{hm_create}}             — create a new \code{hm} object from a vector layer
#'   \item \code{\link{hm_create_from_raster}} — create a new \code{hm} object from raster file(s)
#'   \item \code{\link{hm_read}}               — read an \code{hm} object from disk
#'   \item \code{\link{hm_write}}              — write an \code{hm} object to disk
#' }
#'
#' @section Wrapping and unwrapping:
#' \itemize{
#'   \item \code{\link{hm_wrap}}       — wrap an \code{hm} object for serialisation
#'   \item \code{\link{hm_unwrap}}     — restore a wrapped \code{hm} object
#'   \item \code{\link{is_hm_wrapped}} — test whether an \code{hm} object is wrapped
#' }
#'
#' @section Modifying a habitat map:
#' \itemize{
#'   \item \code{\link{hm_add_rasters}}    — add one or more raster layers to an existing \code{hm} object
#'   \item \code{\link{hm_set_categorical}} — reclassify numeric layer(s) as categorical
#' }
#'
#' @section Inspecting a habitat map:
#' \itemize{
#'   \item \code{print.hm}   — compact summary: cell count, dimensions and
#'         layer counts by type (S3 method)
#'   \item \code{summary.hm} — detailed summary: raster info, layer overview
#'         and descriptive statistics (S3 method)
#'   \item \code{plot.hm}    — plot one or more layers via \code{terra::plot()}
#'          (S3 method)
#'   \item \code{\link{hm_get_variables}}     — list all layers with metadata
#'   \item \code{\link{hm_get_variable_type}} — get the type of a single variable
#'   \item \code{\link{hm_get_metadata}}      — retrieve map-level metadata
#'   \item \code{\link{hm_get_attributes}}    — retrieve layer attributes
#'   \item \code{\link{hm_get_statistics}}    — compute descriptive statistics per layer
#' }
#'
#' @section Plotting:
#' \itemize{
#'   \item \code{\link{plot.hm}}         — S3 plot method for \code{hm} objects
#'   \item \code{\link{hm_plot}}         — convenience wrapper around \code{plot.hm()}
#'   \item \code{\link{hm_plot_cluster}} — plot a cluster raster
#' }
#'
#' @section Accessing layers and lookups:
#' \itemize{
#'   \item \code{\link{hm_get_layer}}   — extract a single raster layer
#'   \item \code{\link{hm_get_layers}}  — extract multiple raster layers
#'   \item \code{\link{hm_get_lookup}}  — retrieve the lookup table for one layer
#'   \item \code{\link{hm_get_lookups}} — retrieve lookup tables for all layers
#' }
#'
#' @section Exporting:
#' \itemize{
#'   \item \code{\link{hm_to_dataframe}} — export pixel data as a tidy data frame
#'   \item \code{\link{hm_as_raster}}    — export the habitat map as a raster object
#' }

#' @section General Purpose Prediction utilities:
#'
#' Shared helpers for all prediction methods. Can be used independently to
#' build custom modelling workflows.
#'
#' \itemize{
#'   \item \code{\link{hm_predict_prepare}}   — extract a clean, complete-case
#'         data frame ready for modelling
#'   \item \code{\link{hm_predict_to_raster}} — write a prediction vector back
#'         into a \code{SpatRaster} aligned with the hm object
#'   \item \code{\link{hm_predict_accuracy}}  — compute overall accuracy and a
#'         confusion matrix from observed and predicted vectors
#' }
#' @section Tool 1 - Clustering:
#'
#' @note K-means requires numeric data. Categorical layers are automatically
#'   excluded with a warning. For mixed numeric/categorical clustering use
#'   \code{hm_cluster_mixed()} (k-prototypes, requires the
#'   \pkg{clustMixType} package) \strong{[planned, not yet implemented]}.
#'
#' \strong{Workflow functions:}
#' \itemize{
#'   \item \code{\link{hm_elbow}}           — compute within-cluster SS for a
#'         range of k values
#'   \item \code{\link{hm_elbow_plot}}      — plot the elbow curve to guide
#'         choice of k
#'   \item \code{\link{hm_cluster}}      — full k-means workflow in one call;
#'         returns an \code{hm_cluster_result} with raster, summary and raw
#'         k-means output
#'   \item \code{\link{hm_cluster_safe}} — same as \code{hm_cluster} but with
#'         an automatic completeness gate via \code{\link{hm_check_completeness}}
#' }
#'
#' \strong{Clustering Building blocks:}
#' \itemize{
#'   \item \code{\link{hm_kmeans}}          — low-level k-means call on prepared data
#'   \item \code{print.hm_cluster_result} — compact summary of a cluster result:
#'         k, cell count, BSS/TSS ratio, cluster sizes and means (S3 method)
#'   \item \code{\link{hm_plot_cluster}}    — plot a cluster raster from a
#'         raw \code{hm_kmeans()} result
#'   \item \code{\link{hm_kmeans_raster}}   — build a cluster raster from a
#'         raw \code{hm_kmeans()} result
#'   \item \code{\link{hm_cluster_summary}} — compute per-cluster means and
#'         sizes across layers from a raw \code{hm_kmeans()} result
#' }
#'
#' @section Tool 2 - Random Forest:
#'
#' Supervised classification of a categorical target layer using the
#' \pkg{ranger} package.
#'
#' \strong{Workflow functions:}
#' \itemize{
#'   \item \code{\link{hm_rf_predict}} — high-level wrapper: trains model and
#'         produces a prediction raster in one call; returns an
#'         \code{hm_rf_result}
#' }
#'
#' \strong{Random Forest Building blocks:}
#' \itemize{
#'   \item \code{\link{hm_validate}}             — run all checks and return a
#'         structured \code{hm_validation_report}
#'   \item \code{print.hm_validation_report} — formatted validation report with
#'         per-check status badges and a summary of issues found (S3 method)
#'   \item \code{\link{hm_check_grid_alignment}} — verify CRS, extent,
#'         resolution and dimensions across layers
#'   \item \code{\link{hm_check_categorical}}    — verify lookup tables and
#'         categorical codes
#'   \item \code{\link{hm_check_completeness}}   — assess per-layer and joint
#'         NA coverage; also used as a gate in \code{hm_cluster_safe()}

#'   \item \code{\link{hm_rf}}                 — train a Random Forest classifier
#'   \item \code{print.hm_rf_result} — compact summary: target, predictors,
#'         number of trees, OOB accuracy and top-10 variable importance (S3 method)
#'   \item \code{\link{hm_rf_raster}}          — apply a trained model to produce
#'         a prediction raster
#'   \item \code{\link{hm_rf_importance}}      — extract variable importance scores
#'   \item \code{\link{hm_rf_plot_importance}} — plot variable importance as a
#'         horizontal bar chart
#' }
#'
#' @docType package
#' @name hmtools
"_PACKAGE"

## usethis namespace: start
#' @importFrom dplyr where
#' @importFrom rlang .data
#' @importFrom stats sd
## usethis namespace: end
NULL

utils::globalVariables(c(
  # hm core / clustering
  "Cluster", "SortOrder", "Layer", "Status", "SourceField",
  # Random Forest importance plot (factor level construction in hm_rf_plot_importance)
  "Variable", "Importance"
))
