#' hmtools: Tools for Creating and Analysing Habitat Maps from Raster Data
#'
#' Provides an S3 class \code{hm} and a set of functions for building,
#' inspecting, and analysing raster-based habitat maps. Vector attributes are
#' rasterized onto a reference grid and stored together with lookup tables and
#' layer metadata. Spatial data can be exported as a tidy data frame suitable
#' for statistical modelling. Clustering workflows are supported through
#' k-means helpers including elbow-curve analysis for selecting the number of
#' clusters.
#'
#' @section Creating and persisting a habitat map:
#' \itemize{
#'   \item \code{\link{hm_create}}             — create a new \code{hm} object from a vector layer
#'   \item \code{\link{hm_create_from_raster}} — create a new \code{hm} object from raster file(s)
#'   \item \code{\link{hm_set_categorical}}    — reclassify numeric layer(s) as categorical
#'   \item \code{\link{hm_read}}               — read an \code{hm} object from disk
#'   \item \code{\link{hm_write}}              — write an \code{hm} object to disk
#' }
#'
#' @section Wrapping and unwrapping:
#' \itemize{
#'   \item \code{\link{hm_wrap}} — wrap an \code{hm} object for serialisation
#'   \item \code{\link{hm_unwrap}} — restore a wrapped \code{hm} object
#'   \item \code{\link{is_hm_wrapped}} — test whether an \code{hm} object is wrapped
#' }
#'
#' @section Inspecting and validating a habitat map:
#' \itemize{
#'   \item \code{\link{hm_check_completeness}} — diagnose data overlap across a
#'         combination of layers before multi-layer analysis
#'   \item \code{\link{hm_get_variables}} — list all layers with metadata
#'   \item \code{\link{hm_get_variable_type}} — get the type of a single variable
#'   \item \code{\link{hm_get_metadata}} — retrieve map-level metadata
#'   \item \code{\link{hm_get_attributes}} — retrieve layer attributes
#'   \item \code{\link{hm_get_statistics}} — compute descriptive statistics per layer
#' }
#'
#' @section Accessing layers and lookups:
#' \itemize{
#'   \item \code{\link{hm_get_layer}} — extract a single raster layer
#'   \item \code{\link{hm_get_layers}} — extract multiple raster layers
#'   \item \code{\link{hm_get_lookup}} — retrieve the lookup table for one layer
#'   \item \code{\link{hm_get_lookups}} — retrieve lookup tables for all layers
#' }
#'
#' @section Exporting:
#' \itemize{
#'   \item \code{\link{hm_to_dataframe}} — export pixel data as a tidy data frame
#'   \item \code{\link{hm_as_raster}} — export the habitat map as a raster object
#' }
#'
#' @section Plotting:
#' \itemize{
#'   \item \code{\link{hm_plot}} — plot layers of a habitat map
#'   \item \code{\link{hm_plot_cluster}} — plot a cluster raster
#' }
#'
#' @section Clustering:
#'
#' \strong{Workflow functions (cluster_workflow.R):}
#' \itemize{
#'   \item \code{\link{hm_cluster}}       -- full k-means workflow in one call;
#'         returns an \code{hm_cluster_result} with raster, summary and raw
#'         k-means output
#'   \item \code{\link{hm_cluster_safe}}  -- same as \code{hm_cluster} but with
#'         an automatic completeness gate via \code{\link{hm_check_completeness}}
#' }
#' @note K-means requires numeric data. Categorical layers are automatically
#'   excluded with a warning. For mixed numeric/categorical clustering use
#'   \code{hm_cluster_mixed()} (k-prototypes, requires the
#'   \pkg{clustMixType} package).
#'
#' \strong{Building blocks (cluster_primitives.R):}
#' \itemize{
#'   \item \code{\link{hm_kmeans}}          -- low-level k-means call on
#'         prepared data
#'   \item \code{\link{hm_kmeans_raster}}   -- build a cluster raster from a
#'         raw \code{hm_kmeans()} result
#'   \item \code{\link{hm_cluster_summary}} -- compute per-cluster means and
#'         sizes across layers
#'   \item \code{\link{hm_elbow}}           -- compute within-cluster SS for a
#'         range of k values
#'   \item \code{\link{hm_elbow_plot}}      -- plot the elbow curve to guide
#'         choice of k
#' }
#'
#' \strong{S3 methods:}
#' \itemize{
#'   \item \code{print.hm_cluster_result}  -- compact summary of a cluster
#'         result: k, cell count, BSS/TSS ratio, cluster sizes and means
#' }
#'
#' @section Validation:
#' \itemize{
#'   \item \code{\link{hm_validate}} — run all checks and return a structured report
#'   \item \code{\link{hm_check_grid_alignment}} — verify CRS, extent, resolution and dimensions
#'   \item \code{\link{hm_check_categorical}} — verify lookup tables and codes
#'   \item \code{\link{hm_check_completeness}} — assess per-layer and joint NA coverage
#'   \item \code{\link{hm_cluster_safe}}       — see Clustering; runs
#'         \code{hm_check_completeness()} automatically as a gate
#' }
#'
#'
#' @note Requires R >= 4.1.0 (uses the native pipe \code{|>} and
#'   function shorthand \code{\\(x)}).
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom dplyr where
#' @importFrom rlang .data
#' @importFrom stats sd
## usethis namespace: end
NULL

utils::globalVariables(c("Cluster", "SortOrder", "Layer", "Status", "SourceField"))
