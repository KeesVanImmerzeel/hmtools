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
#'   \item \code{\link{hm_create}} — create a new \code{hm} object
#'   \item \code{\link{hm_read}} — read an \code{hm} object from disk
#'   \item \code{\link{hm_write}} — write an \code{hm} object to disk
#' }
#'
#' @section Wrapping and unwrapping:
#' \itemize{
#'   \item \code{\link{hm_wrap}} — wrap an \code{hm} object for serialisation
#'   \item \code{\link{hm_unwrap}} — restore a wrapped \code{hm} object
#'   \item \code{\link{is_hm_wrapped}} — test whether an \code{hm} object is wrapped
#' }
#'
#' @section Inspecting a habitat map:
#' \itemize{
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
#' \itemize{
#'   \item \code{\link{hm_elbow}} — compute within-cluster SS for a range of k
#'   \item \code{\link{hm_elbow_plot}} — plot the elbow curve
#'   \item \code{\link{hm_kmeans}} — assign pixels to k-means clusters
#'   \item \code{\link{hm_kmeans_raster}} — return cluster results as a raster
#'   \item \code{\link{hm_cluster_summary}} — summarise cluster properties
#' }
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom dplyr where
#' @importFrom rlang .data
#' @importFrom stats sd
## usethis namespace: end
NULL

utils::globalVariables(c("Cluster", "SortOrder", "Layer"))
