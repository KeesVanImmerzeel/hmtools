#==============================================================================
# Plot method for hm objects
#==============================================================================

#' Plot hm layers
#'
#' Plot one or more layers from an hm object.
#'
#' @param x Object of class \code{hm}.
#' @param layers Optional character vector with layer names.
#' @param ... Additional arguments passed to \code{terra::plot()}.
#'
#' @return No return value.
#'
#' @export
plot.hm <- function(
    x,
    layers = NULL,
    ...
) {

  stopifnot(
    inherits(x, "hm")
  )

  rasters <- hm_as_raster(x)

  if(!is.null(layers)) {

    rasters <- rasters[[layers]]

  }

  terra::plot(
    rasters,
    ...
  )

  invisible(NULL)

}

#' Plot hm layers
#'
#' Convenience wrapper around \code{plot.hm()}.
#'
#' @param hm Object of class \code{hm}.
#' @param layers Layer names.
#' @param ... Additional arguments passed to \code{terra::plot()}.
#'
#' @return No return value.
#'
#' @export
hm_plot <- function(
    hm,
    layers = NULL,
    ...
) {

  plot.hm(
    x = hm,
    layers = layers,
    ...
  )

}

#==============================================================================
# Plot cluster raster
#==============================================================================

#' Plot k-means clusters
#'
#' Creates and plots a cluster raster generated from
#' \code{hm_kmeans()}.
#'
#' @param hm Object of class \code{hm}.
#' @param km Result returned by \code{hm_kmeans()}.
#' @param ... Additional arguments passed to
#'   \code{terra::plot()}.
#'
#' @return Invisibly returns the cluster raster.
#'
#' @export
hm_plot_cluster <- function(
    hm,
    km,
    ...
) {

  r <- hm_kmeans_raster(
    hm,
    km
  )

  terra::plot(
    r,
    ...
  )

  invisible(r)

}

#' Plot elbow curve
#'
#' Visualise within-cluster sum of squares as a function
#' of the number of clusters.
#'
#' @param hm Object of class \code{hm}.
#' @param vars Variables used for clustering.
#' @param k_max Maximum number of clusters.
#' @param scale_data Scale variables before clustering.
#'
#' @return Invisibly returns the elbow statistics.
#'
#' @export
hm_elbow_plot <- function(
    hm,
    vars,
    k_max = 20,
    scale_data = TRUE
) {

  elbow <- hm_elbow(
    hm,
    vars       = vars,
    k_max      = k_max,
    scale_data = scale_data
  )

  plot(
    elbow$k,
    elbow$WSS,
    type = "b",
    pch = 16,
    xlab = "Number of clusters",
    ylab = "Within-cluster sum of squares"
  )

  invisible(elbow)

}
