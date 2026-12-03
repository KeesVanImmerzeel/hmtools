#------------------------------------------------------------------------------
#* k-means clustering
#------------------------------------------------------------------------------
#* Example:
#*
#* km <- hm_kmeans(
#*   hm,
#*   vars = c(
#*    "AHN",
#*    "Slope",
#*    "Bodem_ID",
#*    "Landgebruik_ID"
#*   ),
#*   k = 12
#*   )
#*
#------------------------------------------------------------------------------

hm_kmeans <- function(
    hm,
    vars = NULL,
    k = 10,
    scale_data = TRUE,
    remove_xy = TRUE
) {

  df <- hm_to_dataframe(hm)

  if(remove_xy) {
    df <- df |>
      dplyr::select(
        -dplyr::any_of(
          c("X","Y","CellID")
        )
      )
  }

  if(is.null(vars)) {
    vars <- names(df)
  }

  x <- df[, vars, drop = FALSE]

  x <- x |>
    tidyr::drop_na()

  if(scale_data) {
    x <- scale(x)
  }

  stats::kmeans(
    x,
    centers = k
  )
}


#------------------------------------------------------------------------------
#* Creates a raster with cluster numbers.
#------------------------------------------------------------------------------
# Voorbeeld
#km <- hm_kmeans(
#  hm,
#  vars = c(
#    "AHN",
#    "Landgebruik_ID",
#    "Bodem_ID"
#  ),
#  k = 15
#)

#r_cluster <- hm_kmeans_raster(
#  hm,
#  km,
#  vars = c(
#    "AHN",
#    "Landgebruik_ID",
#    "Bodem_ID"
#  )
#)

# terra::plot(r_cluster)

hm_kmeans_raster <- function(
    hm,
    km,
    vars
) {

  df <- hm_to_dataframe(hm)

  complete <- stats::complete.cases(
    df[, vars]
  )

  r <- hm$rasters[[1]]

  values <- rep(
    NA_integer_,
    terra::ncell(r)
  )

  values[df$CellID[complete]] <-
    km$cluster

  terra::values(r) <- values

  names(r) <- "Cluster"

  r
}

#------------------------------------------------------------------------------
# Create a summary of clusters
#------------------------------------------------------------------------------

hm_cluster_summary <- function(
    hm,
    km,
    vars
) {

  df <- hm_to_dataframe(hm)

  complete <- complete.cases(
    df[, vars]
  )

  tmp <- df[complete, vars]

  tmp$Cluster <- km$cluster

  res <- tmp |>
    dplyr::group_by(.data$Cluster) |>
    dplyr::summarise(
      N = dplyr::n(),
      dplyr::across(where(is.numeric), mean, na.rm = TRUE),
      .groups = "drop"
    )

  return(res)
}

#==============================================================================
# hm_cluster
#------------------------------------------------------------------------------
# High-level clustering function.
#
# Wraps the full k-means workflow into one call:
#   1. Prepare and optionally scale the data
#   2. Run k-means
#   3. Build a cluster raster
#   4. Build a cluster summary
#
# This function is the intended entry point for clustering workflows.
# Lower-level building blocks (hm_kmeans, hm_kmeans_raster,
# hm_cluster_summary) remain available for custom workflows.
#
# INPUT
#   hm         : object of class "hm"
#   layers     : character vector of layer names to cluster on.
#                Defaults to all non-helper layers.
#   k          : number of clusters
#   scale_data : scale layers to zero mean and unit variance before
#                clustering. Recommended when layers have different units.
#                Default TRUE.
#   nstart     : number of random initialisations passed to stats::kmeans().
#                Higher values give more stable results. Default 25.
#   iter_max   : maximum iterations per kmeans run. Default 300.
#   seed       : integer seed for reproducibility. NULL = no seed.
#
# OUTPUT
#   Object of class "hm_cluster_result":
#     $km        : raw output of stats::kmeans()
#     $raster    : SpatRaster with cluster assignments per cell
#     $summary   : data.frame with per-cluster statistics
#     $layers    : character vector of layers used
#     $k         : number of clusters requested
#     $n_cells   : number of cells included in clustering
#     $scale_data: logical, whether data was scaled
#
# EXAMPLES
#
#   # Basic usage
#   result <- hm_cluster(hm, layers = c("AHN", "Bodem_ID", "NDVI"), k = 5)
#
#   # Inspect
#   print(result)
#   plot(result$raster)
#   result$summary
#
#   # Via the safe wrapper (recommended in workflows)
#   result <- hm_cluster_safe(hm, layers = c("AHN", "Bodem_ID"), k = 5)
#==============================================================================

#' Cluster raster cells using k-means
#'
#' High-level wrapper that runs the full k-means clustering workflow in one
#' call: data preparation, clustering, cluster raster construction, and
#' cluster summary.
#'
#' Layers are scaled to zero mean and unit variance by default
#' (\code{scale_data = TRUE}), which is strongly recommended when layers
#' have different units or value ranges.
#'
#' @param hm Object of class \code{hm}.
#' @param layers Character vector of layer names to cluster on. Defaults to
#'   all non-helper layers.
#' @param k Integer. Number of clusters.
#' @param scale_data Logical. Scale layers before clustering (default
#'   \code{TRUE}).
#' @param nstart Integer. Number of random initialisations for k-means
#'   (default \code{25}). Higher values give more stable results.
#' @param iter_max Integer. Maximum number of k-means iterations per run
#'   (default \code{300}).
#' @param seed Integer or \code{NULL}. Random seed for reproducibility.
#'   Default \code{NULL} (no seed set).
#'
#' @return Object of class \code{hm_cluster_result}:
#' \describe{
#'   \item{\code{km}}{Raw output of \code{\link[stats]{kmeans}}.}
#'   \item{\code{raster}}{SpatRaster with cluster assignments per cell.}
#'   \item{\code{summary}}{data.frame with per-cluster statistics.}
#'   \item{\code{layers}}{Character vector of layers used.}
#'   \item{\code{k}}{Number of clusters requested.}
#'   \item{\code{n_cells}}{Number of cells included in clustering.}
#'   \item{\code{scale_data}}{Logical; whether data was scaled.}
#' }
#'
#' @seealso \code{\link{hm_cluster_safe}}, \code{\link{hm_check_completeness}},
#'   \code{\link{hm_elbow}}, \code{\link{hm_kmeans}}
#'
#' @examples
#' \dontrun{
#' result <- hm_cluster(
#'   hm,
#'   layers = c("AHN", "Bodem_ID", "NDVI"),
#'   k      = 5
#' )
#'
#' print(result)
#' terra::plot(result$raster)
#' result$summary
#' }
#'
#' @export
hm_cluster <- function(
    hm,
    layers     = NULL,
    k,
    scale_data = TRUE,
    nstart     = 25,
    iter_max   = 300,
    seed       = NULL
) {

  #----------------------------------------------------------------------------
  # Input validation
  #----------------------------------------------------------------------------
  stopifnot(inherits(hm, "hm"))
  stopifnot(is.numeric(k), length(k) == 1, k >= 2)
  stopifnot(is.logical(scale_data))
  stopifnot(is.numeric(nstart), nstart >= 1)
  stopifnot(is.numeric(iter_max), iter_max >= 1)

  #----------------------------------------------------------------------------
  # Resolve layers -- default to all non-helper layers
  #----------------------------------------------------------------------------
  if (is.null(layers)) {
    layers <- hm$layer_info$Layer[hm$layer_info$Type != "helper"]
  }

  # Guard against helper layers in explicit selection
  helper_mask <- hm$layer_info$Type[
    match(layers, hm$layer_info$Layer)
  ] == "helper"

  if (any(helper_mask, na.rm = TRUE)) {
    warning(sprintf(
      "hm_cluster: helper layer(s) excluded: %s",
      paste(layers[helper_mask], collapse = ", ")
    ))
    layers <- layers[!helper_mask]
  }

  # In hm_cluster(), after resolving layers:
  cat_layers <- layers[
    sapply(layers, function(l) {
      v <- terra::values(hm_get_layer(hm, l))
      is.character(v) || is.factor(v)
    })
  ]

  if (length(cat_layers) > 0) {
    warning(sprintf(
      "hm_cluster: categorical layer(s) excluded (not supported by k-means): %s",
      paste(cat_layers, collapse = ", ")
    ))
    layers <- setdiff(layers, cat_layers)
  }

  if (length(layers) < 2) {
    stop("hm_cluster: at least 2 non-helper layers are required.")
  }

  #----------------------------------------------------------------------------
  # Prepare data
  #----------------------------------------------------------------------------
  prep <- .prepare_cluster_data(
    hm         = hm,
    vars       = layers,
    scale_data = scale_data,
    remove_xy  = TRUE
  )

  n_cells <- nrow(prep$data)

  if (n_cells < k) {
    stop(sprintf(
      "hm_cluster: k (%d) is larger than the number of complete cells (%d).",
      k, n_cells
    ))
  }

  #----------------------------------------------------------------------------
  # Run k-means
  #----------------------------------------------------------------------------
  if (!is.null(seed)) set.seed(seed)

  message(sprintf(
    "Running k-means: k = %d, layers = %d, cells = %s ...",
    k, length(layers), format(n_cells, big.mark = ",")
  ))

  km <- stats::kmeans(
    x        = prep$data,
    centers  = k,
    nstart   = nstart,
    iter.max = iter_max
  )

  km$variables <- layers

  #----------------------------------------------------------------------------
  # Build cluster raster
  #----------------------------------------------------------------------------
  raster_template <- hm_get_layer(
    hm,
    names(hm_as_raster(hm))[1]
  )

  df_full <- hm_to_dataframe(hm, remove_na = TRUE)

  complete_mask <- stats::complete.cases(
    df_full[, layers, drop = FALSE]
  )

  cluster_values <- rep(NA_integer_, terra::ncell(raster_template))
  cluster_values[df_full$CellID[complete_mask]] <- km$cluster

  cluster_raster <- raster_template
  terra::values(cluster_raster) <- cluster_values
  names(cluster_raster) <- "Cluster"

  #----------------------------------------------------------------------------
  # Build cluster summary
  #----------------------------------------------------------------------------
  cluster_summary <- hm_cluster_summary(hm, km)

  #----------------------------------------------------------------------------
  # Assemble result
  #----------------------------------------------------------------------------
  message(sprintf(
    "Done. %d clusters assigned to %s cells.",
    k, format(n_cells, big.mark = ",")
  ))

  structure(
    list(
      km         = km,
      raster     = cluster_raster,
      summary    = cluster_summary,
      layers     = layers,
      k          = as.integer(k),
      n_cells    = n_cells,
      scale_data = scale_data
    ),
    class = "hm_cluster_result"
  )

}

#==============================================================================
# print method for hm_cluster_result
#==============================================================================

#' Print a cluster result
#'
#' @param x Object of class \code{hm_cluster_result}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#'
#' @export
print.hm_cluster_result <- function(x, ...) {

  cat("\n")
  cat("hm cluster result\n")
  cat("-----------------\n")
  cat(sprintf("Clusters   : %d\n",                      x$k))
  cat(sprintf("Cells      : %s\n", format(x$n_cells, big.mark = ",")))
  cat(sprintf("Layers     : %s\n", paste(x$layers, collapse = ", ")))
  cat(sprintf("Scaled     : %s\n",                      x$scale_data))
  cat(sprintf("WSS total  : %.1f\n",                    x$km$tot.withinss))
  cat(sprintf("BSS / TSS  : %.3f\n",
              x$km$betweenss / x$km$totss))
  cat("\nCluster sizes:\n")
  print(x$km$size)
  cat("\nCluster summary (means):\n")
  print(x$summary, row.names = FALSE)
  cat("\n")

  invisible(x)

}

