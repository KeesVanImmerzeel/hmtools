#==============================================================================
# Prepare data for clustering
#------------------------------------------------------------------------------
.prepare_cluster_data <- function(
    hm,
    vars,
    scale_data = TRUE,
    remove_xy  = TRUE
) {

  df <- hm_to_dataframe(
    hm,
    remove_na = TRUE
  )

  if(remove_xy) {

    df <- dplyr::select(
      df,
      -dplyr::any_of(
        c(
          "X",
          "Y",
          "CellID"
        )
      )
    )

  }

  if(is.null(vars)) {

    vars <- names(df)

  }

  missing_vars <- setdiff(
    vars,
    names(df)
  )

  if(length(missing_vars) > 0) {

    stop(
      sprintf(
        "Unknown variable(s): %s",
        paste(
          missing_vars,
          collapse = ", "
        )
      )
    )

  }

  x <- df[, vars, drop = FALSE]

  complete <- stats::complete.cases(x)

  x <- x[complete, , drop = FALSE]

  if(scale_data) {

    x <- scale(x)

  }

  list(
    data     = x,
    complete = complete,
    vars     = vars
  )

}


#' K-means clustering
#'
#' @param hm hm object.
#' @param vars Variables to use.
#' @param k Number of clusters.
#' @param scale_data Scale variables.
#' @param remove_xy Remove X,Y,CellID.
#'
#' @return Object returned by stats::kmeans().
#'
#' @export
hm_kmeans <- function(
    hm,
    vars       = NULL,
    k          = 10,
    scale_data = TRUE,
    remove_xy  = TRUE
) {

  inp <- .prepare_cluster_data(
    hm         = hm,
    vars       = vars,
    scale_data = scale_data,
    remove_xy  = remove_xy
  )

  km <- stats::kmeans(
    x       = inp$data,
    centers = k
  )

  km$variables <- inp$vars

  km

}

#' Create cluster raster
#'
#' @param hm hm object.
#' @param km Result from hm_kmeans().
#'
#' @return SpatRaster.
#'
#' @export
hm_kmeans_raster <- function(
    hm,
    km
) {

  vars <- km$variables

  df <- hm_to_dataframe(
    hm,
    remove_na = TRUE
  )

  complete <- stats::complete.cases(
    df[, vars, drop = FALSE]
  )

  template <- hm_get_layer(
    hm,
    names(
      hm_as_raster(hm)
    )[1]
  )

  values <- rep(
    NA_integer_,
    terra::ncell(template)
  )

  values[
    df$CellID[complete]
  ] <- km$cluster

  terra::values(
    template
  ) <- values

  names(template) <- "Cluster"

  template

}

#' Summarize clusters
#'
#' @param hm hm object.
#' @param km Result from hm_kmeans().
#'
#' @return data.frame.
#'
#' @export
hm_cluster_summary <- function(
    hm,
    km
) {

  vars <- km$variables

  df <- hm_to_dataframe(
    hm,
    remove_na = TRUE
  )

  complete <- stats::complete.cases(
    df[, vars, drop = FALSE]
  )

  tmp <- df[
    complete,
    vars,
    drop = FALSE
  ]

  tmp$Cluster <- km$cluster

  res <- tmp |>
    dplyr::group_by(
      Cluster
    ) |>
    dplyr::summarise(
      N = dplyr::n(),
      dplyr::across(
        where(is.numeric),
        mean,
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  res

}




#==============================================================================
# Calculate elbow statistics for k-means clustering
#------------------------------------------------------------------------------
# The elbow method helps selecting an appropriate number of clusters (k).
#
# K-means clustering is repeated for a range of k values and the total
# within-cluster sum of squares (WSS) is calculated for each solution.
#
# As k increases, WSS decreases because clusters become more homogeneous.
# The optimal k is often found near the "elbow" in the curve, where adding
# additional clusters yields only limited improvement.
#
# This function returns the underlying statistics. Results can be visualised
# using plot() or ggplot2.
#
# INPUT
#   hm         : hm object
#   vars       : variables used for clustering
#   k_max      : maximum number of clusters to evaluate
#   scale_data : scale variables prior to clustering
#
# OUTPUT
#   data.frame with:
#     k    : number of clusters
#     WSS  : total within-cluster sum of squares
#
# EXAMPLE
#
#   elbow <- hm_elbow(
#     hm,
#     vars = c(
#       "AHN",
#       "Slope",
#       "Bodem_ID",
#       "Landgebruik_ID"
#     ),
#     k_max = 20
#   )
#
#   plot(
#     elbow$k,
#     elbow$WSS,
#     type = "b",
#     xlab = "Number of clusters",
#     ylab = "Within-cluster sum of squares"
#   )
#
# INTERPRETATION
#
#   A strong bend ("elbow") in the curve often indicates a suitable
#   number of clusters.
#
#   Example:
#
#     k = 2 : large improvement
#     k = 3 : large improvement
#     k = 4 : moderate improvement
#     k = 5 : little improvement
#     k = 6 : little improvement
#
#   In this example k = 4 may be a reasonable choice.
#
# NOTE
#
#   The elbow method should be considered a guideline rather than a formal
#   test. For environmental and hydrogeological applications it is advisable
#   to also inspect:
#
#     - the resulting cluster maps
#     - cluster summaries
#     - spatial coherence of clusters
#     - domain knowledge
#
#==============================================================================
#' Evaluate the number of clusters using the elbow method
#'
#' Repeatedly performs k-means clustering for a range of cluster counts and
#' calculates the total within-cluster sum of squares (WSS).
#'
#' The resulting WSS curve can be used to identify a suitable number of
#' clusters. A strong bend ("elbow") in the curve often indicates that
#' additional clusters provide diminishing returns.
#'
#' @param hm Object of class \code{hm}.
#' @param vars Variables used for clustering.
#' @param k_max Maximum number of clusters to evaluate.
#' @param scale_data Logical. Scale variables before clustering.
#'
#' @return A data.frame containing the number of clusters (\code{k}) and
#' corresponding within-cluster sum of squares (\code{WSS}).
#'
#' @seealso \code{\link{hm_kmeans}}
#'
#' @export
hm_elbow <- function(
    hm,
    vars,
    k_max = 20,
    scale_data = TRUE
) {

  x <- .prepare_cluster_data(
    hm,
    vars,
    scale_data = scale_data
  )$data

  wss <- numeric(k_max)

  for(k in 1:k_max) {

    km <- stats::kmeans(
      x,
      centers = k
    )

    wss[k] <- km$tot.withinss

  }

  data.frame(
    k   = 1:k_max,
    WSS = wss
  )

}

#' Clustering with automatic completeness gate
#'
#' Runs \code{hm_check_completeness()} before clustering and aborts
#' if joint completeness falls below \code{threshold}.
#'
#' @param hm         Object of class \code{hm}.
#' @param layers     Character vector of layer names to cluster on.
#' @param k          Number of clusters.
#' @param threshold  Minimum fraction of complete cells required (default 0.5).
#' @param ...        Additional arguments passed to \code{hm_cluster()}.
#'
#' @return Result of \code{hm_cluster()} if the check passes.
#'
#' @seealso \code{\link{hm_check_completeness}}
#' @export
hm_cluster_safe <- function(
    hm,
    layers,
    k,
    threshold = 0.5,
    ...
) {

  #--- Run the completeness check (silent verdict handled here) -------------
  diag <- hm_check_completeness(hm, layers = layers, threshold = threshold,
                                plot = FALSE)

  #--- Print a compact summary always -----------------------------------------
  message(sprintf(
    "Completeness check: %.1f%% of cells complete across %d layers (threshold: %.0f%%).",
    diag$frac_complete * 100, length(layers), threshold * 100
  ))

  #--- Hard stop if below threshold -------------------------------------------
  if (diag$frac_complete < threshold) {

    # Find the worst offending layer to give actionable feedback
    worst_layer <- diag$per_layer$Layer[which.min(diag$per_layer$Coverage_pct)]

    stop(sprintf(
      paste0(
        "Clustering aborted joint completeness %.1f%% is below threshold %.0f%%.\n",
        "  Worst single layer : %s (%.1f%% coverage)\n",
        "  Tip: run hm_check_completeness() with plot = TRUE for the full diagnostic."
      ),
      diag$frac_complete * 100,
      threshold * 100,
      worst_layer,
      min(diag$per_layer$Coverage_pct)
    ))

  }

  #--- All good proceed with clustering -------------------------------------
  message("Completeness check passed. Starting clustering...")
  hm_cluster(hm, layers = layers, k = k, ...)

}
