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

