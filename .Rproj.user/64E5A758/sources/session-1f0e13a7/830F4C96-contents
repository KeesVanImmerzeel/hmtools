#==============================================================================
# hm_create
#
# Create an hm object from a vector layer and a reference raster.
#
# INPUT
#   shp            terra::SpatVector or filename
#   raster         terra::SpatRaster or filename
#   add_helpers    Create X, Y and CellID layers
#
# OUTPUT
#   object of class "hm"
#==============================================================================
#' Create an hm object
#'
#' Rasterizes all attributes from a vector layer onto a reference raster.
#'
#' @param shp Vector layer or filename.
#' @param raster Reference raster or filename.
#' @param add_helpers Add X, Y and CellID layers.
#'
#' @return Object of class \code{hm}.
#'
#' @export
hm_create <- function(
    shp,
    raster,
    add_helpers = TRUE
) {

  #----------------------------------------------------------------------------
  # Read inputs when filenames are supplied
  #----------------------------------------------------------------------------
  if (is.character(shp)) {
    shp <- terra::vect(shp)
  }

  if (is.character(raster)) {
    raster <- terra::rast(raster)
  }

  stopifnot(
    inherits(shp, "SpatVector"),
    inherits(raster, "SpatRaster")
  )

  #----------------------------------------------------------------------------
  # Rasterize all attributes
  #----------------------------------------------------------------------------
  res <- rasterize_attributes(
    shp,
    raster
  )

  rasters <- res$rasters

  #----------------------------------------------------------------------------
  # Add helper layers
  #----------------------------------------------------------------------------
  if (add_helpers) {

    helper_layers <- create_helper_layers(
      raster
    )

    rasters <- c(
      rasters,
      helper_layers
    )

    helper_info <- data.frame(
      Layer = c(
        "X",
        "Y",
        "CellID"
      ),
      Type = "helper",
      SourceField = "generated",
      stringsAsFactors = FALSE
    )

    layer_info <- rbind(
      res$layer_info,
      helper_info
    )

  } else {

    layer_info <- res$layer_info

  }

  #----------------------------------------------------------------------------
  # Statistics
  #----------------------------------------------------------------------------
  statistics <- create_layer_statistics(
    rasters
  )

  #----------------------------------------------------------------------------
  # Metadata
  #----------------------------------------------------------------------------
  metadata <- list(
    crs        = terra::crs(raster),
    extent     = terra::ext(raster),
    resolution = terra::res(raster),
    nrow       = nrow(raster),
    ncol       = ncol(raster),
    ncell      = terra::ncell(raster),
    nlayers    = terra::nlyr(rasters),
    created    = Sys.time()
  )

  #----------------------------------------------------------------------------
  # Store wrapped rasters
  #----------------------------------------------------------------------------
  rasters_wrapped <- terra::wrap(
    rasters
  )

  #----------------------------------------------------------------------------
  # Create hm object
  #----------------------------------------------------------------------------
  return(
    new_hm(
      rasters    = rasters_wrapped,
      layer_info = layer_info,
      lookups    = res$lookups,
      statistics = statistics,
      attributes = terra::values(shp),
      metadata   = metadata
    )
  )

}



