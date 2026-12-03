#==============================================================================
# Create X, Y and CellID helper layers
#------------------------------------------------------------------------------
# INPUT
#   rst : SpatRaster
#
# OUTPUT
#   SpatRaster with layers:
#     X
#     Y
#     CellID
#==============================================================================

create_helper_layers <- function(rst) {

  stopifnot(
    inherits(rst, "SpatRaster")
  )

  r_x  <- rst[[1]]
  r_y  <- rst[[1]]
  r_id <- rst[[1]]

  xy <- terra::xyFromCell(
    rst,
    1:terra::ncell(rst)
  )

  terra::values(r_x) <- xy[, 1]
  terra::values(r_y) <- xy[, 2]

  terra::values(r_id) <- seq_len(
    terra::ncell(rst)
  )

  names(r_x)  <- "X"
  names(r_y)  <- "Y"
  names(r_id) <- "CellID"

  c(
    r_x,
    r_y,
    r_id
  )

}


#==============================================================================
# Create statistics table for raster layers
#------------------------------------------------------------------------------
# INPUT
#   rstack : SpatRaster
#
# OUTPUT
#   data.frame
#==============================================================================

create_layer_statistics <- function(rstack) {

  stopifnot(
    inherits(rstack, "SpatRaster")
  )

  lst <- vector(
    "list",
    terra::nlyr(rstack)
  )

  for(i in seq_len(terra::nlyr(rstack))) {

    r <- rstack[[i]]

    v <- terra::values(
      r,
      mat = FALSE
    )

    v <- v[!is.na(v)]

    if(length(v) == 0) {

      lst[[i]] <- data.frame(
        Layer = names(r),
        N     = 0,
        Min   = NA_real_,
        Max   = NA_real_,
        Mean  = NA_real_,
        SD    = NA_real_,
        stringsAsFactors = FALSE
      )

    } else {

      lst[[i]] <- data.frame(
        Layer = names(r),
        N     = length(v),
        Min   = min(v),
        Max   = max(v),
        Mean  = mean(v),
        SD    = sd(v),
        stringsAsFactors = FALSE
      )

    }

  }

  dplyr::bind_rows(lst)

}


#==============================================================================
# Rasterize all attributes from a vector layer
#------------------------------------------------------------------------------
# Numeric attributes:
#   Rasterized directly.
#
# Character/factor attributes:
#   Converted to integer IDs first.
#
# OUTPUT
#   list(
#     rasters,
#     lookups,
#     layer_info
#   )
#==============================================================================

rasterize_attributes <- function(
    shp,
    rst
) {

  stopifnot(
    inherits(shp, "SpatVector"),
    inherits(rst, "SpatRaster")
  )

  att <- terra::values(shp)

  lookup_tables <- list()

  raster_list <- list()

  layer_info <- list()

  #----------------------------------------------------------------------------
  # Identify attribute types
  #----------------------------------------------------------------------------
  char_cols <- names(att)[
    vapply(
      att,
      function(x)
        is.character(x) || is.factor(x),
      logical(1)
    )
  ]

  num_cols <- names(att)[
    vapply(
      att,
      function(x)
        is.numeric(x) || is.integer(x),
      logical(1)
    )
  ]

  #----------------------------------------------------------------------------
  # Rasterize categorical fields
  #----------------------------------------------------------------------------
  for(colname in char_cols) {

    values_txt <- as.character(
      att[[colname]]
    )

    values_unique <- sort(
      unique(values_txt)
    )

    values_unique <- values_unique[
      !is.na(values_unique)
    ]

    lut <- data.frame(
      Code = seq_along(values_unique),
      Text = values_unique,
      stringsAsFactors = FALSE
    )

    idx <- match(
      values_txt,
      lut$Text
    )

    id_name <- paste0(
      colname,
      "_ID"
    )

    shp[[id_name]] <- idx

    r <- terra::rasterize(
      shp,
      rst,
      field = id_name,
      background = NA
    )

    names(r) <- id_name

    raster_list[[id_name]] <- r

    lookup_tables[[colname]] <- lut

    layer_info[[length(layer_info) + 1]] <-
      data.frame(
        Layer       = id_name,
        Type        = "categorical",
        SourceField = colname,
        stringsAsFactors = FALSE
      )

  }

  #----------------------------------------------------------------------------
  # Rasterize numeric fields
  #----------------------------------------------------------------------------
  for(colname in num_cols) {

    r <- terra::rasterize(
      shp,
      rst,
      field = colname,
      background = NA
    )

    names(r) <- colname

    raster_list[[colname]] <- r

    layer_info[[length(layer_info) + 1]] <-
      data.frame(
        Layer       = colname,
        Type        = "numeric",
        SourceField = colname,
        stringsAsFactors = FALSE
      )

  }

  #----------------------------------------------------------------------------
  # Combine layers
  #----------------------------------------------------------------------------
  rast_stack <- terra::rast(
    raster_list
  )

  layer_info <- dplyr::bind_rows(
    layer_info
  )

  list(
    rasters    = rast_stack,
    lookups    = lookup_tables,
    layer_info = layer_info
  )

}

#==============================================================================
# Create a new hm object
#------------------------------------------------------------------------------
# Internal constructor used throughout the package.
#
# All functions that create or modify an hm object should use this helper
# rather than calling structure(..., class = "hm") directly.
#
# Advantages:
#   - Ensures a consistent object structure.
#   - Makes future validation easier.
#   - Allows new elements to be added in a single place.
#   - Ensures all hm-generating functions behave identically.
#
# Typical usage:
#   hm_create()
#   hm_read()
#   hm_select()
#   hm_subset()
#
# Returns
#   Object of class "hm".
#
# Notes
#   Raster layers are normally stored in wrapped form
#   (terra::PackedSpatRaster) to allow safe serialization to RDS files.
#   Functions that need raster operations should unwrap first:
#
#     hm$rasters <- terra::unwrap(hm$rasters)
#
#==============================================================================

new_hm <- function(
    rasters,
    layer_info,
    lookups,
    statistics,
    attributes,
    metadata
) {

  structure(
    list(
      rasters    = rasters,
      layer_info = layer_info,
      lookups    = lookups,
      statistics = statistics,
      attributes = attributes,
      metadata   = metadata
    ),
    class = "hm"
  )

}
