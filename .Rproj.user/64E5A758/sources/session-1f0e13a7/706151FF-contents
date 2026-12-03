#==============================================================================
# Convert hm object to a data.frame (machine-learning table)
#------------------------------------------------------------------------------
# One row    = one raster cell
# One column = one raster layer
#
# INPUT
#   hm          : hm object
#   remove_na   : Remove rows where all non-helper variables are NA
#   decode_ids  : Convert categorical ID fields back to text
#   include_xy  : Include X, Y and CellID helper fields
#
# OUTPUT
#   data.frame
#
# EXAMPLE
#   df <- hm_to_dataframe(hm)
#==============================================================================

#' Convert an hm object to a data.frame
#'
#' @param hm Object of class \code{hm}.
#' @param remove_na Remove cells where all non-helper variables are NA.
#' @param decode_ids Decode categorical IDs using lookup tables.
#' @param include_xy Include helper layers X, Y and CellID.
#'
#' @return data.frame.
#'
#' @export
hm_to_dataframe <- function(
    hm,
    remove_na  = TRUE,
    decode_ids = FALSE,
    include_xy = TRUE
) {

  stopifnot(
    inherits(hm, "hm")
  )

  rasters <- hm_as_raster(hm)

  df <- as.data.frame(
    rasters,
    xy     = FALSE,
    cells  = FALSE,
    na.rm  = FALSE
  )

  #----------------------------------------------------------------------------
  # Remove rows where all non-helper variables are NA
  #----------------------------------------------------------------------------
  if(remove_na) {

    helper_cols <- c(
      "X",
      "Y",
      "CellID"
    )

    test_cols <- setdiff(
      names(df),
      helper_cols
    )

    keep <- rowSums(
      !is.na(
        df[, test_cols, drop = FALSE]
      )
    ) > 0

    df <- df[
      keep,
      ,
      drop = FALSE
    ]

  }

  #----------------------------------------------------------------------------
  # Decode categorical values
  #----------------------------------------------------------------------------
  if(
    decode_ids &&
    "lookups" %in% names(hm)
  ) {

    for(lut_name in names(hm$lookups)) {

      id_field <- paste0(
        lut_name,
        "_ID"
      )

      if(id_field %in% names(df)) {

        lut <- hm$lookups[[lut_name]]

        idx <- match(
          df[[id_field]],
          lut$Code
        )

        df[[lut_name]] <- lut$Text[idx]

      }

    }

  }

  #----------------------------------------------------------------------------
  # Remove coordinates if requested
  #----------------------------------------------------------------------------
  if(!include_xy) {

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

  df

}

#==============================================================================
# Return raster stack
#------------------------------------------------------------------------------
# Automatically unwraps PackedSpatRaster objects.
#
# EXAMPLE
#   r <- hm_as_raster(hm)
#==============================================================================

#' Return raster layers
#'
#' Returns all raster layers as a \code{SpatRaster}.
#'
#' @param hm Object of class \code{hm}.
#'
#' @return SpatRaster.
#'
#' @export
hm_as_raster <- function(
    hm
) {

  stopifnot(
    inherits(hm, "hm")
  )

  rasters <- hm$rasters

  if(
    inherits(
      rasters,
      "PackedSpatRaster"
    )
  ) {

    rasters <- terra::unwrap(
      rasters
    )

  }

  rasters

}

#==============================================================================
# Return a single raster layer
#------------------------------------------------------------------------------
#
# EXAMPLE
#   ahn <- hm_get_layer(
#     hm,
#     "AHN"
#   )
#==============================================================================

#' Return a single raster layer
#'
#' @param hm Object of class \code{hm}.
#' @param layer Layer name.
#'
#' @return SpatRaster with one layer.
#'
#' @export
hm_get_layer <- function(
    hm,
    layer
) {

  stopifnot(
    inherits(hm, "hm")
  )

  rasters <- hm_as_raster(
    hm
  )

  if(
    !(layer %in% names(rasters))
  ) {

    stop(
      sprintf(
        "Layer '%s' does not exist.",
        layer
      )
    )

  }

  rasters[[layer]]

}

#==============================================================================
# Return a subset of raster layers
#------------------------------------------------------------------------------
#
# EXAMPLE
#   r <- hm_get_layers(
#     hm,
#     c(
#       "AHN",
#       "Slope",
#       "Landgebruik_ID"
#     )
#   )
#==============================================================================

#' Return multiple raster layers
#'
#' @param hm Object of class \code{hm}.
#' @param layers Character vector with layer names.
#'
#' @return SpatRaster.
#'
#' @export
hm_get_layers <- function(
    hm,
    layers
) {

  stopifnot(
    inherits(hm, "hm")
  )

  rasters <- hm_as_raster(
    hm
  )

  missing_layers <- setdiff(
    layers,
    names(rasters)
  )

  if(length(missing_layers) > 0) {

    stop(
      sprintf(
        "Unknown layer(s): %s",
        paste(
          missing_layers,
          collapse = ", "
        )
      )
    )

  }

  rasters[[layers]]

}
