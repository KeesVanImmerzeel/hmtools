#==============================================================================
# Write an hm object to disk
#------------------------------------------------------------------------------
# INPUT
#   hm   : hm object
#   file : output RDS file
#
# EXAMPLE
#   hm_write(
#     hm,
#     "my_hm.rds"
#   )
#==============================================================================

#' Write an hm object
#'
#' Save an hm object as an RDS file.
#'
#' @param hm Object of class \code{hm}.
#' @param file Output filename.
#'
#' @return Invisibly returns the filename.
#'
#' @export
hm_write <- function(
    hm,
    file
) {

  stopifnot(
    inherits(hm, "hm")
  )

  if(missing(file)) {

    stop(
      "Argument 'file' is missing."
    )

  }

  #--------------------------------------------------------------------------
  # Ensure rasters are packed before saving
  #--------------------------------------------------------------------------
  x <- hm

  if(
    inherits(
      x$rasters,
      "SpatRaster"
    )
  ) {

    x$rasters <- terra::wrap(
      x$rasters
    )

  }

  saveRDS(
    x,
    file = file
  )

  invisible(file)

}

#==============================================================================
# Read an hm object from disk
#------------------------------------------------------------------------------
# INPUT
#   file   : RDS file
#   unwrap : automatically unwrap raster layers
#
# EXAMPLE
#   hm <- hm_read(
#     "my_hm.rds"
#   )
#==============================================================================

#' Read an hm object
#'
#' Read an hm object written with \code{hm_write()}.
#'
#' @param file RDS filename.
#' @param unwrap Logical. Automatically unwrap raster layers.
#'
#' @return Object of class \code{hm}.
#'
#' @export
hm_read <- function(
    file,
    unwrap = TRUE
) {

  if(!file.exists(file)) {

    stop(
      sprintf(
        "File does not exist: %s",
        file
      )
    )

  }

  x <- readRDS(
    file
  )

  if(
    !inherits(
      x,
      "hm"
    )
  ) {

    stop(
      sprintf(
        "File '%s' does not contain an hm object.",
        file
      )
    )

  }

  if(
    unwrap &&
    !is.null(x$rasters)
  ) {

    if(
      unwrap &&
      !inherits(
        x$rasters,
        "SpatRaster"
      )
    ) {

      x$rasters <- terra::unwrap(
        x$rasters
      )

    }

  }

  x

}

#' Check whether rasters are wrapped
#'
#' @param hm Object of class \code{hm}.
#'
#' @return Logical.
#'
#' @export
is_hm_wrapped <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  inherits(
    hm$rasters,
    "PackedSpatRaster"
  )

}

#' Wrap raster layers
#'
#' @param hm Object of class \code{hm}.
#'
#' @return hm object.
#'
#' @export
hm_wrap <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  if(
    inherits(
      hm$rasters,
      "SpatRaster"
    )
  ) {

    hm$rasters <- terra::wrap(
      hm$rasters
    )

  }

  hm

}

#' Unwrap raster layers
#'
#' @param hm Object of class \code{hm}.
#'
#' @return hm object.
#'
#' @export
hm_unwrap <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  if(
    inherits(
      hm$rasters,
      "PackedSpatRaster"
    )
  ) {

    hm$rasters <- terra::unwrap(
      hm$rasters
    )

  }

  hm

}

