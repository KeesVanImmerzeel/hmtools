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


#==============================================================================
# hm_create_from_raster
#
# Create an hm object from one or more raster files (or SpatRaster objects).
#
# INPUT
#   rasters        Single SpatRaster / filename, OR a list/character vector
#                  of multiple SpatRasters / filenames. All must share the
#                  same grid (CRS, extent, resolution).
#   add_helpers    Create X, Y and CellID layers (default TRUE).
#   layer_types    Optional named character vector to override the default
#                  "numeric" type for specific layers.
#                  E.g. c(Bodem = "categorical", Landgebruik = "categorical")
#   lookups        Optional named list of lookup tables (data.frames with
#                  columns Code and Text) for categorical layers.
#
# OUTPUT
#   object of class "hm"
#
# EXAMPLES
#   # Single file
#   hm <- hm_create_from_raster("ahn.tif")
#
#   # Multiple files
#   hm <- hm_create_from_raster(
#     c("ahn.tif", "slope.tif", "landgebruik.tif")
#   )
#
#   # With categorical override and lookup
#   hm <- hm_create_from_raster(
#     c("ahn.tif", "bodem.tif"),
#     layer_types = c(Bodem = "categorical"),
#     lookups     = list(
#       Bodem = data.frame(
#         Code = 1:3,
#         Text = c("Zand", "Klei", "Veen"),
#         stringsAsFactors = FALSE
#       )
#     )
#   )
#==============================================================================

#' Create an hm object from raster file(s)
#'
#' Builds an \code{hm} object directly from one or more raster files or
#' \code{SpatRaster} objects, without requiring a vector layer.
#' All inputs must share the same grid (CRS, extent, resolution).
#'
#' @param rasters A \code{SpatRaster}, a filename, or a list / character
#'   vector of \code{SpatRaster} objects or filenames.
#' @param add_helpers Logical. Add X, Y and CellID helper layers (default \code{TRUE}).
#' @param layer_types Optional named character vector. Override the default
#'   \code{"numeric"} type for specific layer names.
#'   E.g. \code{c(Bodem = "categorical")}.
#' @param lookups Optional named list of lookup tables (\code{data.frame}
#'   with columns \code{Code} and \code{Text}) for categorical layers.
#'
#' @return Object of class \code{hm}.
#'
#' @export
hm_create_from_raster <- function(
    rasters,
    add_helpers  = TRUE,
    layer_types  = NULL,
    lookups      = NULL
) {

  #----------------------------------------------------------------------------
  # Normalise input: always produce a list of SpatRasters
  #----------------------------------------------------------------------------
  if (inherits(rasters, "SpatRaster") || is.character(rasters)) {
    rasters <- list(rasters)
  }

  stopifnot(is.list(rasters))

  raster_list <- lapply(rasters, function(r) {
    if (is.character(r)) {
      terra::rast(r)
    } else {
      stopifnot(inherits(r, "SpatRaster"))
      r
    }
  })

  #----------------------------------------------------------------------------
  # Stack all layers into one SpatRaster
  # terra::c() will error if grids are incompatible, giving clear feedback.
  #----------------------------------------------------------------------------
  rast_stack <- do.call(c, raster_list)

  #----------------------------------------------------------------------------
  # Build layer_info
  # Default type is "numeric"; override with layer_types where supplied.
  #----------------------------------------------------------------------------
  layer_names <- names(rast_stack)

  layer_info <- data.frame(
    Layer       = layer_names,
    Type        = "numeric",
    SourceField = layer_names,
    stringsAsFactors = FALSE
  )

  if (!is.null(layer_types)) {

    stopifnot(is.character(layer_types), !is.null(names(layer_types)))

    for (lname in names(layer_types)) {

      idx <- match(lname, layer_info$Layer)

      if (!is.na(idx)) {
        layer_info$Type[idx] <- layer_types[[lname]]
      } else {
        warning(sprintf(
          "layer_types: layer '%s' not found in raster stack; ignored.",
          lname
        ))
      }
    }
  }

  #----------------------------------------------------------------------------
  # Validate lookups: must be a named list; names must match layer names
  #----------------------------------------------------------------------------
  if (is.null(lookups)) {
    lookups <- list()
  } else {
    stopifnot(is.list(lookups), !is.null(names(lookups)))
  }

  #----------------------------------------------------------------------------
  # Add helper layers (X, Y, CellID)
  #----------------------------------------------------------------------------
  if (add_helpers) {

    helper_layers <- create_helper_layers(rast_stack)

    rast_stack <- c(rast_stack, helper_layers)

    helper_info <- data.frame(
      Layer       = c("X", "Y", "CellID"),
      Type        = "helper",
      SourceField = "generated",
      stringsAsFactors = FALSE
    )

    layer_info <- rbind(layer_info, helper_info)

  }

  #----------------------------------------------------------------------------
  # Statistics
  #----------------------------------------------------------------------------
  statistics <- create_layer_statistics(rast_stack)

  #----------------------------------------------------------------------------
  # Metadata use the first (reference) raster for grid info
  #----------------------------------------------------------------------------
  ref <- raster_list[[1]]

  metadata <- list(
    crs        = terra::crs(ref),
    extent     = terra::ext(ref),
    resolution = terra::res(ref),
    nrow       = nrow(ref),
    ncol       = ncol(ref),
    ncell      = terra::ncell(ref),
    nlayers    = terra::nlyr(rast_stack),
    created    = Sys.time()
  )

  #----------------------------------------------------------------------------
  # Wrap and assemble
  #----------------------------------------------------------------------------
  rasters_wrapped <- terra::wrap(rast_stack)

  return(
    new_hm(
      rasters    = rasters_wrapped,
      layer_info = layer_info,
      lookups    = lookups,
      statistics = statistics,
      attributes = NULL,       # no vector source
      metadata   = metadata
    )
  )

}

#==============================================================================

#' Set one or more layers as categorical
#'
#' Overrides the default \code{"numeric"} type for one or more raster layers,
#' marking them as \code{"categorical"} in \code{layer_info} and registering
#' a lookup table (\code{Code}/\code{Text}) in \code{lookups}.
#'
#' If no lookup table is supplied for a layer, one is auto-generated from
#' the unique non-NA integer values present in the raster.
#'
#' @param hm Object of class \code{hm}.
#' @param layers Character vector of layer names to reclassify as categorical.
#' @param lookups Optional named list of lookup tables. Each element must be
#'   a \code{data.frame} with columns \code{Code} (integer) and \code{Text}
#'   (character). Names must match entries in \code{layers}. For layers not
#'   covered here, a lookup table is auto-generated from the raster values.
#'
#' @return The modified \code{hm} object (invisibly).
#'
#' @seealso \code{\link{hm_get_lookup}}, \code{\link{hm_get_variables}}
#'
#' @examples
#' \dontrun{
#' # Auto-generate lookup tables
#' hm <- hm_set_categorical(hm, "Bodem")
#'
#' # Provide explicit lookup tables
#' hm <- hm_set_categorical(
#'   hm,
#'   layers  = "Bodem",
#'   lookups = list(
#'     Bodem = data.frame(
#'       Code = 1:3,
#'       Text = c("Zand", "Klei", "Veen"),
#'       stringsAsFactors = FALSE
#'     )
#'   )
#' )
#' }
#'
#' @export
hm_set_categorical <- function(
    hm,
    layers,
    lookups = NULL
) {

  #----------------------------------------------------------------------------
  # Input validation
  #----------------------------------------------------------------------------
  stopifnot(inherits(hm, "hm"))
  stopifnot(is.character(layers), length(layers) >= 1)

  if (!is.null(lookups)) {
    stopifnot(is.list(lookups), !is.null(names(lookups)))
  }

  #----------------------------------------------------------------------------
  # Unwrap rasters (needed for auto-generating lookup tables)
  #----------------------------------------------------------------------------
  rast_stack <- terra::unwrap(hm$rasters)

  #----------------------------------------------------------------------------
  # Process each requested layer
  #----------------------------------------------------------------------------
  for (lname in layers) {

    # --- Does the layer exist? -----------------------------------------------
    idx <- match(lname, hm$layer_info$Layer)

    if (is.na(idx)) {
      warning(sprintf(
        "hm_set_categorical: layer '%s' not found; skipped.",
        lname
      ))
      next
    }

    # --- Guard: helper layers must not be reclassified -----------------------
    current_type <- hm$layer_info$Type[idx]

    if (current_type == "helper") {
      warning(sprintf(
        "hm_set_categorical: layer '%s' is a helper layer and cannot be reclassified; skipped.",
        lname
      ))
      next
    }

    # --- Guard: already categorical (still update lookup if supplied) --------
    if (current_type == "categorical") {
      message(sprintf(
        "hm_set_categorical: layer '%s' is already categorical.",
        lname
      ))
    }

    # --- Update layer_info ---------------------------------------------------
    hm$layer_info$Type[idx] <- "categorical"

    # --- Resolve lookup table ------------------------------------------------
    if (!is.null(lookups) && lname %in% names(lookups)) {

      lut <- lookups[[lname]]

      # Validate supplied lookup table
      stopifnot(
        is.data.frame(lut),
        all(c("Code", "Text") %in% names(lut))
      )

    } else {

      # Auto-generate from unique non-NA raster values
      vals <- terra::values(rast_stack[[lname]], mat = FALSE)
      vals <- sort(unique(vals[!is.na(vals)]))

      if (length(vals) == 0) {
        warning(sprintf(
          "hm_set_categorical: layer '%s' contains no non-NA values; empty lookup table created.",
          lname
        ))
      }

      lut <- data.frame(
        Code = as.integer(vals),
        Text = as.character(as.integer(vals)),  # placeholder labels
        stringsAsFactors = FALSE
      )

      message(sprintf(
        "hm_set_categorical: auto-generated lookup table for '%s' (%d value(s)). Consider supplying meaningful Text labels via the lookups argument.",
        lname,
        nrow(lut)
      ))

    }

    # --- Register lookup table -----------------------------------------------
    hm$lookups[[lname]] <- lut

  }

  #----------------------------------------------------------------------------
  # Re-wrap (keep object in consistent serialisable state)
  #----------------------------------------------------------------------------
  hm$rasters <- terra::wrap(rast_stack)

  invisible(hm)

}

#==============================================================================
# hm_add_rasters
#
# Add one or more raster layers to an existing hm object.
#
# INPUT
#   hm             : object of class "hm"
#   rasters        : Single SpatRaster / filename, OR a list / character vector
#                    of multiple SpatRasters / filenames. All must share the
#                    same grid as the existing hm object (CRS, extent,
#                    resolution).
#   layer_types    : Optional named character vector to override the default
#                    "numeric" type for specific layers.
#                    E.g. c(Bodem = "categorical", Landgebruik = "categorical")
#   lookups        : Optional named list of lookup tables (data.frames with
#                    columns Code and Text) for categorical layers.
#   overwrite      : If TRUE, silently replace any existing layer with the
#                    same name. If FALSE (default), stop with an error.
#
# OUTPUT
#   object of class "hm" (invisibly)
#
# EXAMPLES
#   # Add a single raster file
#   hm <- hm_add_rasters(hm, "slope.tif")
#
#   # Add multiple rasters
#   hm <- hm_add_rasters(hm, c("slope.tif", "aspect.tif"))
#
#   # Add a categorical raster with a lookup table
#   hm <- hm_add_rasters(
#     hm,
#     "bodem.tif",
#     layer_types = c(Bodem = "categorical"),
#     lookups     = list(
#       Bodem = data.frame(
#         Code = 1:3,
#         Text = c("Zand", "Klei", "Veen"),
#         stringsAsFactors = FALSE
#       )
#     )
#   )
#==============================================================================

#' Add raster layer(s) to an existing hm object
#'
#' Appends one or more raster layers to an existing \code{hm} object.
#' All new rasters must share the same grid (CRS, extent, resolution) as
#' the existing object.
#'
#' @param hm Object of class \code{hm}.
#' @param rasters A \code{SpatRaster}, a filename, or a list / character
#'   vector of \code{SpatRaster} objects or filenames.
#' @param layer_types Optional named character vector. Override the default
#'   \code{"numeric"} type for specific layer names.
#'   E.g. \code{c(Bodem = "categorical")}.
#' @param lookups Optional named list of lookup tables (\code{data.frame}
#'   with columns \code{Code} and \code{Text}) for categorical layers.
#' @param overwrite Logical. If \code{TRUE}, replace any existing layer
#'   with the same name. If \code{FALSE} (default), stop with an error.
#'
#' @return Object of class \code{hm} (invisibly).
#'
#' @export
hm_add_rasters <- function(
    hm,
    rasters,
    layer_types = NULL,
    lookups     = NULL,
    overwrite   = FALSE
) {

  stopifnot(inherits(hm, "hm"))

  #----------------------------------------------------------------------------
  # Normalise input: always produce a list of SpatRasters
  #----------------------------------------------------------------------------
  if (inherits(rasters, "SpatRaster") || is.character(rasters)) {
    rasters <- list(rasters)
  }

  stopifnot(is.list(rasters))

  raster_list <- lapply(rasters, function(r) {
    if (is.character(r)) {
      terra::rast(r)
    } else {
      stopifnot(inherits(r, "SpatRaster"))
      r
    }
  })

  #----------------------------------------------------------------------------
  # Stack the new layers into one SpatRaster.
  # terra::c() will error if grids are incompatible.
  #----------------------------------------------------------------------------
  new_stack <- do.call(c, raster_list)

  #----------------------------------------------------------------------------
  # Validate that the new grid matches the existing hm object
  #----------------------------------------------------------------------------
  existing_rasters <- hm_as_raster(hm)
  ref              <- existing_rasters[[1]]

  if (!terra::compareGeom(ref, new_stack, stopOnError = FALSE)) {
    stop(
      "hm_add_rasters: new raster(s) do not share the same grid ",
      "(CRS, extent, resolution) as the existing hm object."
    )
  }

  #----------------------------------------------------------------------------
  # Check for name conflicts
  #----------------------------------------------------------------------------
  new_names      <- names(new_stack)
  existing_names <- names(existing_rasters)
  conflicts      <- intersect(new_names, existing_names)

  if (length(conflicts) > 0) {

    if (!overwrite) {
      stop(sprintf(
        "hm_add_rasters: layer(s) already exist in hm object: %s. ",
        "Use overwrite = TRUE to replace them.",
        paste(conflicts, collapse = ", ")
      ))
    }

    # Drop conflicting layers from the existing stack
    keep             <- setdiff(existing_names, conflicts)
    existing_rasters <- existing_rasters[[keep]]
    hm$layer_info    <- hm$layer_info[
      hm$layer_info$Layer %in% keep, ,
      drop = FALSE
    ]

    # Drop conflicting lookups
    if (!is.null(hm$lookups)) {
      hm$lookups[conflicts] <- NULL
    }
  }

  #----------------------------------------------------------------------------
  # Build layer_info for the new layers
  # Default type is "numeric"; override with layer_types where supplied.
  #----------------------------------------------------------------------------
  new_layer_info <- data.frame(
    Layer            = new_names,
    Type             = "numeric",
    SourceField      = new_names,
    stringsAsFactors = FALSE
  )

  if (!is.null(layer_types)) {

    stopifnot(is.character(layer_types), !is.null(names(layer_types)))

    for (lname in names(layer_types)) {

      idx <- match(lname, new_layer_info$Layer)

      if (!is.na(idx)) {
        new_layer_info$Type[idx] <- layer_types[[lname]]
      } else {
        warning(sprintf(
          "hm_add_rasters: layer_types: layer '%s' not found in new rasters; ignored.",
          lname
        ))
      }
    }
  }

  #----------------------------------------------------------------------------
  # Validate and merge lookups
  #----------------------------------------------------------------------------
  if (is.null(lookups)) {
    lookups <- list()
  } else {
    stopifnot(is.list(lookups), !is.null(names(lookups)))
  }

  merged_lookups <- c(hm$lookups, lookups)

  #----------------------------------------------------------------------------
  # Merge raster stacks and layer_info
  # Insert new layers before helper layers so helpers remain at the end.
  #----------------------------------------------------------------------------
  helper_mask    <- hm$layer_info$Type == "helper"
  pre_helper     <- hm$layer_info[!helper_mask, , drop = FALSE]
  helper_info    <- hm$layer_info[ helper_mask, , drop = FALSE]

  if (any(helper_mask)) {

    helper_layers    <- existing_rasters[[helper_info$Layer]]
    non_helper_rasts <- existing_rasters[[pre_helper$Layer]]

    merged_stack <- c(non_helper_rasts, new_stack, helper_layers)

  } else {

    merged_stack <- c(existing_rasters, new_stack)

  }

  merged_layer_info <- rbind(
    pre_helper,
    new_layer_info,
    helper_info
  )

  row.names(merged_layer_info) <- NULL

  #----------------------------------------------------------------------------
  # Recompute statistics
  #----------------------------------------------------------------------------
  statistics <- create_layer_statistics(merged_stack)

  #----------------------------------------------------------------------------
  # Update metadata
  #----------------------------------------------------------------------------
  hm$metadata$nlayers <- terra::nlyr(merged_stack)

  #----------------------------------------------------------------------------
  # Store results back into the hm object
  #----------------------------------------------------------------------------
  hm$rasters    <- terra::wrap(merged_stack)
  hm$layer_info <- merged_layer_info
  hm$lookups    <- merged_lookups
  hm$statistics <- statistics

  invisible(hm)
}

