#==============================================================================
# Return available variables
#------------------------------------------------------------------------------
# EXAMPLE
#
#   hm_get_variables(hm)
#==============================================================================

#' Get available variables
#'
#' Returns information about all raster layers stored in an hm object.
#'
#' @param hm Object of class \code{hm}.
#'
#' @return data.frame.
#'
#' @export
hm_get_variables <- function(
    hm
) {

  stopifnot(
    inherits(hm, "hm")
  )

  hm$layer_info |>
    dplyr::mutate(
      SortOrder = dplyr::case_when(
        Type == "numeric"     ~ 1,
        Type == "categorical" ~ 2,
        Type == "helper"      ~ 3,
        TRUE                  ~ 99
      )
    ) |>
    dplyr::arrange(.data$SortOrder, .data$Layer) |>
    dplyr::select(-.data$SortOrder)

}


#==============================================================================
# Return metadata
#------------------------------------------------------------------------------
# EXAMPLE
#
#   hm_get_metadata(hm)
#==============================================================================

#' Get metadata
#'
#' Returns metadata associated with an hm object.
#'
#' @param hm Object of class \code{hm}.
#'
#' @return A list containing metadata.
#'
# @examples
# hm_get_metadata(hm)
#
#' @export
hm_get_metadata <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  hm$metadata

}

#==============================================================================
# Return layer statistics
#------------------------------------------------------------------------------
# EXAMPLE
#
#   hm_get_statistics(hm)
#==============================================================================

#' Get layer statistics
#'
#' Returns descriptive statistics for all raster layers.
#'
#' @param hm Object of class \code{hm}.
#'
#' @return A data.frame.
#'
# @examples
# hm_get_statistics(hm)
#'
#' @export
hm_get_statistics <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  hm$statistics

}

#==============================================================================
# Return all lookup tables
#------------------------------------------------------------------------------
# EXAMPLE
#
#   hm_get_lookups(hm)
#==============================================================================

#' Get lookup tables
#'
#' Returns all lookup tables stored in an hm object.
#'
#' Lookup tables are used to translate categorical codes
#' back into their original text values.
#'
#' @param hm Object of class \code{hm}.
#'
#' @return A named list of lookup tables.
#'
# @examples
# hm_get_lookups(hm)
#'
#' @export
hm_get_lookups <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  hm$lookups

}

#==============================================================================
# Return a single lookup table
#------------------------------------------------------------------------------
# EXAMPLE
#
#   hm_get_lookup(
#     hm,
#     "Landgebruik"
#   )
#==============================================================================

#' Get a lookup table
#'
#' Returns a single lookup table.
#'
#' @param hm Object of class \code{hm}.
#' @param variable Original categorical variable name.
#'
#' @return A data.frame.
#'
# @examples
# hm_get_lookup(
#   hm,
#   "Landgebruik"
# )
#'
#' @export
hm_get_lookup <- function(
    hm,
    variable
) {

  stopifnot(
    inherits(hm, "hm")
  )

  if(
    !(variable %in% names(hm$lookups))
  ) {

    stop(
      sprintf(
        "Lookup table '%s' does not exist.",
        variable
      )
    )

  }

  hm$lookups[[variable]]

}

#==============================================================================
# Return original shape attributes
#------------------------------------------------------------------------------
# EXAMPLE
#
#   att <- hm_get_attributes(hm)
#==============================================================================

#' Get original attributes
#'
#' Returns the original attribute table of the input vector layer.
#'
#' @param hm Object of class \code{hm}.
#'
#' @return A data.frame.
#'
# @examples
# att <- hm_get_attributes(hm)
#'
#' @export
hm_get_attributes <- function(hm) {

  stopifnot(
    inherits(hm, "hm")
  )

  hm$attributes

}


#' Get variable type
#'
#' Returns the type of a layer.
#'
#' @param hm Object of class \code{hm}.
#' @param variable Layer name.
#'
#' @return Character string.
#'
#' @export
hm_get_variable_type <- function(
    hm,
    variable
) {

  stopifnot(
    inherits(hm, "hm")
  )

  idx <- match(
    variable,
    hm$layer_info$Layer
  )

  if(is.na(idx)) {

    stop(
      sprintf(
        "Variable '%s' does not exist.",
        variable
      )
    )

  }

  hm$layer_info$Type[idx]

}


