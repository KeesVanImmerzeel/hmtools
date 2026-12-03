#==============================================================================
# Print method for hm objects
#------------------------------------------------------------------------------
# Example:
#
#   hm
#   print(hm)
#==============================================================================

#' Print an hm object
#'
#' @param x Object of class \code{hm}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.hm <- function(
    x,
    ...
) {

  cat("\n")
  cat("hm object\n")
  cat("---------\n")

  if("metadata" %in% names(x)) {

    cat(
      sprintf(
        "Cells      : %s\n",
        format(x$metadata$ncell, big.mark = ",")
      )
    )

    cat(
      sprintf(
        "Layers     : %s\n",
        x$metadata$nlayers
      )
    )

    cat(
      sprintf(
        "Rows       : %s\n",
        x$metadata$nrow
      )
    )

    cat(
      sprintf(
        "Columns    : %s\n",
        x$metadata$ncol
      )
    )

  }

  if("layer_info" %in% names(x)) {

    n_numeric <- sum(
      x$layer_info$Type == "numeric"
    )

    n_categorical <- sum(
      x$layer_info$Type == "categorical"
    )

    n_helper <- sum(
      x$layer_info$Type == "helper"
    )

    cat("\n")

    cat(
      sprintf(
        "Numeric layers     : %d\n",
        n_numeric
      )
    )

    cat(
      sprintf(
        "Categorical layers : %d\n",
        n_categorical
      )
    )

    cat(
      sprintf(
        "Helper layers      : %d\n",
        n_helper
      )
    )

  }

  cat("\n")

  invisible(x)

}

#==============================================================================
# Summary method for hm objects
#------------------------------------------------------------------------------
# Example:
#
#   summary(hm)
#==============================================================================

#' Summarise an hm object
#'
#' @param object Object of class \code{hm}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{object}.
#' @export
summary.hm <- function(
    object,
    ...
) {

  cat("\n")
  cat("hm object summary\n")
  cat("=================\n\n")

  #----------------------------------------------------------------------------
  # Metadata
  #----------------------------------------------------------------------------
  if("metadata" %in% names(object)) {

    md <- object$metadata

    cat("Raster information\n")
    cat("------------------\n")

    cat(
      sprintf(
        "Cells      : %s\n",
        format(md$ncell, big.mark = ",")
      )
    )

    cat(
      sprintf(
        "Rows       : %s\n",
        md$nrow
      )
    )

    cat(
      sprintf(
        "Columns    : %s\n",
        md$ncol
      )
    )

    cat(
      sprintf(
        "Layers     : %s\n",
        md$nlayers
      )
    )

    if(!is.null(md$resolution)) {

      cat(
        sprintf(
          "Resolution : %s x %s\n",
          md$resolution[1],
          md$resolution[2]
        )
      )

    }

    if(!is.null(md$crs)) {

      cat(
        sprintf(
          "CRS        : %s\n",
          md$crs
        )
      )

    }

    cat("\n")

  }

  #----------------------------------------------------------------------------
  # Layer overview
  #----------------------------------------------------------------------------
  if("layer_info" %in% names(object)) {

    cat("Layer overview\n")
    cat("--------------\n")

    print(
      object$layer_info,
      row.names = FALSE
    )

    cat("\n")

  }

  #----------------------------------------------------------------------------
  # Statistics
  #----------------------------------------------------------------------------
  if("statistics" %in% names(object)) {

    cat("Layer statistics\n")
    cat("----------------\n")

    print(
      object$statistics,
      row.names = FALSE
    )

    cat("\n")

  }

  invisible(object)

}


