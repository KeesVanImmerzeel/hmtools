#==============================================================================
# Diagnostic: data completeness for a combination of layers
#------------------------------------------------------------------------------
# INPUT
#   hm          : object of class "hm"
#   layers      : character vector of layer names to check.
#                 Defaults to all non-helper layers.
#   threshold   : minimum fraction (0-1) of complete cells considered
#                 "sufficient" for analysis. Default 0.5 (50 %).
#   plot        : if TRUE, prints a visual completeness matrix to the
#                 console. Default TRUE.
#
# OUTPUT
#   A named list (invisibly) of class "hm_completeness" containing:
#     $per_layer: data.frame with per-layer statistics
#     $joint: data.frame with joint completeness for the full set
#     $pairwise: matrix with pairwise overlap fractions
#     $verdict: character string with overall recommendation
#     $n_total: total number of cells
#     $n_complete: number of cells complete across all layers
#     $threshold: the threshold used
#
# EXAMPLES
#
#   # Check all non-helper layers
#   diag <- hm_check_completeness(hm)
#
#   # Check a specific subset
#   diag <- hm_check_completeness(hm, layers = c("AHN", "Bodem", "NDVI"))
#
#   # Stricter threshold
#   diag <- hm_check_completeness(hm, layers = c("AHN", "Bodem"), threshold = 0.8)
#==============================================================================

#' Diagnose data completeness for a combination of layers
#'
#' Before running a multi-layer analysis (e.g. clustering), use this function
#' to assess how many raster cells have complete information across all
#' selected layers. Reports per-layer coverage, joint completeness, and a
#' pairwise overlap matrix so you can identify which layer combinations cause
#' the most data loss.
#'
#' @param hm Object of class \code{hm}.
#' @param layers Character vector of layer names to check. Defaults to all
#'   non-helper layers.
#' @param threshold Numeric (0 to 1). The minimum fraction of complete cells
#'   considered sufficient for analysis. Default \code{0.5}.
#' @param plot Logical. If \code{TRUE} (default), prints a formatted
#'   completeness report to the console.
#'
#' @return A named list of class \code{hm_completeness} (invisibly):
#' \describe{
#'   \item{\code{per_layer}}{data.frame: per-layer NA count and coverage.}
#'   \item{\code{pairwise}}{matrix: pairwise overlap fractions.}
#'   \item{\code{n_total}}{integer: total number of cells.}
#'   \item{\code{n_complete}}{integer: cells complete across all layers.}
#'   \item{\code{frac_complete}}{numeric: fraction of complete cells.}
#'   \item{\code{threshold}}{numeric: threshold used.}
#'   \item{\code{verdict}}{character: overall recommendation.}
#' }
#'
#' @seealso \code{\link{hm_get_variables}}, \code{\link{hm_set_categorical}}
#'
#' @examples
#' \dontrun{
#' # Full report on all non-helper layers
#' diag <- hm_check_completeness(hm)
#'
#' # Subset of layers, strict threshold
#' diag <- hm_check_completeness(hm, c("AHN", "Bodem", "NDVI"), threshold = 0.8)
#'
#' # Access results programmatically
#' diag$per_layer
#' diag$pairwise
#' diag$n_complete
#' }
#'
#' @export
hm_check_completeness <- function(
    hm,
    layers    = NULL,
    threshold = 0.5,
    plot      = TRUE
) {

  #----------------------------------------------------------------------------
  # Input validation
  #----------------------------------------------------------------------------
  stopifnot(inherits(hm, "hm"))
  stopifnot(is.numeric(threshold), threshold > 0, threshold <= 1)
  stopifnot(is.logical(plot))

  #----------------------------------------------------------------------------
  # Resolve layers: default to all non-helper layers
  #----------------------------------------------------------------------------
  all_info <- hm$layer_info

  if (is.null(layers)) {
    layers <- all_info$Layer[all_info$Type != "helper"]
  }

  # Validate requested layer names
  unknown <- setdiff(layers, all_info$Layer)
  if (length(unknown) > 0) {
    stop(sprintf(
      "hm_check_completeness: unknown layer(s): %s",
      paste(unknown, collapse = ", ")
    ))
  }

  # Warn about helper layers in explicit selection
  helper_requested <- layers[all_info$Type[match(layers, all_info$Layer)] == "helper"]
  if (length(helper_requested) > 0) {
    warning(sprintf(
      "hm_check_completeness: helper layer(s) excluded from check: %s",
      paste(helper_requested, collapse = ", ")
    ))
    layers <- setdiff(layers, helper_requested)
  }

  if (length(layers) < 2) {
    stop("hm_check_completeness: at least 2 non-helper layers are required.")
  }

  #----------------------------------------------------------------------------
  # Extract value matrix  [ncell x nlayers]; NA = no data
  #----------------------------------------------------------------------------
  rast_stack  <- terra::unwrap(hm$rasters)
  rast_subset <- rast_stack[[layers]]
  val_matrix  <- terra::values(rast_subset, mat = TRUE)   # matrix, NAs kept

  n_total <- nrow(val_matrix)

  #----------------------------------------------------------------------------
  # Per-layer statistics
  #----------------------------------------------------------------------------
  per_layer <- do.call(rbind, lapply(layers, function(lname) {

    v        <- val_matrix[, lname]
    n_na     <- sum(is.na(v))
    n_valid  <- n_total - n_na
    coverage <- n_valid / n_total

    data.frame(
      Layer         = lname,
      Type          = all_info$Type[match(lname, all_info$Layer)],
      N_total       = n_total,
      N_valid       = n_valid,
      N_NA          = n_na,
      Coverage_pct  = round(coverage * 100, 1),
      stringsAsFactors = FALSE
    )

  }))

  rownames(per_layer) <- NULL

  #----------------------------------------------------------------------------
  # Joint completeness; cells with ALL layers present
  #----------------------------------------------------------------------------
  complete_mask <- rowSums(is.na(val_matrix[, layers, drop = FALSE])) == 0
  n_complete    <- sum(complete_mask)
  frac_complete <- n_complete / n_total

  #----------------------------------------------------------------------------
  # Pairwise overlap matrix
  # Entry [i, j] = fraction of cells that have BOTH layer i AND layer j
  #----------------------------------------------------------------------------
  n_layers <- length(layers)
  pairwise <- matrix(NA_real_, nrow = n_layers, ncol = n_layers,
                     dimnames = list(layers, layers))

  for (i in seq_len(n_layers)) {
    for (j in seq_len(n_layers)) {
      if (i == j) {
        pairwise[i, j] <- per_layer$Coverage_pct[i] / 100
      } else {
        both           <- !is.na(val_matrix[, layers[i]]) &
          !is.na(val_matrix[, layers[j]])
        pairwise[i, j] <- sum(both) / n_total
      }
    }
  }

  #----------------------------------------------------------------------------
  # Verdict
  #----------------------------------------------------------------------------
  verdict <- if (frac_complete >= threshold) {
    sprintf(
      "OK; %.1f%% of cells are complete across all %d layers (threshold: %.0f%%).",
      frac_complete * 100, n_layers, threshold * 100
    )
  } else {
    # Find the pair with the lowest overlap to help the user
    pw_off_diag        <- pairwise
    diag(pw_off_diag)  <- NA
    min_idx            <- which(pw_off_diag == min(pw_off_diag, na.rm = TRUE),
                                arr.ind = TRUE)[1, ]
    worst_pair         <- paste(layers[min_idx], collapse = " x ")

    sprintf(
      paste0(
        "WARNING; only %.1f%% of cells are complete across all %d layers ",
        "(threshold: %.0f%%). ",
        "Worst pairwise overlap: %s (%.1f%%). ",
        "Consider dropping or resampling problematic layers."
      ),
      frac_complete * 100, n_layers, threshold * 100,
      worst_pair, min(pw_off_diag, na.rm = TRUE) * 100
    )
  }

  #----------------------------------------------------------------------------
  # Console report
  #----------------------------------------------------------------------------
  if (plot) {

    cat("\n")
    cat(rep("=", 60), "\n", sep = "")
    cat("  hm_check_completeness - Layer Overlap Diagnostic\n")
    cat(rep("=", 60), "\n", sep = "")

    cat("\nPer-layer coverage:\n\n")
    print(per_layer[, c("Layer", "Type", "N_valid", "N_NA", "Coverage_pct")],
          row.names = FALSE)

    cat(sprintf(
      "\nJoint completeness (%d layers): %d / %d cells  =  %.1f%%\n",
      n_layers, n_complete, n_total, frac_complete * 100
    ))

    cat("\nPairwise overlap (fraction of total cells):\n\n")
    print(round(pairwise, 3))

    cat("\nVerdict:\n", verdict, "\n")
    cat(rep("=", 60), "\n\n", sep = "")

  }

  #----------------------------------------------------------------------------
  # Return
  #----------------------------------------------------------------------------
  result <- list(
    per_layer     = per_layer,
    pairwise      = pairwise,
    n_total       = n_total,
    n_complete    = n_complete,
    frac_complete = frac_complete,
    threshold     = threshold,
    verdict       = verdict
  )

  class(result) <- "hm_completeness"

  invisible(result)

}

#==============================================================================
# Check grid alignment of all raster layers
#------------------------------------------------------------------------------
# Uses terra::compareGeom() to verify that all layers share the same CRS,
# extent, resolution and dimensions.
#
# INPUT
#   hm        : hm object
#   tolerance : passed to terra::compareGeom(); extent difference expressed
#               as fraction of resolution that can be ignored
#
# OUTPUT
#   list(
#     status  = "PASS" | "FAIL",
#     issues  = character vector, one line per problem,
#     details = data.frame, one row per layer
#   )
#==============================================================================

#' Check grid alignment of all raster layers
#'
#' Uses \code{terra::compareGeom()} to verify that all layers share the same
#' CRS, extent, resolution, and dimensions. Most useful after loading layers
#' from multiple external files via \code{hm_create_from_raster()}.
#'
#' @param hm        Object of class \code{hm}.
#' @param tolerance Numeric; passed to \code{terra::compareGeom()}. Extent
#'   difference expressed as a fraction of the resolution that can be ignored.
#'   Defaults to \code{NULL} (terra's own default).
#'
#' @return A named list with three elements:
#' \describe{
#'   \item{\code{status}}{One of \code{"PASS"} or \code{"FAIL"}.}
#'   \item{\code{issues}}{Character vector; one message per problem found.
#'     Empty when status is \code{"PASS"}.}
#'   \item{\code{details}}{data.frame with one row per layer and columns
#'     \code{Layer}, \code{CRS}, \code{Xmin}, \code{Xmax}, \code{Ymin},
#'     \code{Ymax}, \code{ResX}, \code{ResY}, \code{Nrow}, \code{Ncol}.}
#' }
#'
#' @export
hm_check_grid_alignment <- function(
    hm,
    tolerance = NULL
) {

  stopifnot(inherits(hm, "hm"))

  rasters <- hm_as_raster(hm)
  n       <- terra::nlyr(rasters)

  issues  <- character(0)

  #----------------------------------------------------------------------------
  # Build per-layer details table (always returned, even on PASS)
  #----------------------------------------------------------------------------
  details <- do.call(
    rbind,
    lapply(seq_len(n), \(i) {
      r   <- rasters[[i]]
      ext <- terra::ext(r)
      res <- terra::res(r)
      data.frame(
        Layer = names(r),
        CRS   = terra::crs(r, proj = FALSE),
        Xmin  = ext[1],
        Xmax  = ext[2],
        Ymin  = ext[3],
        Ymax  = ext[4],
        ResX  = res[1],
        ResY  = res[2],
        Nrow  = terra::nrow(r),
        Ncol  = terra::ncol(r),
        stringsAsFactors = FALSE
      )
    })
  )

  #----------------------------------------------------------------------------
  # compareGeom - compare every layer against layer 1
  # stopOnError = FALSE so we collect all failures rather than stopping
  # messages    = TRUE  so terra tells us what specifically failed
  #----------------------------------------------------------------------------
  ref <- rasters[[1]]

  for (i in seq_len(n)[-1]) {

    ok <- tryCatch(
      terra::compareGeom(
        ref,
        rasters[[i]],
        lyrs        = FALSE,
        crs         = TRUE,
        ext         = TRUE,
        rowcol      = TRUE,
        stopOnError = FALSE,
        messages    = FALSE,
        tolerance   = tolerance
      ),
      error = \(e) FALSE
    )

    if (!ok) {
      issues <- c(
        issues,
        sprintf(
          "Layer '%s' geometry does not match layer '%s'",
          names(rasters[[i]]),
          names(ref)
        )
      )
    }

  }

  #----------------------------------------------------------------------------
  # Return
  #----------------------------------------------------------------------------
  list(
    status  = if (length(issues) == 0) "PASS" else "FAIL",
    issues  = issues,
    details = details
  )

}

#==============================================================================
# Check categorical layers for lookup table consistency
#------------------------------------------------------------------------------
# For every categorical layer in layer_info:
#   1. A lookup table must exist in hm$lookups (keyed on SourceField)
#   2. Every non-NA code in the raster must exist in the lookup (orphaned codes)
#   3. Every code in the lookup must appear in the raster (phantom codes - WARN)
#   4. The lookup must have no NA codes
#
# INPUT
#   hm : hm object
#
# OUTPUT
#   list(
#     status  = "PASS" | "WARN" | "FAIL",
#     issues  = character vector, one line per problem,
#     details = data.frame, one row per categorical layer
#   )
#
# EXAMPLE
#   result <- hm_check_categorical(hm)
#   result$status
#   result$details
#==============================================================================

#' Check categorical layers for lookup table consistency
#'
#' For every categorical layer, verifies that a lookup table exists, that all
#' raster codes are present in the lookup (no orphaned codes), and that all
#' lookup codes appear in the raster (no phantom codes).
#'
#' @param hm Object of class \code{hm}.
#'
#' @return A named list with three elements:
#' \describe{
#'   \item{\code{status}}{One of \code{"PASS"}, \code{"WARN"}, or
#'     \code{"FAIL"}.}
#'   \item{\code{issues}}{Character vector; one message per problem found.
#'     Empty when status is \code{"PASS"}.}
#'   \item{\code{details}}{data.frame with one row per categorical layer and
#'     columns \code{Layer}, \code{SourceField}, \code{Has_Lookup},
#'     \code{NA_Codes}, \code{Orphaned_Codes}, \code{Phantom_Codes},
#'     \code{Status}.}
#' }
#'
#' @export
hm_check_categorical <- function(hm) {

  stopifnot(inherits(hm, "hm"))

  rasters <- hm_as_raster(hm)

  issues  <- character(0)

  #----------------------------------------------------------------------------
  # Identify categorical layers
  #----------------------------------------------------------------------------
  cat_info <- hm$layer_info[
    hm$layer_info$Type == "categorical",
  ]

  #----------------------------------------------------------------------------
  # If no categorical layers exist, return PASS immediately
  #----------------------------------------------------------------------------
  if (nrow(cat_info) == 0) {

    return(
      list(
        status  = "PASS",
        issues  = character(0),
        details = data.frame(
          Layer          = character(0),
          SourceField    = character(0),
          Has_Lookup     = logical(0),
          NA_Codes       = character(0),
          Orphaned_Codes = character(0),
          Phantom_Codes  = character(0),
          Status         = character(0),
          stringsAsFactors = FALSE
        )
      )
    )

  }

  #----------------------------------------------------------------------------
  # Check each categorical layer
  #----------------------------------------------------------------------------
  detail_rows <- vector("list", nrow(cat_info))

  for (i in seq_len(nrow(cat_info))) {

    layer_name   <- cat_info$Layer[i]
    source_field <- cat_info$SourceField[i]

    #--------------------------------------------------------------------------
    # 1. Lookup table present?
    #--------------------------------------------------------------------------
    has_lookup <- source_field %in% names(hm$lookups)

    if (!has_lookup) {

      issues <- c(
        issues,
        sprintf(
          "FAIL - '%s': no lookup table found for SourceField '%s'",
          layer_name,
          source_field
        )
      )

      detail_rows[[i]] <- data.frame(
        Layer          = layer_name,
        SourceField    = source_field,
        Has_Lookup     = FALSE,
        NA_Codes       = NA_character_,
        Orphaned_Codes = NA_character_,
        Phantom_Codes  = NA_character_,
        Status         = "FAIL",
        stringsAsFactors = FALSE
      )

      next

    }

    lut <- hm$lookups[[source_field]]

    #--------------------------------------------------------------------------
    # 2. NA codes in the lookup table?
    #--------------------------------------------------------------------------
    na_codes <- lut$Code[is.na(lut$Code)]

    na_codes_str <- if (length(na_codes) > 0) {
      paste(na_codes, collapse = ", ")
    } else {
      ""
    }

    if (length(na_codes) > 0) {
      issues <- c(
        issues,
        sprintf(
          "FAIL - '%s': lookup table contains NA code(s)",
          layer_name
        )
      )
    }

    #--------------------------------------------------------------------------
    # 3. Extract unique non-NA raster codes
    #--------------------------------------------------------------------------
    raster_values <- terra::values(
      rasters[[layer_name]],
      mat = FALSE
    )

    raster_codes <- sort(
      unique(
        raster_values[!is.na(raster_values)]
      )
    )

    lut_codes <- sort(lut$Code[!is.na(lut$Code)])

    #--------------------------------------------------------------------------
    # 4. Orphaned codes - in raster but not in lookup (FAIL)
    #--------------------------------------------------------------------------
    orphaned <- setdiff(raster_codes, lut_codes)

    orphaned_str <- if (length(orphaned) > 0) {
      paste(orphaned, collapse = ", ")
    } else {
      ""
    }

    if (length(orphaned) > 0) {
      issues <- c(
        issues,
        sprintf(
          "FAIL - '%s': raster contains code(s) not in lookup: %s",
          layer_name,
          orphaned_str
        )
      )
    }

    #--------------------------------------------------------------------------
    # 5. Phantom codes - in lookup but not in raster (WARN)
    #--------------------------------------------------------------------------
    phantom <- setdiff(lut_codes, raster_codes)

    phantom_str <- if (length(phantom) > 0) {
      paste(phantom, collapse = ", ")
    } else {
      ""
    }

    if (length(phantom) > 0) {
      issues <- c(
        issues,
        sprintf(
          "WARN - '%s': lookup contains code(s) not found in raster: %s",
          layer_name,
          phantom_str
        )
      )
    }

    #--------------------------------------------------------------------------
    # Row status - FAIL trumps WARN
    #--------------------------------------------------------------------------
    row_status <- dplyr::case_when(
      !has_lookup              ~ "FAIL",
      length(na_codes)   > 0  ~ "FAIL",
      length(orphaned)   > 0  ~ "FAIL",
      length(phantom)    > 0  ~ "WARN",
      TRUE                    ~ "PASS"
    )

    detail_rows[[i]] <- data.frame(
      Layer          = layer_name,
      SourceField    = source_field,
      Has_Lookup     = TRUE,
      NA_Codes       = na_codes_str,
      Orphaned_Codes = orphaned_str,
      Phantom_Codes  = phantom_str,
      Status         = row_status,
      stringsAsFactors = FALSE
    )

  }

  details <- dplyr::bind_rows(detail_rows)

  #----------------------------------------------------------------------------
  # Overall status - FAIL if any FAIL, WARN if any WARN, else PASS
  #----------------------------------------------------------------------------
  overall_status <- dplyr::case_when(
    any(details$Status == "FAIL") ~ "FAIL",
    any(details$Status == "WARN") ~ "WARN",
    TRUE                          ~ "PASS"
  )

  #----------------------------------------------------------------------------
  # Return
  #----------------------------------------------------------------------------
  list(
    status  = overall_status,
    issues  = issues,
    details = details
  )

}


#==============================================================================
# Top-level validation function
#------------------------------------------------------------------------------
# Runs all hm_check_*() functions and returns a structured validation report.
#
# Checks performed:
#   1. hm_check_grid_alignment()  - CRS, extent, resolution, dimensions
#   2. hm_check_categorical()     - lookup tables, orphaned/phantom codes
#   3. hm_check_completeness()    - per-layer and joint NA coverage
#
# INPUT
#   hm                  : hm object
#   tolerance           : passed to hm_check_grid_alignment()
#   completeness_layers : passed to hm_check_completeness() as `layers`
#   threshold           : passed to hm_check_completeness()
#
# OUTPUT
#   List of class "hm_validation_report":
#   list(
#     valid         = logical(1),
#     overall       = "PASS" | "WARN" | "FAIL",
#     grid          = <check_result>,
#     categorical   = <check_result>,
#     completeness  = <check_result>   # translated from hm_completeness
#   )
#==============================================================================

#' Validate an hm object
#'
#' Runs all available \code{hm_check_*()} functions and returns a structured
#' validation report. The report can be printed for a human-readable summary
#' or inspected programmatically.
#'
#' @param hm                  Object of class \code{hm}.
#' @param tolerance           Numeric; passed to \code{hm_check_grid_alignment()}.
#'   Defaults to \code{NULL}.
#' @param completeness_layers Character vector; passed to
#'   \code{hm_check_completeness()} as \code{layers}. Defaults to \code{NULL}
#'   (all non-helper layers).
#' @param threshold           Numeric (0 - 1); passed to
#'   \code{hm_check_completeness()}. Defaults to \code{0.5}.
#'
#' @return A named list of class \code{hm_validation_report} with elements:
#' \describe{
#'   \item{\code{valid}}{Logical; \code{TRUE} only when overall status is
#'     \code{"PASS"}. WARNs do not set this to \code{FALSE}.}
#'   \item{\code{overall}}{\code{"PASS"}, \code{"WARN"}, or \code{"FAIL"};
#'     worst status across all checks.}
#'   \item{\code{grid}}{Result of \code{hm_check_grid_alignment()}.}
#'   \item{\code{categorical}}{Result of \code{hm_check_categorical()}.}
#'   \item{\code{completeness}}{Translated result of
#'     \code{hm_check_completeness()}, with shared \code{status}/\code{issues}
#'     fields plus the original \code{raw} result attached.}
#' }
#'
#' @seealso \code{\link{hm_check_grid_alignment}},
#'   \code{\link{hm_check_categorical}},
#'   \code{\link{hm_check_completeness}}
#'
#' @export
hm_validate <- function(
    hm,
    tolerance           = NULL,
    completeness_layers = NULL,
    threshold           = 0.5
) {

  stopifnot(inherits(hm, "hm"))

  #----------------------------------------------------------------------------
  # Run all checks
  #----------------------------------------------------------------------------
  grid_result <- hm_check_grid_alignment(
    hm,
    tolerance = tolerance
  )

  cat_result  <- hm_check_categorical(hm)

  comp_raw    <- hm_check_completeness(
    hm,
    layers    = completeness_layers,
    threshold = threshold,
    plot      = FALSE
  )

  #----------------------------------------------------------------------------
  # Translate hm_completeness into shared status/issues contract
  # hm_check_completeness does not return status/issues natively, so we
  # derive them here from frac_complete and threshold
  #----------------------------------------------------------------------------
  comp_status <- if (comp_raw$frac_complete >= threshold) "PASS" else "WARN"

  comp_issues <- if (comp_status == "WARN") {
    sprintf(
      "Joint completeness %.1f%% is below threshold %.0f%%: %s",
      comp_raw$frac_complete * 100,
      threshold * 100,
      comp_raw$verdict
    )
  } else {
    character(0)
  }

  comp_result <- list(
    status  = comp_status,
    issues  = comp_issues,
    details = comp_raw$per_layer,   # reuse per_layer as the details table
    raw     = comp_raw              # full hm_completeness object preserved
  )

  #----------------------------------------------------------------------------
  # Collect all statuses and derive overall
  # Severity order: FAIL > WARN > PASS
  #----------------------------------------------------------------------------
  all_statuses <- c(
    grid_result$status,
    cat_result$status,
    comp_result$status
  )

  overall <- dplyr::case_when(
    any(all_statuses == "FAIL") ~ "FAIL",
    any(all_statuses == "WARN") ~ "WARN",
    TRUE                        ~ "PASS"
  )

  #----------------------------------------------------------------------------
  # Build and return report
  #----------------------------------------------------------------------------
  structure(
    list(
      valid        = overall == "PASS",
      overall      = overall,
      grid         = grid_result,
      categorical  = cat_result,
      completeness = comp_result
    ),
    class = "hm_validation_report"
  )

}

#==============================================================================
# Print method for hm_validation_report
#==============================================================================

#' @export
print.hm_validation_report <- function(x, ...) {

  #----------------------------------------------------------------------------
  # Helper: format a status badge
  #----------------------------------------------------------------------------
  badge <- \(status) sprintf("[%s]", status)

  #----------------------------------------------------------------------------
  # Helper: print one check block with its issues
  #----------------------------------------------------------------------------
  print_check <- \(label, result) {
    cat(sprintf("%-22s %s\n", label, badge(result$status)))
    if (length(result$issues) > 0) {
      for (issue in result$issues) {
        cat(sprintf("  - %s\n", issue))
      }
    }
  }

  #----------------------------------------------------------------------------
  # Header
  #----------------------------------------------------------------------------
  cat("\n")
  cat("hmtools validation report\n")
  cat("=========================\n\n")

  #----------------------------------------------------------------------------
  # One block per check
  #----------------------------------------------------------------------------
  print_check("Grid alignment",  x$grid)
  print_check("Categorical",     x$categorical)
  print_check("Completeness",    x$completeness)

  #----------------------------------------------------------------------------
  # Footer
  #----------------------------------------------------------------------------
  cat("\n")
  cat(rep("-", 30), sep = "")
  cat("\n")
  cat(sprintf("%-22s %s\n", "Overall", badge(x$overall)))

  if (x$valid) {
    cat("All checks passed.\n")
  } else {
    n_issues <- length(x$grid$issues)        +
      length(x$categorical$issues) +
      length(x$completeness$issues)
    cat(sprintf(
      "%d issue(s) found. Inspect report$<check>$issues for details.\n",
      n_issues
    ))
  }

  cat("\n")

  invisible(x)

}

