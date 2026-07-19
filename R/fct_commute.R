# =============================================================================
# fct_commute.R -- derivations, privacy guards, and shared constants
# =============================================================================
#
# Purpose : The small transformations and validation helpers the pipeline reuses
#           across steps: age-band and funding-group recodes, the small-cell
#           suppression rule that gates every public release, the direct-
#           identifier guard, and a safe weighted mean. Also defines the three
#           study-wide constants (seed, minimum public cell, projected CRS).
#
# Paper   : Lee (2026), "How far do subsidized families travel to child care?
#           Excess commuting in Alabama's child care subsidy system."
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
#
# Contents:
#   Constants          P03_SEED, P03_MIN_PUBLIC_CELL, P03_PROJECTED_CRS
#   derive_age_band()  four-band child age (infant / toddler / preschool / school)
#   derive_age_band_3()three-band variant (infant+toddler collapsed)
#   derive_funding_group() eleven DHR funding types -> six analytic groups
#   suppress_small_cells() blank aggregates with n < threshold (disclosure rule)
#   assert_no_direct_identifiers() stop if any PII column survived a transform
#   weighted_mean_safe() weighted mean tolerant of non-finite / zero weights
# =============================================================================

# Study-wide constants ------------------------------------------------------
P03_SEED <- 20260715L            # single global seed for every randomized step
P03_MIN_PUBLIC_CELL <- 10L       # cells with fewer children are suppressed
P03_PROJECTED_CRS <- 26930L      # NAD83 / Alabama West (metres); planar work

#' Four-band child age at service.
#'
#' Left-closed bins at 1, 3, and 6 years, matching the paper's age strata.
#' @param age_years Numeric vector of ages in years.
#' @return An ordered factor with four levels.
derive_age_band <- function(age_years) {
  cut(
    age_years,
    breaks = c(-Inf, 1, 3, 6, Inf),
    right = FALSE,
    labels = c("Infant (<1)", "Toddler (1-<3)",
               "Preschool (3-<6)", "School-age (6+)")
  )
}

#' Three-band child age (infant and toddler collapsed).
#'
#' Used where age-specific licensed capacity is not separable below age 3.
#' @param age_years Numeric vector of ages in years.
#' @return A factor with three levels.
derive_age_band_3 <- function(age_years) {
  cut(
    age_years,
    breaks = c(-Inf, 3, 6, Inf),
    right = FALSE,
    labels = c("Infant/toddler (0-<3)", "Preschool (3-<6)",
               "School-age (6+)")
  )
}

#' Collapse DHR funding types into six analytic groups.
#'
#' "At Risk (Teen Parent)" is folded into "At Risk"; anything unrecognised
#' becomes "Other". The returned factor fixes the reporting order.
#' @param funding_type Character/factor of source funding-type labels.
#' @return A factor with six ordered levels.
derive_funding_group <- function(funding_type) {
  value <- as.character(funding_type)
  out <- ifelse(
    value %in% c("At Risk", "At Risk (Teen Parent)"), "At Risk",
    ifelse(value == "Protective Services", "Protective Services",
    ifelse(value == "Foster Care", "Foster Care",
    ifelse(value == "JOBS", "JOBS",
    ifelse(value == "Early Head Start", "Early Head Start", "Other")))))
  factor(
    out,
    levels = c("At Risk", "Protective Services", "Foster Care", "JOBS",
               "Early Head Start", "Other")
  )
}

#' Suppress small cells before public release.
#'
#' Any row whose count is missing or below `threshold` has its numeric value
#' columns set to NA and is flagged in a new `suppressed` column. This is the
#' disclosure rule applied to every aggregate the package releases.
#'
#' @param data A data frame of aggregates.
#' @param count_col Name of the count column (default "n").
#' @param threshold Minimum releasable cell size (default P03_MIN_PUBLIC_CELL).
#' @param value_cols Columns to blank when suppressed; default = all numeric
#'   columns except the count column.
#' @return `data` with suppressed values blanked and a `suppressed` flag added.
suppress_small_cells <- function(data, count_col = "n",
                                 threshold = P03_MIN_PUBLIC_CELL,
                                 value_cols = NULL) {
  if (!count_col %in% names(data)) {
    stop("Count column not found: ", count_col, call. = FALSE)
  }
  suppressed <- is.na(data[[count_col]]) | data[[count_col]] < threshold
  if (is.null(value_cols)) {
    value_cols <- setdiff(names(data), count_col)
    value_cols <- value_cols[vapply(data[value_cols], is.numeric, logical(1))]
  }
  for (column in intersect(value_cols, names(data))) {
    data[[column]][suppressed] <- NA
  }
  data$suppressed <- suppressed
  data
}

#' Fail if any direct-identifier column survived a transformation.
#'
#' A defence-in-depth check run before objects are aggregated or written: the
#' presence of any name/address/id column is a hard error, not a warning.
#' @param data A data frame about to be summarised or released.
#' @return TRUE invisibly when clean; otherwise stops.
assert_no_direct_identifiers <- function(data) {
  forbidden <- c(
    "parent_dob", "family_address", "case_id", "child_dob",
    "provider_name", "provider_address", "random_parent_id",
    "random_child_id", "facility_name", "facility_address",
    "license_number", "phone_number", "director_name", "contact_person",
    "parent_name", "child_name"
  )
  found <- intersect(names(data), forbidden)
  if (length(found)) {
    stop("Direct-identifier columns remain: ", paste(found, collapse = ", "),
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Weighted mean that ignores non-finite values and non-positive weights.
#'
#' @param x Numeric values.
#' @param weights Non-negative weights, same length as `x`.
#' @return The weighted mean over valid entries, or NA if none are valid.
weighted_mean_safe <- function(x, weights) {
  keep <- is.finite(x) & is.finite(weights) & weights > 0
  if (!any(keep)) return(NA_real_)
  stats::weighted.mean(x[keep], weights[keep])
}
