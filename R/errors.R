# Centralized Error & Warning Format Constants

ERR_INVALID_SF <- "argument `{arg}` must be an 'sf' object"
ERR_MISSING_COLUMN <- "expected column '{col}' in '{name}'"
ERR_EMPTY_GEOMETRY <- "spatial layer '{name}' contains empty or NA geometries"
ERR_DUPLICATE_ID <- "duplicate IDs found in '{name}'"
ERR_INVALID_CRS <- "spatial layer '{name}' must have a valid CRS"
ERR_INVALID_DIST_MATRIX <- "argument `{arg}` must be an 'imumap_dist_matrix' object"
ERR_INVALID_KERNEL <- "unknown decay kernel '{kernel}'; must be one of: {valid}"
ERR_INVALID_KERNEL_OPTIONS <- "argument `{arg}` must be an 'imumap_kernel_options' object"
ERR_INVALID_KERNEL_PARAM <- paste0(
  "unknown parameter(s) {bad} for kernel '{kernel}'; ",
  "valid parameters: {valid}"
)
ERR_UNNAMED_KERNEL_PARAM <- "all kernel parameters must be named"
ERR_INVALID_WEIGHTS <- "argument `{arg}` must be an 'imumap_weights' object"
ERR_NON_NUMERIC_POP <- "target demographic population must be numeric and non-negative"
ERR_MISMATCH_TARGET_IDS <- "target demographic IDs do not match distance matrix target IDs"
ERR_INVALID_ALIGNMENT <- "unknown age alignment method '{method}'"
ERR_MISSING_COVERAGE_COL <- "expected column '{col}' in coverage data"
ERR_TIER_MISSING_NAME <- "allocation tier must have a non-empty 'name'"
ERR_INVALID_TIER <- "argument `{arg}` must be an 'imumap_allocation_tier' object"
ERR_DUPLICATE_TIER_NAME <- "duplicate tier names found: {names}"
ERR_UNASSIGNED_SOURCES <- "{count} source locations were not assigned to any tier"
ERR_OVERLAPPING_TIERS <- "source '{id}' was assigned to multiple tiers"
ERR_SOLVER_UNAVAILABLE <- "package '{pkg}' is required for method '{method}'"

# Canonicalization: spatial
ERR_MISSING_ID <- "missing (NA) IDs found in '{name}'"
ERR_OVERLAPPING_TARGETS <- "{count} pair(s) of target polygons overlap: {pairs}"
ERR_SOURCE_OUTSIDE_TARGET <- "{count} source location(s) fall outside all target polygons: {ids}"
ERR_INVALID_GEOMETRY <- "spatial layer '{name}' contains invalid geometries (see sf::st_is_valid()): {ids}"

# Canonicalization: demographics
ERR_INVALID_DF <- "argument `{arg}` must be a data frame"
ERR_NON_NUMERIC_COUNT <- "source demographic count must be numeric and non-negative"
ERR_INVALID_COVERAGE <- "column 'coverage' in '{name}' must be numeric and between 0 and 1"
ERR_NEGATIVE_AGE_GROUP <- "age groups in '{name}' must be non-negative"
ERR_DUPLICATE_ID_AGE <- "duplicate id/age_group combinations found in '{name}'"
ERR_UNMATCHED_AGE_GROUP <- "source age group(s) not found in target: {groups}"
ERR_SOURCE_EXCEEDS_TARGET <- "source counts exceed target population for age group(s): {groups}"

# Canonicalization: warnings
WARN_COVERAGE_IN_TARGET <- "column 'coverage' found in '{name}'; it will be ignored"
WARN_UNUSED_TARGET_AGE_GROUP <- "target age group(s) not present in source: {groups}"
WARN_INCOMPLETE_AGE_GROUPS <- "{count} target ID(s) have no row for some age groups; add rows with population 0 if those groups are truly empty: {ids}"
WARN_MISSING_VALUES <- "'{name}' contains missing values in column(s): {cols}"

# Canonicalization: geography + demography
ERR_INVALID_GEOGRAPHY <- "argument `{arg}` must be an 'imumap_spatial' object (the output of canonicalize_geography())"
ERR_INVALID_DEMOGRAPHY <- "argument `{arg}` must be an 'imumap_demography' object (the output of canonicalize_demography())"
ERR_NO_GEOMETRY <- "'{name}' has no geometry column; it must be an 'sf' object"
ERR_INVALID_ROLE <- "column 'role' in '{name}' must contain only 'source' and 'target'; found: {values}"
ERR_EMPTY_ROLE <- "'{name}' has no {role} rows"
ERR_GEOMETRY_TYPE <- "{role} geometries must be {expected}; found: {found}"
ERR_ID_MISMATCH <- "{role} IDs differ between geography ({n_geo} IDs) and demography ({n_dem} IDs): {detail}"

#' @title Collapse Values into a Short Display List
#'
#' @description Formats values for error messages, truncating long lists.
#'
#' @param x Vector of values to display.
#' @param max_n Maximum number of values to show before truncating.
#' @return Character scalar, e.g. "'a', 'b', 'c' (and 12 more)".
#' @keywords internal
#' @noRd
fmt_list <- function(x, max_n = 5L) {
  x <- unique(as.character(x))
  shown <- paste0("'", utils::head(x, max_n), "'", collapse = ", ")
  if (length(x) > max_n) {
    shown <- paste0(shown, " (and ", length(x) - max_n, " more)")
  }
  shown
}

#' @title Format String with Named Variables
#'
#' @description Substitutes named variable placeholders in message templates.
#'
#' @param template Character string with `{var}` placeholders.
#' @param ... Named arguments to substitute into `template`.
#' @return Formatted character scalar.
#' @keywords internal
#' @noRd
fmt_msg <- function(template, ...) {
  args <- list(...)
  res <- template
  for (nm in names(args)) {
    val <- as.character(args[[nm]])
    res <- gsub(paste0("\\{", nm, "\\}"), val, res)
  }
  res
}

#' @title Signal Formatted Error If Condition is Met
#'
#' @description Throws a structured error with formatted message if `cond` is `TRUE`.
#'
#' @param cond Logical scalar condition to check.
#' @param template Error message template with `{var}` placeholders.
#' @param ... Named values for placeholders.
#' @param class Custom error class.
#' @keywords internal
#' @noRd
stop_fmt_if <- function(cond, template, ..., class = "imumap_error") {
  if (isTRUE(cond)) {
    msg <- fmt_msg(template, ...)
    err <- structure(
      list(message = msg, call = NULL),
      class = unique(c(class, "imumap_error", "error", "condition"))
    )
    stop(err)
  }
}

#' @title Signal Formatted Warning If Condition is Met
#'
#' @description Signals a structured warning with formatted message if `cond` is `TRUE`.
#'
#' @param cond Logical scalar condition to check.
#' @param template Warning message template with `{var}` placeholders.
#' @param ... Named values for placeholders.
#' @param class Custom warning class.
#' @keywords internal
#' @noRd
warn_fmt_if <- function(cond, template, ..., class = "imumap_warning") {
  if (isTRUE(cond)) {
    msg <- fmt_msg(template, ...)
    w <- structure(
      list(message = msg, call = NULL),
      class = unique(c(class, "imumap_warning", "warning", "condition"))
    )
    warning(w)
  }
}
