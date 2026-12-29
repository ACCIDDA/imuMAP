# Centralized Error & Warning Format Constants

ERR_INVALID_SF <- "argument `{arg}` must be an 'sf' object"
ERR_MISSING_COLUMN <- "expected column '{col}' in '{name}'"
ERR_EMPTY_GEOMETRY <- "spatial layer '{name}' contains empty or NA geometries"
ERR_DUPLICATE_ID <- "duplicate IDs found in '{name}'"
ERR_INVALID_CRS <- "spatial layer '{name}' must have a valid CRS"
ERR_INVALID_KERNEL <- "unknown decay kernel '{kernel}'; must be one of: {valid}"
ERR_INVALID_KERNEL_OPTIONS <- "argument `{arg}` must be an 'imumap_kernel_options' object"
ERR_INVALID_KERNEL_PARAM <- paste0(
  "unknown parameter(s) {bad} for kernel '{kernel}'; ",
  "valid parameters: {valid}"
)
ERR_UNNAMED_KERNEL_PARAM <- "all kernel parameters must be named"
ERR_INVALID_WEIGHTS <- "argument `{arg}` must be an 'imumap_weights' object"
ERR_INVALID_ALIGNMENT <- "unknown age alignment method '{method}'"
ERR_TIER_MISSING_NAME <- "allocation tier must have a non-empty 'name'"
ERR_INVALID_TIER <- "argument `{arg}` must be an 'imumap_allocation_tier' object"
ERR_DUPLICATE_TIER_NAME <- "duplicate tier names found: {names}"
ERR_UNASSIGNED_SOURCES <- "{count} source locations were not assigned to any tier"
ERR_OVERLAPPING_TIERS <- "source '{id}' was assigned to multiple tiers"
ERR_SOLVER_UNAVAILABLE <- "package '{pkg}' is required for method '{method}'"

# Canonicalization: spatial
ERR_MISSING_ID <- "missing (NA) IDs found in '{name}'"
ERR_OVERLAPPING_POLYGONS <- "{count} pair(s) of {name} polygons overlap: {pairs:list}"
ERR_SOURCE_OUTSIDE_TARGET <- paste(
  "{count} source location(s) fall outside all target polygons: {ids:list}"
)
ERR_INVALID_GEOMETRY <- paste(
  "spatial layer '{name}' contains invalid (e.g. self-intersecting)",
  "geometries (see sf::st_is_valid()): {ids:list}"
)
ERR_NO_ROWS <- "spatial layer '{name}' has no rows"
ERR_INVALID_ID_TYPE <- paste(
  "column 'id' in '{name}' must be an atomic vector of a single type;",
  "found: {found}"
)
ERR_MIXED_GEOMETRY <- paste(
  "spatial layer '{name}' mixes geometry kinds; use only points or only",
  "polygons, found: {found:list}"
)
ERR_MULTIPLE_FAILURES <- "{context} found {count} problem(s):\n{failures:bullets}"

# Canonicalization: demographics
ERR_ID_TYPE_MISMATCH <- paste(
  "column 'id' in '{name}' has type '{found}', but the geography's {name}",
  "IDs have type '{expected}'"
)
ERR_INVALID_DF <- "argument `{arg}` must be a data frame"
ERR_INVALID_POPULATION <- "column 'population' in '{name}' must be numeric and non-negative"
ERR_INVALID_COVERAGE <- "column 'coverage' in '{name}' must be numeric and between 0 and 1"
ERR_MISSING_COVERAGE <- paste(
  "column 'coverage' in '{name}' must not have missing values; missing for",
  "ID(s): {ids:list}"
)
ERR_INVALID_AGE_BANDS <- paste(
  "columns 'age_min' and 'age_max' in '{name}' must be numeric, with",
  "'age_min' non-negative and 'age_max' greater than 'age_min'"
)
ERR_MISSING_AGE_MIN <- "column 'age_min' in '{name}' must not have missing values"
ERR_DUPLICATE_ID_AGE <- "duplicate id/age band combinations found in '{name}'"
ERR_AGE_OVERLAP <- "age bands overlap within location(s) in '{name}': {ids:list}"
ERR_AGE_GAP <- "age bands leave gaps within location(s) in '{name}': {ids:list}"
ERR_AGE_RANGE_MISMATCH <- "locations in '{name}' cover different age ranges: {ranges:list}"
ERR_AGE_BREAKDOWN_MISMATCH <- paste(
  "locations in '{name}' use {count} different age band breakdowns; all",
  "locations must share one"
)
ERR_SOURCE_NOT_COVERING_TARGET <- paste(
  "source age range {source_range} must cover target age range",
  "{target_range}"
)
ERR_SOURCE_EXCEEDS_TARGET <- paste(
  "source population exceeds target population for age band(s): {groups:list}"
)

# Canonicalization: warnings
MSG_IGNORED_TARGET_COLUMN <- "column '{col}' found in '{name}'; it will be ignored"
MSG_SPLIT_SOURCE_BANDS <- paste(
  "splitting source age band(s) {groups:list} at the target band boundaries:",
  "populations are divided in proportion to age span, coverage is kept, and ages",
  "outside the target age range are dropped"
)
ERR_VARYING_COLUMNS <- paste(
  "column(s) in '{name}' must have one value per location:",
  "{cols:list}"
)
MSG_MISSING_VALUES <- "'{name}' contains missing values in column(s): {cols:all}"

# Canonicalization: geography as the reference for demography
ERR_INVALID_GEOGRAPHY <- paste(
  "argument `{arg}` must be an 'imumap_geography' object (the output of",
  "canonicalize_geography()) or a list with elements 'source' and 'target'"
)
ERR_INVALID_DEMOGRAPHY <- paste(
  "argument `{arg}` must be an 'imumap_demography' object (the output of",
  "canonicalize_demography()) or a list with elements 'source' and 'target'"
)
ERR_MULTIPOINT_GEOMETRY <- paste(
  "'{name}' contains multipoint geometries: {ids:list}; split each into",
  "single points with their own IDs, and divide any counts between them"
)
ERR_GEOMETRY_TYPE <- "{role} geometries must be {expected}; found: {found:list}"
ERR_DEMOGRAPHY_MISSING_IDS <- paste(
  "{count} geography ID(s) have no rows in '{name}': {ids:list}"
)
MSG_DROPPED_DEMOGRAPHY_IDS <- paste(
  "dropping rows for {count} ID(s) in '{name}' that are not in the",
  "geography: {ids:list}"
)

MSG_MULTIPART_TARGETS <- paste(
  "{count} target feature(s) have more than one polygon part: {ids:list};",
  "later steps split each into its polygons and divide its population",
  "between them in proportion to area; to avoid this warning or divide the",
  "population differently, split these multipolygons (and their demographic",
  "data) into separate features with their own IDs before canonicalization"
)
MSG_DROPPED_SOURCE_AGE_BANDS <- paste(
  "dropping {count} source row(s) with age bands outside the target age",
  "range {target_range}: {bands:list}"
)
MSG_FILLED_AGE_MAX <- paste(
  "{count} row(s) in '{name}' have no 'age_max'; using 'age_min' + 1"
)
MSG_TRANSFORMED_SOURCE_CRS <- paste(
  "transforming source geometries from CRS '{from}' to the target CRS '{to}'"
)

# Allocation options and projection
ERR_INVALID_OPTIONS <- "argument `{arg}` must be an 'imumap_options' object"
ERR_INVALID_MAX_DISTANCE <- "`max_distance` must be a single non-negative number"
ERR_INVALID_FLAG <- "`{arg}` must be TRUE or FALSE"
ERR_NOT_IMPLEMENTED <- "`{fn}()` is not implemented yet"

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

#' @title Format One Value for a Message Placeholder
#'
#' @description Formats `x` as its placeholder `spec` asks. Callers pass raw
#'   values; the template decides how they display. Specs:
#'   - none: values joined with commas, for scalars like counts and names.
#'   - `list`: a compact quoted list, truncated after five values.
#'   - `all`: a quoted list that is never truncated.
#'   - `bullets`: one `* ` line per value, never truncated or quoted.
#'
#' @param x vector of values to display.
#' @param spec string naming the format, or `""` for none.
#'
#' @return a character scalar.
#' @keywords internal
#' @noRd
fmt_value <- function(x, spec) {
  if (spec == "list") {
    fmt_list(x)
  } else if (spec == "all") {
    fmt_list(x, max_n = Inf)
  } else if (spec == "bullets") {
    paste0("* ", x, collapse = "\n")
  } else {
    toString(x)
  }
}

#' @title Format String with Named Variables
#'
#' @description Substitutes named placeholders in message templates.
#'   A placeholder is `{name}`, or `{name:spec}` to pick a format (see
#'   `fmt_value()`). Placeholders without a matching argument stay as
#'   written.
#'
#' @param template Character string with `{var}` placeholders.
#' @param ... Named arguments to substitute into `template`.
#' @return Formatted character scalar.
#' @keywords internal
#' @noRd
fmt_msg <- function(template, ...) {
  args <- list(...)
  pattern <- "\\{([A-Za-z_][A-Za-z0-9_]*)(?::([a-z]+))?\\}"
  hits <- gregexpr(pattern, template, perl = TRUE)
  tokens <- regmatches(template, hits)[[1]]
  if (length(tokens) == 0) {
    return(template)
  }
  filled <- vapply(
    tokens,
    function(tok) {
      parts <- regmatches(tok, regexec(pattern, tok, perl = TRUE))[[1]]
      if (parts[2] %in% names(args)) {
        fmt_value(args[[parts[2]]], parts[3])
      } else {
        tok
      }
    },
    character(1)
  )
  regmatches(template, hits) <- list(unname(filled))
  template
}

#' @title Signal Formatted Error If Condition is Met
#'
#' @description Throws a structured error with formatted message if `cond` is `TRUE`.
#'
#' @param cond Logical scalar condition to check.
#' @param template Error message template with `{var}` placeholders.
#' @param ... Named values for placeholders. Pass raw values; placeholders
#'   format them (see `fmt_value()`). The condition keeps them in `fields`.
#' @param class Custom error class.
#'
#' @return `FALSE`, invisibly, when `cond` is not `TRUE`; otherwise this
#'   signals an error and does not return.
#' @keywords internal
#' @noRd
stop_fmt_if <- function(cond, template, ..., class = "imumap_error") {
  if (isTRUE(cond)) {
    msg <- fmt_msg(template, ...)
    err <- structure(
      list(message = msg, call = NULL, fields = list(...)),
      class = unique(c(class, "imumap_error", "error", "condition"))
    )
    stop(err)
  }
  invisible(FALSE)
}

#' @title Record a Formatted Failure If Condition is Met
#'
#' @description Appends the formatted `template` to `failures` when `cond` is
#'   `TRUE`, so a validator can report every failing check in a stage
#'   together with a final `stop_fmt_if()` on the collected failures.
#'
#' @param failures character vector of failure messages so far.
#' @param cond logical scalar condition to check.
#' @param template message template with `{var}` placeholders.
#' @param ... named values for placeholders.
#'
#' @return a character vector, `failures` with any new message appended.
#' @keywords internal
#' @noRd
add_failure_if <- function(failures, cond, template, ...) {
  if (isTRUE(cond)) c(failures, fmt_msg(template, ...)) else failures
}

#' @title Signal Formatted Message If Condition is Met
#'
#' @description Signals a structured message with formatted text if `cond`
#'   is `TRUE`.
#'
#' @param cond Logical scalar condition to check.
#' @param template Message template with `{var}` placeholders.
#' @param ... Named values for placeholders.
#' @param class Custom message class.
#'
#' @return a logical scalar, invisibly: `TRUE` if the message was signaled,
#'   so callers can take further action only when it was.
#' @keywords internal
#' @noRd
inform_fmt_if <- function(cond, template, ..., class = "imumap_message") {
  if (isTRUE(cond)) {
    msg <- fmt_msg(template, ...)
    m <- structure(
      list(message = paste0(msg, "\n"), call = NULL, fields = list(...)),
      class = unique(c(class, "imumap_message", "message", "condition"))
    )
    message(m)
  }
  invisible(isTRUE(cond))
}

#' @title Signal Formatted Warning If Condition is Met
#'
#' @description Signals a structured warning with formatted message if `cond` is `TRUE`.
#'
#' @param cond Logical scalar condition to check.
#' @param template Warning message template with `{var}` placeholders.
#' @param ... Named values for placeholders.
#' @param class Custom warning class.
#'
#' @return a logical scalar, invisibly: `TRUE` if the warning was signaled,
#'   so callers can take further action only when it was.
#' @keywords internal
#' @noRd
warn_fmt_if <- function(cond, template, ..., class = "imumap_warning") {
  if (isTRUE(cond)) {
    msg <- fmt_msg(template, ...)
    w <- structure(
      list(message = msg, call = NULL, fields = list(...)),
      class = unique(c(class, "imumap_warning", "warning", "condition"))
    )
    warning(w)
  }
  invisible(isTRUE(cond))
}
