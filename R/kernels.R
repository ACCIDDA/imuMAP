ERR_INVALID_KERNEL_ARG <- "`{arg}` must be {expected}"
ERR_INVALID_BOUNDARY <- paste(
  "`boundary` must be NULL, or an 'sf' or 'sfc' object with a CRS and valid,",
  "non-empty polygons"
)
ERR_GENERIC_BOUNDARY_ROWS <- paste(
  "`boundary` has {count} polygons and no 'source.id' column; give one polygon",
  "(e.g. from sf::st_union()), or add 'source.id' to say which sources use each"
)

#' @title Distance Kernels
#'
#' @description A kernel says how strongly a source favors each target it may
#'   reach, and how far it may reach. [rule()] pairs a kernel with a filter.
#'
#' @param beta a positive number, the power of distance (default: 2).
#' @param min_dist a positive number, the shortest distance used, so that very
#'   close targets do not take all the weight (default: 1).
#' @param decay_rate a positive number, the rate of exponential decay per unit
#'   of distance.
#' @param max_distance a non-negative number, the farthest a source reaches
#'   (default: `Inf`).
#' @param boundary `NULL`, or an [`sf`][sf::sf] or `sfc` object of polygons
#'   with a CRS that limits where sources reach: either one polygon that
#'   applies to every source, or an `sf` object with a column `source.id` and,
#'   for each source, its polygon or polygons (default: `NULL`).
#' @param min_area_share a number from 0 to 0.5: where `boundary` cuts off less
#'   than this share of a target's area, the fragment is ignored (default:
#'   0.01).
#'
#' @details
#'   Distances run from each source point to the centroid of each target, in
#'   the units of the target's coordinate reference system.
#'
#'   - `gravity()`: weight `1 / max(d, min_dist)^beta`.
#'   - `uniform()`: the same weight for every target in reach.
#'   - `exponential()`: weight `exp(-decay_rate * d)`.
#'
#'   A `boundary` cuts target polygons that straddle it. [reproject()] divides
#'   a cut target's population between its pieces in proportion to area, which
#'   assumes people are spread evenly within the target.
#'
#' @return an `imumap_kernel` object, a list of the kernel's name and settings.
#'
#' @examples
#' gravity()
#' uniform(max_distance = 30000)
#'
#' @rdname kernels
#' @export
gravity <- function(
  beta = 2,
  min_dist = 1,
  max_distance = Inf,
  boundary = NULL,
  min_area_share = 0.01
) {
  check_positive(beta, "beta")
  check_positive(min_dist, "min_dist")
  new_kernel(
    "gravity",
    list(beta = beta, min_dist = min_dist),
    max_distance,
    boundary,
    min_area_share
  )
}

#' @rdname kernels
#' @export
uniform <- function(
  max_distance = Inf,
  boundary = NULL,
  min_area_share = 0.01
) {
  new_kernel("uniform", list(), max_distance, boundary, min_area_share)
}

#' @rdname kernels
#' @export
exponential <- function(
  decay_rate,
  max_distance = Inf,
  boundary = NULL,
  min_area_share = 0.01
) {
  check_positive(decay_rate, "decay_rate")
  new_kernel(
    "exponential",
    list(decay_rate = decay_rate),
    max_distance,
    boundary,
    min_area_share
  )
}

#' @title Check a Kernel Parameter Is a Positive Number
#'
#' @description Errors unless `x` is a single positive, finite number.
#'
#' @param x the value to check.
#' @param arg string naming the argument.
#'
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
check_positive <- function(x, arg) {
  stop_fmt_if(
    !is.numeric(x) || length(x) != 1 || !is.finite(x) || x <= 0,
    ERR_INVALID_KERNEL_ARG,
    arg = arg,
    expected = "a positive number"
  )
  invisible(NULL)
}

#' @title Construct a Kernel
#'
#' @description Checks the settings every kernel shares.
#'
#' @param name string naming the kernel.
#' @param params list of the kernel's own, already checked, parameters.
#' @inheritParams gravity
#'
#' @return an `imumap_kernel` object.
#' @keywords internal
#' @noRd
new_kernel <- function(name, params, max_distance, boundary, min_area_share) {
  stop_fmt_if(
    !is.numeric(max_distance) ||
      length(max_distance) != 1 ||
      is.na(max_distance) ||
      max_distance < 0,
    ERR_INVALID_KERNEL_ARG,
    arg = "max_distance",
    expected = "a non-negative number"
  )
  stop_fmt_if(
    !is.numeric(min_area_share) ||
      length(min_area_share) != 1 ||
      is.na(min_area_share) ||
      min_area_share < 0 ||
      min_area_share > 0.5,
    ERR_INVALID_KERNEL_ARG,
    arg = "min_area_share",
    expected = "a number from 0 to 0.5"
  )
  if (!is.null(boundary)) {
    check_boundary(boundary)
  }
  structure(
    list(
      name = name,
      params = params,
      max_distance = max_distance,
      boundary = boundary,
      min_area_share = min_area_share
    ),
    class = "imumap_kernel"
  )
}

#' @title Weigh Distances With a Kernel
#'
#' @description Applies the kernel's decay function; the distance cutoff and
#'   boundary are eligibility, applied elsewhere.
#'
#' @param kernel an `imumap_kernel` object.
#' @param d a numeric matrix of distances.
#'
#' @return a numeric matrix of weights with the shape of `d`.
#' @keywords internal
#' @noRd
kernel_weight <- function(kernel, d) {
  switch(
    kernel$name,
    gravity = 1 / pmax(d, kernel$params$min_dist)^kernel$params$beta,
    uniform = array(1, dim(d), dimnames(d)),
    exponential = exp(-kernel$params$decay_rate * d)
  )
}

#' @title Print a Kernel
#'
#' @description Prints a kernel's name and settings on one line.
#'
#' @param x an `imumap_kernel` object.
#' @param ... ignored.
#'
#' @return `x`, invisibly.
#' @export
print.imumap_kernel <- function(x, ...) {
  cat(format_kernel(x), "\n", sep = "")
  invisible(x)
}

#' @title Format a Kernel
#'
#' @description Writes a kernel as the call that would make it.
#'
#' @param x an `imumap_kernel` object.
#'
#' @return a string.
#' @keywords internal
#' @noRd
format_kernel <- function(x) {
  args <- c(
    sprintf("%s = %s", names(x$params), vapply(x$params, format, character(1))),
    if (is.finite(x$max_distance)) paste("max_distance =", x$max_distance),
    if (!is.null(x$boundary)) "boundary = <polygons>"
  )
  paste0(x$name, "(", paste(args, collapse = ", "), ")")
}
