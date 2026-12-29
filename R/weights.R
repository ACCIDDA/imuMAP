#' @title Calculate Single-Pass Allocation Weights
#'
#' @description Combines pairwise source-to-target distances, target
#'   populations, and distance decay kernels into a row-normalized allocation
#'   weights matrix mapping sources to targets. An internal step of
#'   [reproject()]; relies on the canonical invariants and validated options.
#'
#' @param geography an `imumap_geography` object from
#'   [canonicalize_geography()].
#' @param demography an `imumap_demography` object canonicalized against
#'   `geography` by [canonicalize_demography()].
#' @param options an `imumap_options` object from [imumap_options()].
#' @param parts the list returned by `split_geography()` with populations
#'   set (see `split_inputs()`), holding the populations that weight the
#'   targets (default: from `geography` and `demography`).
#' @param dist_matrix an `imumap_dist_matrix` from `calc_part_distances()`
#'   for `parts`, which may be computed once and shared across demographies
#'   of the same geography (default: computed from `parts`).
#'
#' @return an `imumap_weights` object, a list with elements:
#'   - `weights`: the source-by-target weights matrix; each row sums to 1, or
#'     to 0 for a source with no eligible target.
#'   - `source_ids`, `target_ids`: character vectors of row and column IDs.
#'   - `normalized`: `TRUE`.
#'   - `kernel_options`: the kernel configuration used.
#'
#' @keywords internal
#' @noRd
calc_allocation_weights <- function(
  geography,
  demography,
  options,
  parts = split_inputs(geography, demography),
  dist_matrix = calc_part_distances(parts, options)
) {
  kernel_options <- options$kernel_options

  d <- dist_matrix$matrix
  src_ids <- dist_matrix$source_ids

  w <- kernel_weights(d, kernel_options)

  # Scale each target column by its population
  w <- sweep(w, 2, parts$target_population, "*")

  # Normalize each source row to sum to 1
  row_sums <- rowSums(w)
  row_sums[row_sums == 0] <- 1 # Prevent division by zero
  w <- w / row_sums

  # Sum the weights of each feature's polygon parts
  w <- collapse_parts(w, parts)

  if (isTRUE(options$sparse)) {
    w_mat <- Matrix::Matrix(w, sparse = TRUE)
  } else {
    w_mat <- w
  }

  structure(
    list(
      weights = w_mat,
      source_ids = src_ids,
      target_ids = parts$target_units,
      normalized = TRUE,
      kernel_options = kernel_options
    ),
    class = "imumap_weights"
  )
}

#' @title Print Allocation Weights Summary
#'
#' @description Prints a concise summary of an `imumap_weights` object.
#'
#' @param x An `imumap_weights` object.
#' @param ... Additional arguments passed to print methods.
#'
#' @return The object `x`, invisibly.
#' @keywords internal
#' @noRd
#' @export
print.imumap_weights <- function(x, ...) {
  cat(
    "<imumap_weights>\n",
    "Sources:    ",
    length(x$source_ids),
    "\n",
    "Targets:    ",
    length(x$target_ids),
    "\n",
    "Normalized: ",
    x$normalized,
    "\n",
    "Format:     ",
    class(x$weights)[1],
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @title Dimensions of Allocation Weights
#'
#' @description Returns the dimensions of the underlying spatial allocation weights matrix.
#'
#' @param x An `imumap_weights` object.
#' @return Integer vector of length 2.
#' @keywords internal
#' @noRd
#' @export
dim.imumap_weights <- function(x) {
  dim(x$weights)
}

#' @title Apply One or Several Distance Kernels
#'
#' @description Turns distances into decay weights with a single kernel, or
#'   with a named list of kernels whose names are regular expressions matched
#'   against source IDs.
#'
#' @param d a numeric source-by-target distance matrix.
#' @param kernel_options the `kernel_options` element of validated options.
#'
#' @return a numeric matrix of weights with the shape of `d`.
#' @keywords internal
#' @noRd
kernel_weights <- function(d, kernel_options) {
  if (inherits(kernel_options, "imumap_kernel_options")) {
    w <- apply_kernel(d, kernel_options)
  } else if (is.list(kernel_options)) {
    # Heterogeneous kernel list per source type / id
    w <- matrix(0, nrow = nrow(d), ncol = ncol(d), dimnames = dimnames(d))
    for (nm in names(kernel_options)) {
      matching_rows <- which(rownames(d) == nm | grepl(nm, rownames(d)))
      if (length(matching_rows) > 0) {
        k_opt <- kernel_options[[nm]]
        w[matching_rows, ] <- apply_kernel(
          d[matching_rows, , drop = FALSE],
          k_opt
        )
      }
    }
  }

  w
}
