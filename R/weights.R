#' @title Calculate Spatial Allocation Weights Matrix
#'
#' @description Combines pairwise source-to-target distances, target
#'   populations, and distance decay kernels into an allocation weights matrix
#'   mapping sources to targets. Distances run from each source point to each
#'   target polygon's centroid, in the CRS that [canonicalize_geography()]
#'   harmonized.
#'
#' @param geodemo an `imumap_geodemo` object from [canonicalize_geodemo()].
#' @param kernel_options an `imumap_kernel_options` object, or a named list of
#'   them whose names are regular expressions matched against source IDs
#'   (default: `kernel_options("gravity")`).
#' @param max_distance numeric global distance cutoff in CRS units; sources
#'   get no weight on targets farther away (default: `Inf`).
#' @param eligibility an `imumap_eligibility_rule`, an
#'   `imumap_eligibility_rules` rule set, a predicate function
#'   `f(source, target)`, a logical source-by-target matrix, or `NULL` for no
#'   constraint (default: `NULL`).
#' @param weight_by_population logical; should weights scale with each
#'   target's population, summed over the source age groups? (default: `TRUE`)
#' @param normalize logical; should each source row sum to 1? (default: `TRUE`)
#' @param sparse logical; should the weights be stored as a sparse
#'   `dgCMatrix`? (default: `TRUE`)
#'
#' @return an `imumap_weights` object, a list with elements:
#'   - `weights`: the source-by-target weights matrix.
#'   - `source_ids`, `target_ids`: character vectors of row and column IDs.
#'   - `normalized`: whether rows were normalized.
#'   - `kernel_options`: the kernel configuration used.
#'
#' @examples
#' square <- function(x0, y0, x1, y1) {
#'   sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
#' }
#' src <- sf::st_sf(
#'   id = c("s1", "s2"),
#'   geometry = sf::st_sfc(sf::st_point(c(1, 1)), sf::st_point(c(3, 1)), crs = 3857)
#' )
#' tgt <- sf::st_sf(
#'   id = c("c1", "c2"),
#'   geometry = sf::st_sfc(square(0, 0, 2, 2), square(2, 0, 4, 2), crs = 3857)
#' )
#' dem <- canonicalize_demography(
#'   data.frame(id = c("s1", "s2"), age_group = 5, count = c(40, 60), coverage = 0.9),
#'   data.frame(id = c("c1", "c2"), age_group = 5, population = c(100, 250))
#' )
#' gd <- canonicalize_geodemo(canonicalize_geography(src, tgt), dem)
#'
#' w <- calc_allocation_weights(gd) # default gravity kernel
#'
#' # A list of kernel options, matched to source IDs by regular expression
#' w <- calc_allocation_weights(
#'   gd,
#'   kernel_options = list(
#'     "." = kernel_options("power", list(power = 2)), # all sources
#'     "^s2$" = kernel_options("uniform") # source s2
#'   )
#' )
#'
#' @importFrom stats setNames
#' @export
calc_allocation_weights <- function(
  geodemo,
  kernel_options = imuMAP::kernel_options("gravity"),
  max_distance = Inf,
  eligibility = NULL,
  weight_by_population = TRUE,
  normalize = TRUE,
  sparse = TRUE
) {
  stop_fmt_if(
    !inherits(geodemo, "imumap_geodemo"),
    ERR_INVALID_GEODEMO,
    arg = "geodemo"
  )

  parts <- split_geodemo(geodemo)
  dist_matrix <- calc_distance_matrix(
    parts$source,
    parts$target,
    max_distance = max_distance,
    eligibility = eligibility
  )

  d <- dist_matrix$matrix
  src_ids <- dist_matrix$source_ids
  tgt_ids <- dist_matrix$target_ids

  # Compute decay weights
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
  } else {
    stop_fmt_if(TRUE, ERR_INVALID_KERNEL_OPTIONS, arg = "kernel_options")
  }

  # Scale each target column by its population
  if (isTRUE(weight_by_population)) {
    w <- sweep(w, 2, parts$target_population, "*")
  }

  # Normalize each source row to sum to 1
  if (isTRUE(normalize)) {
    row_sums <- rowSums(w)
    row_sums[row_sums == 0] <- 1 # Prevent division by zero
    w <- w / row_sums
  }

  if (isTRUE(sparse)) {
    w_mat <- Matrix::Matrix(w, sparse = TRUE)
  } else {
    w_mat <- w
  }

  structure(
    list(
      weights = w_mat,
      source_ids = src_ids,
      target_ids = tgt_ids,
      normalized = normalize,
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
#' @export
dim.imumap_weights <- function(x) {
  dim(x$weights)
}
