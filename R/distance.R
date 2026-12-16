#' @title Compute Pairwise Distance Matrix with Optional Eligibility Filtering
#'
#' @description Calculates pairwise distances from canonical source points to
#'   the centroids of canonical target polygons, then applies a global distance
#'   cutoff and optional eligibility constraints. Takes the layers that
#'   `split_inputs()` returns, which share one CRS, and does not re-validate
#'   them.
#'
#' @param source an `sf` object of source points with column `id`.
#' @param target an `sf` object of target polygons with column `id`.
#' @param max_distance numeric global distance cutoff in CRS units; distances
#'   above it become `Inf` (default: `Inf`).
#' @param eligibility an `imumap_eligibility_rule`, an
#'   `imumap_eligibility_rules` rule set, a list of rules, a predicate function
#'   `f(source, target)`, a logical matrix, or `NULL` for no constraint
#'   (default: `NULL`).
#'
#' @return an `imumap_dist_matrix`, a list with elements:
#'   - `matrix`: a numeric source-by-target distance matrix, with `Inf` for
#'     ineligible pairs.
#'   - `source_ids`, `target_ids`: character vectors of row and column IDs.
#'   - `max_distance`: the global cutoff.
#'
#' @keywords internal
#' @noRd
calc_distance_matrix <- function(
  source,
  target,
  max_distance = Inf,
  eligibility = NULL
) {
  tgt_centroids <- sf::st_centroid(sf::st_geometry(target))
  dist_raw <- sf::st_distance(sf::st_geometry(source), tgt_centroids)
  dist_mat <- matrix(
    as.numeric(dist_raw),
    nrow = nrow(source),
    ncol = nrow(target),
    dimnames = list(source$id, target$id)
  )

  if (is.finite(max_distance)) {
    dist_mat[dist_mat > max_distance] <- Inf
  }

  dist_mat <- apply_eligibility(dist_mat, source, target, eligibility)

  structure(
    list(
      matrix = dist_mat,
      # IDs key rows and columns by name, so store them as character
      source_ids = as.character(source$id),
      target_ids = as.character(target$id),
      max_distance = max_distance
    ),
    class = "imumap_dist_matrix"
  )
}

#' @title Calculate Distances Between Source Features and Target Parts
#'
#' @description Computes the `imumap_dist_matrix` for the source features and
#'   target polygon parts of `parts`, applying the maximum distance and
#'   eligibility from `options`. Distances and eligibility do not depend on
#'   population, so one result serves every age band.
#'
#' @param parts the list returned by `split_geography()` or `split_inputs()`.
#' @param options an `imumap_options` object from [imumap_options()].
#'
#' @return an `imumap_dist_matrix` object with one column per target part.
#'
#' @keywords internal
#' @noRd
calc_part_distances <- function(parts, options) {
  calc_distance_matrix(
    parts$source,
    parts$target,
    max_distance = options$max_distance,
    eligibility = expand_eligibility(options$eligibility, parts)
  )
}

#' @title Print Distance Matrix Summary
#'
#' @description Prints a concise summary of an `imumap_dist_matrix` object.
#'
#' @param x An `imumap_dist_matrix` object.
#' @param ... Additional arguments passed to print methods.
#'
#' @return The object `x`, invisibly.
#' @keywords internal
#' @noRd
#' @export
print.imumap_dist_matrix <- function(x, ...) {
  cat(
    "<imumap_dist_matrix>\n",
    "Sources: ",
    length(x$source_ids),
    "\n",
    "Targets: ",
    length(x$target_ids),
    "\n",
    "Max dist cutoff: ",
    x$max_distance,
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @title Dimension of Distance Matrix
#'
#' @description Returns the dimensions of the underlying pairwise distance matrix.
#'
#' @param x An `imumap_dist_matrix` object.
#' @return Integer vector of length 2 giving dimensions.
#' @keywords internal
#' @noRd
#' @export
dim.imumap_dist_matrix <- function(x) {
  dim(x$matrix)
}
