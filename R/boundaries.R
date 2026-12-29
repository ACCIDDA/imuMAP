ERR_BOUNDARY_MISSING_SOURCE <- paste(
  "rule {rule} covers {count} source(s) that have no polygon in its boundary:",
  "{ids:list}"
)
MSG_BOUNDARY_UNKNOWN_SOURCE <- paste(
  "the boundary of rule {rule} names {count} 'source.id' value(s) that are not",
  "sources: {ids:list}"
)

#' @title Check a Kernel Boundary
#'
#' @description Errors unless `boundary` is polygons with a CRS, and, without a
#'   `source.id` column, a single polygon.
#'
#' @param boundary the `boundary` argument of a kernel.
#'
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
check_boundary <- function(boundary) {
  ok <- inherits(boundary, c("sf", "sfc"))
  if (ok) {
    geometry <- sf::st_geometry(boundary)
    types <- as.character(sf::st_geometry_type(geometry))
    ok <- length(geometry) > 0 &&
      !is.na(sf::st_crs(geometry)) &&
      all(types %in% c("POLYGON", "MULTIPOLYGON")) &&
      !any(sf::st_is_empty(geometry)) &&
      all(sf::st_is_valid(geometry) %in% TRUE)
  }
  stop_fmt_if(!ok, ERR_INVALID_BOUNDARY)
  stop_fmt_if(
    !"source.id" %in% names(boundary) && length(geometry) > 1,
    ERR_GENERIC_BOUNDARY_ROWS,
    count = length(geometry)
  )
  invisible(NULL)
}

#' @title Gather the Polygons of Every Rule's Boundary
#'
#' @description Puts all boundaries in the target's CRS, keeps each distinct
#'   shape once, and records which shapes each source may use under each rule.
#'
#' @param rules an `imumap_rules` object.
#' @param source_ids character vector of source IDs.
#' @param crs the target's CRS.
#'
#' @return a list with elements:
#'   - `polygons`: an `sfc` of distinct polygons, or `NULL`.
#'   - `min_area_share`: the sliver threshold of each polygon.
#'   - `uses`: per rule, `NULL` without a boundary, else a logical
#'     source-by-polygon matrix.
#'
#' @keywords internal
#' @noRd
gather_boundaries <- function(rules, source_ids, crs) {
  shapes <- list()
  keys <- character()
  shares <- numeric()
  links <- vector("list", length(rules))

  for (r in seq_along(rules)) {
    boundary <- rules[[r]]$kernel$boundary
    if (is.null(boundary)) {
      next
    }
    share <- rules[[r]]$kernel$min_area_share
    geometry <- sf::st_transform(sf::st_geometry(boundary), crs)
    key <- paste(
      share,
      vapply(
        sf::st_as_binary(geometry),
        \(b) paste(b, collapse = ""),
        character(1)
      )
    )
    new <- !duplicated(key) & !key %in% keys
    shapes <- c(shapes, lapply(which(new), \(i) geometry[[i]]))
    keys <- c(keys, key[new])
    shares <- c(shares, rep(share, sum(new)))

    owner <- if ("source.id" %in% names(boundary)) {
      as.character(boundary[["source.id"]])
    }
    unknown <- setdiff(owner, source_ids)
    warn_fmt_if(
      length(unknown) > 0,
      MSG_BOUNDARY_UNKNOWN_SOURCE,
      rule = r,
      count = length(unknown),
      ids = unknown
    )
    links[[r]] <- list(owner = owner, shape = match(key, keys))
  }

  uses <- lapply(links, function(link) {
    if (is.null(link)) {
      return(NULL)
    }
    out <- matrix(FALSE, length(source_ids), length(keys))
    if (is.null(link$owner)) {
      out[, link$shape] <- TRUE
    } else {
      i <- match(link$owner, source_ids)
      out[cbind(i, link$shape)[!is.na(i), , drop = FALSE]] <- TRUE
    }
    out
  })

  list(
    polygons = if (length(shapes) > 0) sf::st_sfc(shapes, crs = crs),
    min_area_share = shares,
    uses = uses
  )
}

#' @title Keep the Polygonal Part of an Overlay
#'
#' @description Intersections and differences can leave lines and points where
#'   shapes only touch; this keeps the polygons.
#'
#' @param x an `sfc`.
#'
#' @return an `sfc` of at most one polygon or multipolygon.
#' @keywords internal
#' @noRd
polygons_only <- function(x) {
  x <- x[!sf::st_is_empty(x)]
  if (any(sf::st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
    x <- sf::st_collection_extract(x, "POLYGON")
  }
  if (length(x) > 1) {
    x <- sf::st_union(x)
  }
  x
}

#' @title Cut Target Parts Along Boundaries
#'
#' @description Splits each target part into pieces that lie wholly inside or
#'   outside each boundary polygon. A polygon covering less than its
#'   `min_area_share` of a part is ignored there, and one leaving less than
#'   that share uncovered covers the whole part.
#'
#' @param parts the list returned by `split_geography()`.
#' @param bounds the list returned by `gather_boundaries()`.
#'
#' @return a list with elements, one per piece:
#'   - `geometry`: an `sfc`.
#'   - `unit`: the target feature ID.
#'   - `share`: the piece's share of its feature's area.
#'   - `inside`: a logical piece-by-polygon matrix.
#'
#' @keywords internal
#' @noRd
cut_targets <- function(parts, bounds) {
  geometry <- sf::st_geometry(parts$target)
  polygons <- bounds$polygons
  n_polygons <- length(polygons)
  if (n_polygons == 0) {
    return(list(
      geometry = geometry,
      unit = parts$part_unit,
      share = parts$part_share,
      inside = matrix(FALSE, length(geometry), 0)
    ))
  }
  hits <- sf::st_intersects(geometry, polygons)

  cut <- lapply(seq_along(geometry), function(p) {
    part <- geometry[p]
    area <- as.numeric(sf::st_area(part))
    covered <- logical(n_polygons)
    partial <- integer()
    for (k in hits[[p]]) {
      overlap <- polygons_only(suppressWarnings(sf::st_intersection(
        part,
        polygons[k]
      )))
      share <- sum(as.numeric(sf::st_area(overlap))) / area
      threshold <- max(bounds$min_area_share[k], 1e-9)
      if (share >= 1 - threshold) {
        covered[k] <- TRUE
      } else if (share >= threshold) {
        partial <- c(partial, k)
      }
    }

    pieces <- list(list(geometry = part, inside = covered))
    for (k in partial) {
      pieces <- unlist(
        lapply(pieces, function(piece) {
          halves <- suppressWarnings(list(
            sf::st_intersection(piece$geometry, polygons[k]),
            sf::st_difference(piece$geometry, polygons[k])
          ))
          out <- list()
          for (side in 1:2) {
            g <- polygons_only(halves[[side]])
            if (sum(as.numeric(sf::st_area(g))) > 1e-9 * area) {
              inside <- piece$inside
              inside[k] <- side == 1
              out <- c(out, list(list(geometry = g, inside = inside)))
            }
          }
          out
        }),
        recursive = FALSE
      )
    }

    areas <- vapply(
      pieces,
      \(piece) sum(as.numeric(sf::st_area(piece$geometry))),
      numeric(1)
    )
    # fragments left where boundaries nearly coincide go to the largest piece
    if (length(partial) > 0) {
      small <- areas / area < min(bounds$min_area_share[partial])
      small[which.max(areas)] <- FALSE
      largest <- which.max(areas)
      areas[largest] <- areas[largest] + sum(areas[small])
      pieces <- pieces[!small]
      areas <- areas[!small]
    }
    list(
      geometry = do.call(c, lapply(pieces, \(piece) piece$geometry)),
      unit = rep(parts$part_unit[p], length(pieces)),
      share = parts$part_share[p] * areas / sum(areas),
      inside = do.call(rbind, lapply(pieces, \(piece) piece$inside))
    )
  })

  list(
    geometry = do.call(c, lapply(cut, \(x) x$geometry)),
    unit = unlist(lapply(cut, \(x) x$unit)),
    share = unname(unlist(lapply(cut, \(x) x$share))),
    inside = do.call(rbind, lapply(cut, \(x) x$inside))
  )
}
