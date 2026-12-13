# Shared fixtures: build small canonical inputs in a planar CRS (EPSG:3857),
# so distances in tests are exact.

# Source points at (x, y), with optional attribute columns in `...`
points_sf <- function(id, x, y, ...) {
  geom <- lapply(seq_along(x), function(i) sf::st_point(c(x[i], y[i])))
  sf::st_sf(id = id, ..., geometry = sf::st_sfc(geom, crs = 3857))
}

# Target squares centred at (cx, cy) with half-width r, so each centroid
# is exactly (cx, cy); optional attribute columns in `...`
squares_sf <- function(id, cx, cy, r = 1, ...) {
  r <- rep_len(r, length(cx))
  geom <- lapply(seq_along(cx), function(i) {
    x0 <- cx[i] - r[i]
    x1 <- cx[i] + r[i]
    y0 <- cy[i] - r[i]
    y1 <- cy[i] + r[i]
    sf::st_polygon(list(rbind(
      c(x0, y0),
      c(x1, y0),
      c(x1, y1),
      c(x0, y1),
      c(x0, y0)
    )))
  })
  sf::st_sf(id = id, ..., geometry = sf::st_sfc(geom, crs = 3857))
}

# Canonical geodemo with one age group: source counts, target populations
make_geodemo <- function(
  src,
  tgt,
  src_count = 10,
  tgt_pop = 1000,
  coverage = 0.9
) {
  dem <- canonicalize_demography(
    data.frame(
      id = src$id,
      age_group = 5,
      count = src_count,
      coverage = coverage
    ),
    data.frame(id = tgt$id, age_group = 5, population = tgt_pop)
  )
  canonicalize_geodemo(canonicalize_geography(src, tgt), dem)
}

# Internal distance matrix for a geodemo, as the weights functions build it
geodemo_distances <- function(geodemo, ...) {
  parts <- imuMAP:::split_geodemo(geodemo)
  imuMAP:::calc_distance_matrix(parts$source, parts$target, ...)
}
