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

# Target multipolygons: one feature per element of `centres`, each a list of
# (cx, cy) square centres with half-width r, or (cx, cy, r) for a part with
# its own half-width
multisquares_sf <- function(id, centres, r = 1, ...) {
  square <- function(cx, cy, r) {
    list(rbind(
      c(cx - r, cy - r),
      c(cx + r, cy - r),
      c(cx + r, cy + r),
      c(cx - r, cy + r),
      c(cx - r, cy - r)
    ))
  }
  geom <- lapply(centres, function(cs) {
    sf::st_multipolygon(lapply(cs, function(ctr) {
      square(ctr[1], ctr[2], if (length(ctr) > 2) ctr[3] else r)
    }))
  })
  sf::st_sf(id = id, ..., geometry = sf::st_sfc(geom, crs = 3857))
}

# Canonical geography and demography with one age group: source counts,
# target populations
make_inputs <- function(
  src,
  tgt,
  src_pop = 10,
  tgt_pop = 1000,
  coverage = 0.9
) {
  geography <- canonicalize_geography(src, tgt)
  demography <- canonicalize_demography(
    source = data.frame(
      id = src$id,
      age_min = 5,
      age_max = 10,
      population = src_pop,
      coverage = coverage
    ),
    target = data.frame(
      id = tgt$id,
      age_min = 5,
      age_max = 10,
      population = tgt_pop
    ),
    geography = geography
  )
  list(geography = geography, demography = demography)
}

# Internal distance matrix for canonical inputs, as the weights functions
# build it
input_distances <- function(inputs, ...) {
  calc_distance_matrix(inputs$geography$source, inputs$geography$target, ...)
}

# A target layer with one two-part feature, c1 (squares at (-1, 0) and
# (-1, 5), with half-widths 1 and sqrt(3), so areas 4 and 12), and one
# single-polygon feature, c2 (square at (1, 0)); a source at the origin
# touches c1's first part and c2
multipart_targets <- function() {
  rbind(
    multisquares_sf("c1", list(list(c(-1, 0, 1), c(-1, 5, sqrt(3))))),
    squares_sf("c2", cx = 1, cy = 0)
  )
}
