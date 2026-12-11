# Compute Multi-Tier Iterative Allocation Weights

Iteratively allocates source populations to target geographic units
across sequential tiers (e.g. district-bounded public schools followed
by kernel-based private schools allocating against residual capacity).

## Usage

``` r
calc_iterative_weights(
  dist_matrix,
  source_pop,
  target_pop,
  tiers,
  source_data = NULL,
  oversubscription = c("clamp", "proportional", "warn"),
  sparse = TRUE
)
```

## Arguments

- dist_matrix:

  An `imumap_dist_matrix` object created by
  [`calc_distance_matrix()`](https://accidda.github.io/imuMAP/reference/calc_distance_matrix.md).

- source_pop:

  A `data.frame`, `data.table`, or named numeric vector containing
  source population counts (must contain `id` and `population`, or
  `total`).

- target_pop:

  A `data.frame` or `imumap_demographics` object containing target
  capacity counts (must contain `id` and `population`).

- tiers:

  A list of `imumap_allocation_tier` objects in sequential order of
  execution.

- source_data:

  Optional `data.frame` or `sf` object containing source metadata used
  for filtering tiers. If `NULL`, metadata is extracted from
  `source_pop`.

- oversubscription:

  Character strategy for targets where allocated demand exceeds
  remaining capacity: `"clamp"` (truncate residual capacity at 0,
  default), `"proportional"` (scale down flows into saturated targets),
  or `"warn"`.

- sparse:

  Logical. If `TRUE`, returns composite weights as a sparse `dgCMatrix`.
  Default is `TRUE`.

## Value

An S3 object of class `c("imumap_iterative_weights", "imumap_weights")`
containing:

- weights:

  Composite \\M \times N\\ allocation weights matrix (rows sum to 1.0).

- source_ids:

  Character vector of source identifiers.

- target_ids:

  Character vector of target identifiers.

- residual_capacity:

  Named numeric vector of final unallocated target population.

- tier_results:

  Named list of allocated flows and weights per tier.

- diagnostics:

  Summary data.table of capacity utilization and oversubscription.

## Examples

``` r
pts <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 3857)
src <- sf::st_sf(id = c("s1", "s2"), school_type = c("Public", "Private"), geometry = pts)
tgt_pts <- sf::st_sfc(sf::st_point(c(0, 0.5)), sf::st_point(c(1, 1.5)), crs = 3857)
tgt <- sf::st_sf(id = c("c1", "c2"), geometry = tgt_pts)
dmat <- calc_distance_matrix(src, tgt)

src_pop <- data.frame(id = c("s1", "s2"), population = c(100, 50))
tgt_pop <- data.frame(id = c("c1", "c2"), population = c(120, 80))

t1 <- allocation_tier("pub", source_filter = list(school_type = "Public"))
t2 <- allocation_tier("priv", source_filter = list(school_type = "Private"))

res <- calc_iterative_weights(dmat, src_pop, tgt_pop, list(t1, t2), source_data = src)
```
