# Calculate Spatial Allocation Weights Matrix

Combines pairwise spatial distances, target population counts, and
distance decay kernels into an allocation weights matrix mapping sources
to targets.

## Usage

``` r
calc_allocation_weights(
  dist_matrix,
  target_pop = NULL,
  kernel_options = imuMAP::kernel_options("gravity"),
  normalize = TRUE,
  sparse = TRUE
)
```

## Arguments

- dist_matrix:

  An `imumap_dist_matrix` object created by
  [`calc_distance_matrix()`](https://accidda.github.io/imuMAP/reference/calc_distance_matrix.md).

- target_pop:

  Optional `data.frame` or `imumap_demographics` object containing
  target demographic population counts (must include `id` and
  `population`).

- kernel_options:

  An `imumap_kernel_options` object, or a list of
  `imumap_kernel_options` objects (if different source ids are assigned
  different kernels). Defaults to `kernel_options("gravity")`.

- normalize:

  Logical. If `TRUE`, normalizes weights so each source row sums to 1.
  Defaults to `TRUE`.

- sparse:

  Logical. If `TRUE`, stores weights as a sparse `dgCMatrix`. Defaults
  to `TRUE`.

## Value

An S3 object of class `imumap_weights`.

## Examples

``` r
pts <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 3857)
src <- sf::st_sf(id = c("s1", "s2"), geometry = pts)
tgt_pts <- sf::st_sfc(sf::st_point(c(0, 0.5)), sf::st_point(c(1, 1.5)), crs = 3857)
tgt <- sf::st_sf(id = c("c1", "c2"), geometry = tgt_pts)
dmat <- calc_distance_matrix(src, tgt)
w <- calc_allocation_weights(dmat) # uses default single gravity kernel

# Use a list of kernel options, matched to source ids by regular expression
w <- calc_allocation_weights(
  dist_matrix = dmat,
  kernel_options = list(
    "." = kernel_options("power", list(power = 2)), # all sources
    "^s2$" = kernel_options("uniform") # source s2
  )
)
```
