# Reproject Coverage from Source to Target Populations

Spreads source coverage (e.g. by school) onto target populations (e.g.
by census block group) under the allocation rules in `options`.

`reproject()` runs the whole workflow:

1.  Canonicalizes `geography` with
    [`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md),
    unless it is already an `imumap_geography`. This harmonizes the CRS
    and checks geometry types, overlaps, and containment.

2.  Canonicalizes `demography` against that geography with
    [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
    when it is a plain list. This checks counts, coverage, and age
    bands, and drops rows for IDs the geography lacks. An
    `imumap_demography` is not canonicalized again, but its IDs are
    always rechecked against the geography, because it does not record
    which geography it was canonicalized against: the same errors and
    messages as
    [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
    apply.

3.  Weights each source-target pair by distance decay, eligibility, and
    target population, in a single pass or tier by tier as `options`
    sets.

4.  Allocates source populations and coverage onto targets with those
    weights.

Errors and warnings from the canonicalization steps propagate unchanged,
so you can call
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
and
[`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
yourself to check inputs before reprojecting, then pass their results
here.

## Usage

``` r
reproject(geography, demography, options = imuMAP::imumap_options())
```

## Arguments

- geography:

  an `imumap_geography` object from
  [`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md),
  or a list with elements `source` (an `sf` object of source points with
  an `id` column) and `target` (an `sf` object of target polygons with
  an `id` column). Either layer may carry attribute columns that
  `options` filters on (e.g. `school_type`, `county`).

- demography:

  an `imumap_demography` object from
  [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md),
  or a list with elements `source` (a
  [`data.frame()`](https://rdrr.io/r/base/data.frame.html) with columns
  `id`, `age_min`, `age_max`, `population`, and `coverage`) and `target`
  (a [`data.frame()`](https://rdrr.io/r/base/data.frame.html) with
  columns `id`, `age_min`, `age_max`, and `population`).

- options:

  an `imumap_options` object from
  [`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md)
  (default:
  [`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md)).

## Value

a
[`data.table::data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html)
with one row per target `id` and target age band, and columns:

- `id`: the target ID.

- `age_min`, `age_max`: the target age band `[age_min, age_max)`.

- `population`: the target population in that age band, as provided.

- `allocated_population`: the source population allocated to the target.

- `coverage`: the allocated coverage, or `NA` where no source allocates
  to the target.

- any other columns of the target demography.

`id` keeps the type it has in the target demography.

## Examples

``` r
pts <- sf::st_sfc(
  sf::st_point(c(0.5, 0.5)), sf::st_point(c(1.5, 1.5)),
  crs = 32119
)
sq <- function(x0) {
  sf::st_polygon(list(rbind(
    c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 2), c(x0, 2), c(x0, 0)
  )))
}
cbg_coverage <- reproject(
  geography = list(
    source = sf::st_sf(id = c("s1", "s2"), geometry = pts),
    target = sf::st_sf(
      id = c("c1", "c2"),
      geometry = sf::st_sfc(sq(0), sq(1), crs = 32119)
    )
  ),
  demography = list(
    source = data.frame(
      id = c("s1", "s2"), age_min = 5, age_max = 10,
      population = c(40, 60), coverage = c(0.9, 0.8)
    ),
    target = data.frame(
      id = c("c1", "c2"), age_min = 5, age_max = 10, population = c(100, 150)
    )
  ),
  options = imumap_options(kernel_options = kernel_options("uniform"))
)
cbg_coverage
#>        id age_min age_max population allocated_population coverage
#>    <char>   <num>   <num>      <num>                <num>    <num>
#> 1:     c1       5      10        100                   40     0.84
#> 2:     c2       5      10        150                   60     0.84
```
