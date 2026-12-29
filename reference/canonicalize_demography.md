# Canonicalize Source and Target Demographic Data

Checks the source (e.g. school) and target (e.g. CBG) demographic tables
against the geography and against each other, aligns the source age
bands to the target age bands, and returns tables keyed to the
geography's locations.

## Usage

``` r
canonicalize_demography(source, target, geography)
```

## Arguments

- source:

  a [`data.frame()`](https://rdrr.io/r/base/data.frame.html) of source
  populations and coverage by age band, with columns:

  - `id`: location IDs, of the same type as the geography's source IDs.

  - `age_min`: non-negative numbers, with no missing values, giving the
    inclusive start of the age band.

  - `age_max`: numbers greater than `age_min`, giving the exclusive end
    of the age band. This column is optional, and missing values (or a
    missing column) mean `age_min + 1`.

  - `population`: non-negative numbers.

  - `coverage`: numbers from 0 to 1, with no missing values.

  Within each location, the age bands must not overlap and must leave no
  gaps. Every location must have the same age bands, so the table has
  one age range and one breakdown. The source age range must cover the
  target age range. Other columns are kept.

- target:

  a [`data.frame()`](https://rdrr.io/r/base/data.frame.html) of target
  populations by age band, with columns:

  - `id`: location IDs, of the same type as the geography's target IDs.

  - `age_min`: non-negative numbers, with no missing values, giving the
    inclusive start of the age band.

  - `age_max`: numbers greater than `age_min`, giving the exclusive end
    of the age band. This column is optional, and missing values (or a
    missing column) mean `age_min + 1`.

  - `population`: non-negative numbers.

  Within each location, the age bands must not overlap and must leave no
  gaps. Every location must have the same age bands, so the table has
  one age range and one breakdown, which may differ from the source's.
  Other columns are kept, except `coverage` and `allocated_population`,
  which are dropped with a warning.

- geography:

  an `imumap_geography` object from
  [`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md),
  or a list with `sf` elements `source` and `target`, which
  `canonicalize_demography()` canonicalizes first.

## Value

an `imumap_demography` object, a list with elements:

- `source`: a
  [`data.table::data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html)
  with columns `id`, `age_min`, `age_max`, `population` and `coverage`,
  plus any other `source` columns whose values survive merging, with one
  row per `id` and target age band.

- `target`: a
  [`data.table::data.table()`](https://rdrr.io/pkg/data.table/man/data.table.html)
  with columns `id`, `age_min`, `age_max` and `population`, plus any
  other `target` columns except `coverage` and `allocated_population`,
  one row per `id` and age band.

In both, `id` keeps the type it has in the geography, only IDs in the
geography remain, and the age bands are the target's.

## Details

This step follows
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md),
whose result is the `geography` argument. The geography is the reference
for locations, and the two sides are matched separately: `source` `id`s
against the geography's source locations, and `target` `id`s against its
target locations. Every location in the geography must have rows in the
corresponding table, and rows for locations the corresponding geography
layer lacks are dropped, with a message. Each row gives the population
of one location in one age band, from `age_min` (inclusive) to `age_max`
(exclusive), as in `imuGAP`. For example, the band for ages 5 to 9 is
`age_min = 5` and `age_max = 10`. When `age_max` is missing, the
function fills in `age_min + 1`, as in `imuGAP`, and informs you.

Source and target may use different age bands, but the source age range
must cover the target age range. Source rows whose age band lies wholly
outside the target age range are dropped, with a message. The function
then gives the source the target's bands in two steps:

1.  Split: each source band is split at every target band boundary
    inside it. Its population is divided between the pieces in
    proportion to their age span, assuming ages are spread evenly within
    the band, and its coverage stays the same. Pieces outside the target
    age range are dropped. The function warns when it splits a band.

2.  Merge: within each location, the pieces inside each target band are
    merged. Populations are summed, and coverage is the average weighted
    by population (a plain mean if the populations sum to zero). Other
    `source` columns describe a location, so each must have one value
    per location, and the merged rows carry it.

Within each table, all locations must currently share one breakdown into
bands; future releases may relax this.

The function raises errors for:

- a `geography` that is neither an `imumap_geography` nor a list with
  `source` and `target` that can be converted to one, and any error from
  canonicalizing such a list.

- non-data-frame inputs.

- missing required columns.

- `source` or `target` `id` columns whose type differs from the type of
  the `id` column in the corresponding `geography` layer (integer and
  double count as one numeric type).

- `geography` source or target locations that have no rows in the
  corresponding `source` or `target` table.

- non-numeric or negative populations.

- coverage that is missing, non-numeric, or outside \[0, 1\].

- missing `age_min` values.

- age bands that are non-numeric, negative, or have `age_max` not above
  `age_min`.

- duplicate `id`/age band combinations.

- age bands that overlap, or leave gaps, within a location.

- locations in one table that cover different age ranges, or use
  different breakdowns into bands.

- a source age range that does not cover the target age range.

- `source` columns other than the standard ones that take more than one
  value within a location.

- source populations that exceed the target population in an age band,
  once the source is aligned.

It warns when:

- the target has a `coverage` or `allocated_population` column (the
  function ignores it).

- a source age band is split to match the target age bands.

- any column has missing values.

## Examples

``` r
pts <- sf::st_sfc(sf::st_point(c(0.5, 0.5)), sf::st_point(c(1, 1)), crs = 4326)
src <- sf::st_sf(id = c("s1", "s2"), geometry = pts)
poly_mat <- matrix(c(0, 0, 2, 0, 2, 2, 0, 2, 0, 0), ncol = 2, byrow = TRUE)
tgt <- sf::st_sf(id = "c1", geometry = sf::st_sfc(sf::st_polygon(list(poly_mat)), crs = 4326))

dem <- canonicalize_demography(
  source = data.frame(
    id = c("s1", "s2"), age_min = 5, age_max = 10,
    population = c(40, 60), coverage = c(0.88, 0.93)
  ),
  target = data.frame(id = "c1", age_min = 5, age_max = 10, population = 250),
  geography = list(source = src, target = tgt)
)
```
