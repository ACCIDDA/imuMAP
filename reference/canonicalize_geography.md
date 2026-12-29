# Canonicalize Source and Target Geographies

Checks that source and target spatial layers are valid, compatible
inputs, and puts them in the target's coordinate reference system (CRS).

## Usage

``` r
canonicalize_geography(source, target)
```

## Arguments

- source:

  an [`sf`](https://r-spatial.github.io/sf/reference/sf.html) object of
  source locations, with:

  - `id`: a column of unique, non-missing IDs, all of one atomic type.
    These values provide the set of locations that must appear in the
    source demography (see
    [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)).

  - geometry: non-empty single points (`POINT`), with a CRS.

  Other columns are kept, and can be used by eligibility rules.

- target:

  an [`sf`](https://r-spatial.github.io/sf/reference/sf.html) object of
  target locations, with:

  - `id`: a column of unique, non-missing IDs, all of one atomic type
    (which may differ from the source's). These values provide the set
    of locations that must appear in the target demography (see
    [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)).

  - geometry: non-empty, valid, mutually non-overlapping polygons
    (`POLYGON` or `MULTIPOLYGON`), with a CRS, that together enclose
    every source location.

  Other columns are kept, and can be used by eligibility rules.

## Value

an `imumap_geography` object, a list with elements:

- `source`: the `source` `sf` object, in `target`'s CRS.

- `target`: the `target` `sf` object.

Both keep their attribute columns, and guarantee an `id` column.

## Details

Working step by step, this is the first step:
[`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
and
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
take its result as the reference for locations.
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
also accepts a `list(source = ..., target = ...)` directly, and calls
this function on it.

Currently, source locations must be single points (e.g. schools) and
target locations polygons (e.g. census block groups); future releases
may relax this. The function reports every failing check it can make,
not just the first: it checks each layer on its own first, and checks
overlaps and enclosure only once both layers pass. When several checks
fail, the error lists them all, and the condition carries their messages
in `failures`.

The function raises errors for:

- inputs that are not
  [`sf`](https://r-spatial.github.io/sf/reference/sf.html) objects, have
  no rows, have empty geometries, or lack a CRS.

- missing `id` columns, or `id` columns that are not a single atomic
  type, contain `NA`, or contain duplicates.

- layers that mix points and polygons, or whose geometry types differ
  from the current support (single points for source, polygons for
  target). A source feature with several points (`MULTIPOINT`) gets its
  own error: split it into single points with their own IDs, and divide
  its population between them.

- polygon layers with invalid geometries (e.g. self-intersecting) or
  overlapping polygons (polygons may share boundaries).

- source locations outside every target polygon (a location exactly on a
  boundary counts as inside).

It also informs you when it transforms the source into the target's CRS,
and warns when a target feature has several polygons. Later steps split
such a feature into its polygons automatically, allocating to each by
its own centroid and dividing the feature's population between them in
proportion to area. To avoid the warning, or to divide the population
differently, split these multipolygon locations (and their demographic
data) into separate features with their own IDs before canonicalization.

A projected CRS in metres (e.g. EPSG:32119 for North Carolina) is
recommended for `target`: the overlap check treats coordinates as
planar, which is only meaningful for projected coordinates.

## Examples

``` r
data(geo_schools_sim)
data(geo_cbgs_sim)

# Schools (WGS 84) are moved into the block groups' CRS (NC State Plane)
geo <- canonicalize_geography(source = geo_schools_sim, target = geo_cbgs_sim)
#> transforming source geometries from CRS 'EPSG:4326' to the target CRS 'EPSG:32119'
geo
#> <imumap_geography>
#> 
#> Source:
#> Simple feature collection with 24 features and 3 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 216669.4 ymin: 154087.4 xmax: 272659.6 ymax: 215625.7
#> Projected CRS: NAD83 / North Carolina
#> First 3 features:
#>                     id  county school_type                  geometry
#> 1 Chickadee Elementary Scruggs      Public POINT (249087.1 215625.7)
#> 2     Nuthatch Academy Scruggs     Private POINT (251699.4 205172.9)
#> 3    Blue Heron School Scruggs     Charter POINT (246443.7 197266.4)
#> 
#> Target:
#> Simple feature collection with 113 features and 4 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 213499.1 ymin: 146572.2 xmax: 284004.6 ymax: 233858.8
#> Projected CRS: NAD83 / North Carolina
#> First 3 features:
#>             id  county    ALAND  AWATER                       geometry
#> 1 370879201011 Scruggs 87576133 1188807 MULTIPOLYGON (((238053.6 23...
#> 2 370879201012 Scruggs 13820534   23960 MULTIPOLYGON (((244101.1 20...
#> 3 370879201013 Scruggs 17547391       0 MULTIPOLYGON (((240292 2118...

# Every failing check is reported together: here, a duplicated school ID
# and block groups without a CRS
bad_schools <- rbind(geo_schools_sim, geo_schools_sim[1, ])
no_crs_cbgs <- sf::st_set_crs(geo_cbgs_sim, NA)
try(canonicalize_geography(source = bad_schools, target = no_crs_cbgs))
#> Error : `canonicalize_geography()` found 2 problem(s):
#> * duplicate IDs found in 'source'
#> * spatial layer 'target' must have a valid CRS
```
