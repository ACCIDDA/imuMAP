# Simulated Census Block Group Boundaries

Polygon geometries for 113 Census Block Groups (CBGs) across the three
simulated counties (Scruggs, Simone, Watson). We use these as target
spatial units when allocating coverage from schools.

## Format

An `sf` data frame with 113 features and 4 fields:

- id:

  12-digit Census Block Group GEOID.

- county:

  simulated county name ('Scruggs', 'Simone', or 'Watson').

- ALAND:

  land area in square meters.

- AWATER:

  water area in square meters.

- geometry:

  `sfc_MULTIPOLYGON` geometry in NAD83 / North Carolina State Plane
  (EPSG:32119), a projected CRS in metres.

## Source

Geometries from US Census Bureau 2024 American Community Survey block
groups via `tidycensus`, relabeled with simulated county names; see
`data-raw/cbgs_data.R`.

## Examples

``` r
data(geo_cbgs_sim)
head(geo_cbgs_sim)
#> Simple feature collection with 6 features and 4 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 237712.7 ymin: 205461.7 xmax: 261240 ymax: 233858.8
#> Projected CRS: NAD83 / North Carolina
#>             id  county     ALAND  AWATER                       geometry
#> 1 370879201011 Scruggs  87576133 1188807 MULTIPOLYGON (((238053.6 23...
#> 2 370879201012 Scruggs  13820534   23960 MULTIPOLYGON (((244101.1 20...
#> 3 370879201013 Scruggs  17547391       0 MULTIPOLYGON (((240292 2118...
#> 4 370879201014 Scruggs  21335699       0 MULTIPOLYGON (((237762.2 20...
#> 5 370879201021 Scruggs 166907082       0 MULTIPOLYGON (((239278.5 23...
#> 6 370879201022 Scruggs  80027347       0 MULTIPOLYGON (((251192 2115...
```
