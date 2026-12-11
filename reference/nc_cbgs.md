# North Carolina Example Census Block Groups

Spatial polygon geometries representing 113 Census Block Groups (CBGs)
across three adjacent counties (Scruggs, Simone, Watson) in western
North Carolina. Used as target spatial units for allocating coverage
from schools.

## Usage

``` r
nc_cbgs
```

## Format

An `sf` data frame with 113 features and 4 fields:

- id:

  Character string representing the 12-digit Census Block Group GEOID.

- county:

  Character string indicating county name ("Scruggs", "Simone", or
  "Watson").

- ALAND:

  Numeric land area in square meters.

- AWATER:

  Numeric water area in square meters.

- geometry:

  `sfc_MULTIPOLYGON` geometry in WGS 84 (EPSG:4326).

## Source

US Census Bureau 2020 TIGER/Line Shapefiles via `tigris`.

## Examples

``` r
data(nc_cbgs)
head(nc_cbgs)
#> Simple feature collection with 6 features and 4 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -83.32315 ymin: 35.06456 xmax: -82.6373 ymax: 35.49621
#> Geodetic CRS:  WGS 84
#>               id county    ALAND AWATER                       geometry
#> 156 370999504003 Simone  2999962      0 POLYGON ((-83.25249 35.3692...
#> 157 370999402004 Simone 64186493      0 POLYGON ((-83.32314 35.4124...
#> 545 371759605011 Watson 25717945  15981 POLYGON ((-82.82412 35.1277...
#> 546 371759604031 Watson 45270775 322633 POLYGON ((-82.78207 35.0664...
#> 547 371759604032 Watson 20040617 252386 POLYGON ((-82.77353 35.1421...
#> 548 371759602011 Watson 44730147   9405 POLYGON ((-82.84689 35.2659...
```
