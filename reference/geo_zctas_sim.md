# Simulated ZIP Code Tabulation Area Boundaries

Polygon geometries for 28 ZIP Code Tabulation Areas (ZCTAs) across the
three simulated counties (Scruggs, Simone, Watson). ZCTAs are the Census
Bureau's area approximations of USPS ZIP codes, built from census
blocks. We use them as an alternative, coarser set of target spatial
units to the Census Block Groups in
[geo_cbgs_sim](https://accidda.github.io/imuMAP/reference/geo_cbgs_sim.md).

ZCTAs do not nest within counties. We keep every ZCTA with any land in
the three counties, so the ZCTAs cover the counties completely, and
assign each to whichever of the three counties holds the largest share
of its land area. Several ZCTAs therefore extend past the county
boundaries, some of them mostly outside.

## Format

An `sf` data frame with 28 features and 4 fields:

- id:

  5-digit ZCTA code.

- county:

  simulated name of the study county holding the most of the ZCTA's land
  ('Scruggs', 'Simone', or 'Watson').

- ALAND:

  land area in square meters.

- AWATER:

  water area in square meters.

- geometry:

  `sfc_MULTIPOLYGON` geometry in NAD83 / North Carolina State Plane
  (EPSG:32119), a projected CRS in metres.

## Source

Geometries from the US Census Bureau 2020 cartographic boundary ZCTA
file via `tigris`; county assignments from the Census Bureau 2020
ZCTA-to-county relationship file, relabeled with simulated county names;
see `data-raw/zctas_data.R`.

## Examples

``` r
data(geo_zctas_sim)
head(geo_zctas_sim)
#> Simple feature collection with 6 features and 4 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 229240.7 ymin: 146572.2 xmax: 284004.6 ymax: 214953.3
#> Projected CRS: NAD83 / North Carolina
#>      id  county     ALAND  AWATER                       geometry
#> 1 28707  Simone  28827181       0 MULTIPOLYGON (((236187.6 19...
#> 2 28708  Watson 125370332       0 MULTIPOLYGON (((249485.4 16...
#> 3 28712  Watson 300989393 1544475 MULTIPOLYGON (((253828.1 15...
#> 4 28716 Scruggs 410954969  416221 MULTIPOLYGON (((247108.5 18...
#> 5 28717  Simone  94255335  324623 MULTIPOLYGON (((229286.6 16...
#> 6 28718  Watson  52397784  609156 MULTIPOLYGON (((274306.3 16...
```
