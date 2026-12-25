# Simulated School Locations

Synthetic point locations for the 24 simulated schools in
[`imuGAP::locations_sim`](https://accidda.github.io/imuGAP/reference/locations_sim.html),
spread across three simulated counties (Scruggs, Simone, Watson). We
place each school at a random point inside a Census Block Group of its
county, chosen in proportion to school-age population, so the locations
do not correspond to real schools.

## Format

An `sf` data frame with 24 features and 3 fields:

- id:

  school name, matching `imuGAP::locations_sim$loc_id`.

- county:

  simulated county name ('Scruggs', 'Simone', or 'Watson').

- school_type:

  institutional type ('Public', 'Private', or 'Charter').

- geometry:

  `sfc_POINT` geometry in WGS 84 (EPSG:4326).

## Source

Simulated; see `data-raw/geo_schools_data.R`.

## Examples

``` r
data(geo_schools_sim)
head(geo_schools_sim)
#> Simple feature collection with 6 features and 3 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -83.00234 ymin: 35.35379 xmax: -82.80489 ymax: 35.6286
#> Geodetic CRS:  WGS 84
#>                         id  county school_type                   geometry
#> 1     Chickadee Elementary Scruggs      Public  POINT (-82.98135 35.6286)
#> 2         Nuthatch Academy Scruggs     Private  POINT (-82.94794 35.5354)
#> 3        Blue Heron School Scruggs     Charter POINT (-83.00234 35.46229)
#> 4    Flycatcher Elementary Scruggs      Public  POINT (-82.8777 35.51279)
#> 5 Bluebird Learning Center Scruggs     Charter POINT (-82.85748 35.54997)
#> 6          Catbird Academy Scruggs     Private POINT (-82.80489 35.35379)
```
