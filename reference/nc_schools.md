# North Carolina Example School Locations

Spatial point geometries representing 24 school locations across three
adjacent counties (Scruggs, Simone, Watson) in western North Carolina.
These match the simulated school locations and hierarchical grouping in
the `imuGAP` simulation dataset (`imuGAP::locations_sim`).

## Usage

``` r
nc_schools
```

## Format

An `sf` data frame with 24 features and 3 fields:

- id:

  Character string identifying the school name, matching
  `imuGAP::locations_sim$loc_id`.

- county:

  Character string indicating county name ("Scruggs", "Simone", or
  "Watson").

- school_type:

  School institutional subtype ("Public", "Private", or "Charter").

- geometry:

  `sfc_POINT` geometry in WGS 84 (EPSG:4326).

## Source

Geocoded school address registries from North Carolina, anonymized and
aligned with `imuGAP`.

## Examples

``` r
data(nc_schools)
head(nc_schools)
#> Simple feature collection with 6 features and 3 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -83.03042 ymin: 35.47928 xmax: -82.84283 ymax: 35.53298
#> Geodetic CRS:  WGS 84
#>                          id  county school_type                   geometry
#> 9      Chickadee Elementary Scruggs     Private POINT (-82.84283 35.53162)
#> 8          Nuthatch Academy Scruggs      Public POINT (-82.88698 35.48449)
#> 10        Blue Heron School Scruggs      Public POINT (-82.89624 35.53298)
#> 11    Flycatcher Elementary Scruggs     Private POINT (-82.99257 35.52442)
#> 12 Bluebird Learning Center Scruggs      Public POINT (-83.01421 35.47928)
#> 13          Catbird Academy Scruggs      Public   POINT (-83.03042 35.531)
```
