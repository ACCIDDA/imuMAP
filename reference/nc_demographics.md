# North Carolina Example Demographics by Census Block Group

Target population estimates per Census Block Group calibrated to the
county demographic totals in `imuGAP::locations_sim`.

## Usage

``` r
nc_demographics
```

## Format

A `data.table` and `data.frame` with 113 rows and 3 fields:

- id:

  Character string matching Census Block Group GEOID in `nc_cbgs`.

- county:

  Character string indicating county name ("Scruggs", "Simone", or
  "Watson").

- population:

  Numeric target population count (e.g. child cohort size).

## Source

Calibrated from US Census Bureau 2020 ACS and `imuGAP::locations_sim`.

## Examples

``` r
data(nc_demographics)
head(nc_demographics)
#>              id county population
#>          <char> <char>      <num>
#> 1: 370999504003 Simone          5
#> 2: 370999402004 Simone         38
#> 3: 371759605011 Watson         16
#> 4: 371759604031 Watson         29
#> 5: 371759604032 Watson         13
#> 6: 371759602011 Watson         28
```
