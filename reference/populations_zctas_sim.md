# Simulated Child Populations by ZIP Code Tabulation Area and Age Band

Child population counts for each ZIP Code Tabulation Area in
[geo_zctas_sim](https://accidda.github.io/imuMAP/reference/geo_zctas_sim.md),
split into age bands from birth through age 17 so examples can work with
mixed-age populations. Counts cover each whole ZCTA, including any part
outside the three counties.

## Format

A `data.table` with 112 rows (28 ZCTAs by 4 age bands) and 5 fields:

- id:

  5-digit ZCTA code, matching `geo_zctas_sim$id`.

- county:

  simulated county name ('Scruggs', 'Simone', or 'Watson').

- age_min:

  integer lower bound of the age band, in years (inclusive).

- age_max:

  integer upper bound of the age band, in years (exclusive), so the band
  for ages 5 to 9 has `age_max = 10`.

- population:

  numeric population count in the age band.

## Source

US Census Bureau 2024 American Community Survey 5-year estimates, table
B01001 (sex by age), via `tidycensus`; see `data-raw/zctas_data.R`.

## Examples

``` r
data(populations_zctas_sim)
head(populations_zctas_sim)
#>        id county age_min age_max population
#>    <char> <char>   <int>   <int>      <num>
#> 1:  28707 Simone       0       5         22
#> 2:  28707 Simone       5      10         46
#> 3:  28707 Simone      10      15          0
#> 4:  28707 Simone      15      18          0
#> 5:  28708 Watson       0       5         15
#> 6:  28708 Watson       5      10         29
```
