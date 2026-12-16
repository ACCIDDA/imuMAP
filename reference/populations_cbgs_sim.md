# Simulated Child Populations by Census Block Group and Age Band

Child population counts for each Census Block Group in
[geo_cbgs_sim](https://accidda.github.io/imuMAP/reference/geo_cbgs_sim.md),
split into age bands from birth through age 17 so examples can work with
mixed-age populations.

## Format

A `data.table` with 452 rows (113 block groups by 4 age bands) and 5
fields:

- id:

  Census Block Group GEOID, matching `geo_cbgs_sim$id`.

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
B01001 (sex by age), via `tidycensus`; see `data-raw/cbgs_data.R`.

## Examples

``` r
data(populations_cbgs_sim)
head(populations_cbgs_sim)
#>              id  county age_min age_max population
#>          <char>  <char>   <int>   <int>      <num>
#> 1: 370879201011 Scruggs       0       5         12
#> 2: 370879201011 Scruggs       5      10         57
#> 3: 370879201011 Scruggs      10      15         98
#> 4: 370879201011 Scruggs      15      18        106
#> 5: 370879201012 Scruggs       0       5          0
#> 6: 370879201012 Scruggs       5      10         26
```
