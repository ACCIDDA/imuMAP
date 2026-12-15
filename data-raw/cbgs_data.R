# Generates package datasets `geo_cbgs_sim` and `populations_cbgs_sim`.
#
# Target geometries and child population counts come from the American
# Community Survey (ACS) for three western North Carolina counties. We relabel
# the counties with the simulated `imuGAP` county names; the source of the
# geometry does not matter to the examples, only that it is plausible.
#
# Requires a Census API key (see `tidycensus::census_api_key()`).
#
# Run from the package root: `Rscript data-raw/cbgs_data.R`.

library(tidycensus)
library(sf)
library(data.table)

county_names <- c("087" = "Scruggs", "099" = "Simone", "175" = "Watson")

# ACS table B01001 (sex by age): male and female counts for each age band that
# covers children through high school, so examples can mix age groups.
age_vars <- data.table(
  variable = sprintf("B01001_%03d", c(3:6, 27:30)),
  age_min = rep(c(0L, 5L, 10L, 15L), times = 2L),
  # ACS labels the bands "5 to 9 years" and so on; store them as the
  # half-open bands [age_min, age_max) that `imuGAP` and `imuMAP` use
  age_max = rep(c(5L, 10L, 15L, 18L), times = 2L)
)

acs <- get_acs(
  geography = "block group",
  variables = age_vars$variable,
  state = "NC",
  county = c("Haywood", "Jackson", "Transylvania"),
  geometry = TRUE,
  year = 2024,
  keep_geo_vars = TRUE
)

# Spatial layer: one polygon per CBG, as an `sf` object. `get_acs()` already
# returns generalized cartographic boundaries, so we do not simplify further:
# `st_simplify()` works polygon by polygon, moves shared edges apart, and
# leaves sliver overlaps that `canonicalize_geography()` rejects.
# Store the layer in a projected CRS in metres (NAD83 / North Carolina State
# Plane), so distances and geometry checks are planar without a transform.
geo_cbgs_sim <- acs[
  !duplicated(acs$GEOID),
  c("GEOID", "COUNTYFP", "ALAND", "AWATER")
] |>
  st_transform(32119)
geo_cbgs_sim$county <- unname(county_names[geo_cbgs_sim$COUNTYFP])
names(geo_cbgs_sim)[names(geo_cbgs_sim) == "GEOID"] <- "id"
geo_cbgs_sim <- geo_cbgs_sim[order(geo_cbgs_sim$id), ]
geo_cbgs_sim <- geo_cbgs_sim[, c("id", "county", "ALAND", "AWATER")]
row.names(geo_cbgs_sim) <- NULL

# Demographic table: long by CBG and age band, as a plain `data.table`
populations_cbgs_sim <- st_drop_geometry(acs) |>
  as.data.table() |>
  merge(age_vars, by = "variable")
populations_cbgs_sim <- populations_cbgs_sim[,
  .(population = sum(estimate)),
  by = .(id = GEOID, county = unname(county_names[COUNTYFP]), age_min, age_max)
]
setorder(populations_cbgs_sim, id, age_min)

usethis::use_data(
  geo_cbgs_sim,
  populations_cbgs_sim,
  overwrite = TRUE,
  compress = "xz"
)
