# Generates package datasets `geo_zctas_sim` and `populations_zctas_sim`.
#
# Target geometries and child population counts for ZIP Code Tabulation Areas
# (ZCTAs) come from the American Community Survey (ACS), for the same three
# western North Carolina counties as `data-raw/cbgs_data.R`. ZCTAs are the
# Census Bureau's area approximations of USPS ZIP codes, built from census
# blocks; they are the only public ZIP-level areas with matching demographics.
# We relabel the counties with the simulated `imuGAP` county names; the source
# of the geometry does not matter to the examples, only that it is plausible.
#
# Requires a Census API key (see `tidycensus::census_api_key()`).
#
# Run from the package root: `Rscript data-raw/zctas_data.R`.

library(tidycensus)
library(sf)
library(data.table)

state_fips <- "37"
county_names <- c("087" = "Scruggs", "099" = "Simone", "175" = "Watson")

# ZCTAs do not nest within counties, and the 2020 the Census API cannot
# filter ZCTAs by state or county.

rel_url <- paste0(
  "https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/",
  "tab20_zcta520_county20_natl.txt"
)
rel <- fread(
  rel_url,
  sep = "|",
  colClasses = "character",
  select = c("GEOID_ZCTA5_20", "GEOID_COUNTY_20", "AREALAND_PART")
)
rel <- rel[GEOID_ZCTA5_20 != ""]
rel[, AREALAND_PART := as.numeric(AREALAND_PART)]

# The 2020 ZCTA-to-county relationship file gives the land area each ZCTA shares
# with each county. We keep every ZCTA with any land in the three counties, so
# the ZCTAs cover the counties completely, and assign each to the one of the
# three counties holding the largest share of its land (ignoring counties
# outside the three).
zcta_county <- rel[
  GEOID_COUNTY_20 %in%
    paste0(state_fips, names(county_names)) &
    AREALAND_PART > 0
][
  order(-AREALAND_PART),
  .SD[1L],
  by = .(id = GEOID_ZCTA5_20)
][,
  .(id, county = unname(county_names[substr(GEOID_COUNTY_20, 3L, 5L)]))
]

# ACS table B01001 (sex by age): male and female counts for each age band that
# covers children through high school, so examples can mix age groups.
age_vars <- data.table(
  variable = sprintf("B01001_%03d", c(3:6, 27:30)),
  age_min = rep(c(0L, 5L, 10L, 15L), times = 2L),
  # ACS labels the bands "5 to 9 years" and so on; store them as the
  # half-open bands [age_min, age_max) that `imuGAP` and `imuMAP` use
  age_max = rep(c(5L, 10L, 15L, 18L), times = 2L)
)

# get ZCTA population data
acs <- get_acs(
  geography = "zcta",
  variables = age_vars$variable,
  zcta = zcta_county$id,
  year = 2024,
  survey = "acs5"
) |>
  as.data.table()

# Spatial layer: one polygon per ZCTA, as an `sf` object. ZCTA boundaries
# change only with each decennial census, so the 2020 generalized
# (cartographic boundary) file matches the 2024 estimates.
# Store the layer in a projected CRS in metres
# (NAD83 / North Carolina State Plane), so distances and geometry checks are
# planar without a transform.
geo_zctas_sim <- tigris::zctas(cb = TRUE, year = 2020, progress_bar = FALSE)
geo_zctas_sim <- geo_zctas_sim[
  geo_zctas_sim$GEOID20 %in% zcta_county$id,
  c("GEOID20", "ALAND20", "AWATER20")
] |>
  st_transform(32119)
names(geo_zctas_sim)[1:3] <- c("id", "ALAND", "AWATER")
geo_zctas_sim <- merge(geo_zctas_sim, zcta_county, by = "id")
geo_zctas_sim <- geo_zctas_sim[order(geo_zctas_sim$id), ]
geo_zctas_sim <- geo_zctas_sim[, c("id", "county", "ALAND", "AWATER")]
row.names(geo_zctas_sim) <- NULL

# Demographic table: long by ZCTA and age band, as a plain `data.table`
populations_zctas_sim <- acs |>
  merge(age_vars, by = "variable") |>
  merge(zcta_county, by.x = "GEOID", by.y = "id")
populations_zctas_sim <- populations_zctas_sim[,
  .(population = sum(estimate)),
  by = .(id = GEOID, county, age_min, age_max)
]
setorder(populations_zctas_sim, id, age_min)

usethis::use_data(
  geo_zctas_sim,
  populations_zctas_sim,
  overwrite = TRUE,
  compress = "xz"
)
