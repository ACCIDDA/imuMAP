# Script to generate package datasets: cbgs_geo, cbgs_demographics
# Matches simulated school counties in imuGAP for 3 North Carolina counties

library(tidycensus)

# use get_acs to get CBG polygon and demographic data
data_acs <- get_acs(
  geography = "block group",
  # extract bg level population size for males under 5 year and females under 5 years; age groups have different variable names
  variables = c("B01001_003", "B01001_027"), 
  state = "NC",
  county = c("Haywood", "Jackson", "Transylvania"),
  geometry = TRUE,
  year = 2024,
  keep_geo_vars = TRUE
)   %>% group_by(GEOID, COUNTYFP, ALAND, AWATER) %>% summarise(pop_0to5 = sum(estimate)) %>% 
  # rename counties based on imuGAP simulated county names
  mutate(county = case_when(
    COUNTYFP == "087" ~ "Scruggs",
    COUNTYFP == "099" ~ "Simone",
    COUNTYFP == "175" ~ "Watson"
  ))

# split into spatial and demographic data frames
cbgs_geo <-  data_acs %>% select(GEOID, county, ALAND, AWATER, geometry) %>% rename("id" = "GEOID")
cbgs_demographics <- data_acs %>% select(GEOID, county, pop_0to5) %>% st_drop_geometry() %>% rename(c("id" = "GEOID", "population" = "pop_0to5"))

# save data
usethis::use_data(cbgs_geo)
usethis::use_data(cbgs_demographics)
