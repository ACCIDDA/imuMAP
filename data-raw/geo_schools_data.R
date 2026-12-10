# Script to generate package dataset: geo_schools_sim
# Matches simulated school locations in imuGAP for 3 North Carolina counties

library(sf)
library(data.table)
library(tigris)
options(tigris_use_cache = TRUE)

dir.create("data", showWarnings = FALSE)

# 1. School points
sch_shp <- st_read(
  "/home/holism/workspaces/ACCIDDA/nc_measles/data/school_geodata/geocoded_addresses_arcgis.shp",
  quiet = TRUE
)
gis_key <- as.data.table(readRDS(
  "/home/holism/workspaces/ACCIDDA/nc_measles/output/NC/gis_translate.rds"
))
unit_key <- as.data.table(readRDS(
  "/home/holism/workspaces/ACCIDDA/nc_measles/output/NC/unit_key.rds"
))
res_dt <- as.data.table(readRDS(
  "/home/holism/workspaces/ACCIDDA/nc_measles/output/NC/cleaned_data.rds"
))

counties <- c(44, 50, 88)
s2024 <- res_dt[enc_unit_id %in% counties & year == 2024]
s2024[unit_key, on = .(unit_id), orig_name := i.name]
s2024[unit_key, on = .(unit_id), subtype := i.subtype]
s2024[gis_key, on = .(unit_id), USER_id := i.USER_id]

county_map <- c("44" = "Scruggs", "50" = "Simone", "88" = "Watson")
school_names <- c(
  "Chickadee Elementary",
  "Nuthatch Academy",
  "Blue Heron School",
  "Flycatcher Elementary",
  "Bluebird Learning Center",
  "Catbird Academy",
  "Finch Elementary",
  "Sparrow School",
  "Towhee Children's Academy",
  "Warbler Elementary",
  "Egret Elementary",
  "Cardinal Academy",
  "Bunting School",
  "Tanager Academy",
  "Oriole Youth Academy",
  "Grosbeak Learning Center",
  "Junco Elementary",
  "Meadowlark School",
  "Goldfinch Elementary",
  "Mockingbird Academy",
  "Kinglet Learning Center",
  "Vireo School",
  "Kingfisher Academy",
  "Cormorant Elementary"
)

s2024[, county := county_map[as.character(enc_unit_id)]]
s2024[, id := school_names[.I]]

m_shp <- merge(
  sch_shp[, c("USER_id", "geometry")],
  s2024[, .(USER_id, id, county, school_type = subtype)],
  by = "USER_id"
)
m_shp <- m_shp[order(match(m_shp$id, school_names)), ]
geo_schools_sim <- m_shp[, c("id", "county", "school_type", "geometry")]
st_geometry(geo_schools_sim) <- "geometry"
geo_schools_sim <- st_transform(geo_schools_sim, 4326)

usethis::use_data(geo_schools_sim)