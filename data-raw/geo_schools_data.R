# Generates package dataset `geo_schools_sim`.
#
# Synthetic school locations for the 24 simulated schools in
# `imuGAP::locations_sim`. We place each school at a random point inside a
# Census Block Group (CBG) of its county, choosing CBGs in proportion to their
# school-age population, so the points have no connection to real schools.
# School type follows the school name: "Elementary" schools are public,
# "Academy" schools are private, and the rest are charter schools.
#
# Depends on `geo_cbgs_sim` and `populations_cbgs_sim`: run
# `data-raw/cbgs_data.R` first.
#
# Run from the package root: `Rscript data-raw/geo_schools_data.R`.

library(sf)
library(data.table)

load("data/geo_cbgs_sim.rda")
load("data/populations_cbgs_sim.rda")
data("locations_sim", package = "imuGAP")

set.seed(20261210L)

schools <- as.data.table(locations_sim)[
  parent_id %in% unique(geo_cbgs_sim$county),
  .(id = loc_id, county = parent_id)
]
schools[,
  school_type := fcase(
    grepl("Elementary", id, fixed = TRUE) , "Public"  ,
    grepl("Academy", id, fixed = TRUE)    , "Private" ,
    default = "Charter"
  )
]

# School-age (5 to 17) population per CBG drives where schools land
school_age <- populations_cbgs_sim[
  age_min >= 5L,
  .(population = sum(population)),
  by = .(id, county)
]
schools[,
  cbg_id := {
    pool <- school_age[county == .BY$county]
    sample(pool$id, .N, replace = TRUE, prob = pool$population + 1)
  },
  by = county
]

# `st_sample()` can return fewer points than requested for small polygons, so
# draw one point at a time until each school has a location.
sample_point <- function(polygon) {
  repeat {
    pt <- st_sample(polygon, size = 1L)
    if (length(pt) == 1L) {
      return(pt)
    }
  }
}

cbg_planar <- st_transform(geo_cbgs_sim, 32119)
points <- lapply(schools$cbg_id, function(cbg) {
  sample_point(st_geometry(cbg_planar[cbg_planar$id == cbg, ]))
})

geo_schools_sim <- st_sf(
  schools[, .(id, county, school_type)],
  geometry = do.call(c, points)
) |>
  st_transform(4326)

usethis::use_data(geo_schools_sim, overwrite = TRUE, compress = "xz")
