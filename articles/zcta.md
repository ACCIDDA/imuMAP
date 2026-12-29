# Projecting Coverage onto ZIP Code Tabulation Areas

## Overview

This vignette projects school-level kindergarten coverage onto ZIP Code
Tabulation Areas (ZCTAs) instead of the census block groups (CBGs) in
the [main
vignette](https://accidda.github.io/imuMAP/articles/imuMAP.md). ZCTAs
are Census Bureau-defined geographic areal representations of ZIP Codes
that are built using census tabulation blocks (i.e., polygon-based
units). They allow for the mapping and geographical analyses of the ZIP
Codes dataset (where ZIP Codes are stored as one component of addresses
tied to delivery points, resulting in a point-based dataset).

The workflow to project coverage at this spatial scale is the same as
that for CBGs: you describe the source and target places and
populations, `imuMAP` checks that they fit together, and
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
spreads coverage from one onto the other. Details and context for each
step are discussed in the [main
vignette](https://accidda.github.io/imuMAP/articles/imuMAP.md). This
vignette focuses on what changes when the target is a ZCTA.

------------------------------------------------------------------------

## 1. Loading Packages and Input Data

We begin by loading the packages and settings that the whole vignette
uses:

``` r

library(imuMAP)
library(imuGAP)
library(ggplot2)
```

Show shared plot settings

``` r

theme_set(
  theme_void() +
    theme(
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )
)

# a diverging palette for coverage, centred on 95%
piyg <- c(
  "#276419", "#4d9221", "#7fbc41", "#b8e186", "#e3efb4", "#fbefbe",
  "#f9d3df", "#f1b6da", "#de77ae", "#c51b7d", "#8e0152"
)
mid <- 0.95
cov_breaks <- c(0.80, 0.85, 0.90, 0.925, 0.95, 0.975, 0.99)
squish_all <- function(x, range) scales::squish(x, range, only.finite = FALSE)
```

### Source data

As in the [main
vignette](https://accidda.github.io/imuMAP/articles/imuMAP.md), we load
in the source data from `imuMAP` and the `imuGAP` example predicted
coverage.

Show source data code

``` r

data(geo_schools_sim, package = "imuMAP")
```

``` r

data("fit_sim", "locations_sim", "populations_sim", package = "imuGAP")
locs <- imuGAP::canonicalize_locations(locations_sim)

# Predict coverage for the Census age band [5, 10), ages 5 to 9, at the latest
# time the fit covers every age in the band (see the CBG vignette)
ageband_min <- 5L
ageband_max <- 10L
reference_cohort <- max(populations_sim$cohort) -
  ((ageband_max - 1L) - ageband_min)
target_sim <- imuGAP::create_target(
  location = locs$loc_id,
  age_min = ageband_min,
  age_max = ageband_max,
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)
pred_sum <- summary(predict(fit_sim, target = target_sim, posterior_size = 100))
#> 
#>  Elapsed Time: 0.016 seconds (Generated Quantities)

schools_sim <- pred_sum[
  loc_id %in% geo_schools_sim$id & dose == 1,
  .(id = loc_id, coverage = q50, age_min, age_max)
]
county_sim <- pred_sum[
  loc_id %in% c("Scruggs", "Simone", "Watson") & dose == 1,
  .(id = loc_id, coverage = q50)
]
```

### Target data

The target data sets comprise 28 ZCTA polygon geometries
(`geo_zctas_sim`) and child population counts by age band
(`populations_zctas_sim`) for three western North Carolina counties with
the counties relabeled using the simulated `imuGAP` county names.

Because ZCTAs cross county (and sometimes state) lines, we determined
this set of ZCTAs using the Census Bureau’s 2020 ZCTA-to-county
relationship file which reports the land area each ZCTA shares with each
county. We kept every ZCTA with any land in our three counties of
interest, so the ZCTAs cover the counties completely, and assigned each
ZCTA to whichever of the three counties holds the largest share of its
land. The script `data-raw/zctas_data.R` in the package source shows the
full construction; the core steps are as follows:

``` r

library(tidycensus)

# Land area each ZCTA shares with each county
rel <- fread(
  "https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/tab20_zcta520_county20_natl.txt",
  sep = "|",
  colClasses = "character"
)

# Keep ZCTAs with land in the three study counties (Haywood, Jackson, and
# Transylvania), then assign each to the study county with the most of its land
rel[, AREALAND_PART := as.numeric(AREALAND_PART)]
zcta_county <- rel[
  GEOID_ZCTA5_20 != "" &
    GEOID_COUNTY_20 %in% c("37087", "37099", "37175") &
    AREALAND_PART > 0
][
  order(-AREALAND_PART),
  .SD[1L],
  by = .(id = GEOID_ZCTA5_20)
]

# Child population by age band; the Census API cannot filter ZCTAs by state,
# so we request the selected ZCTAs by code
acs <- get_acs(
  geography = "zcta",
  variables = sprintf("B01001_%03d", c(3:6, 27:30)),
  zcta = zcta_county$id,
  year = 2024
)

# 2020 boundaries, which match every ACS release from 2020 onward
zctas <- tigris::zctas(cb = TRUE, year = 2020)
```

For this vignette, you can load both data sets directly from the
package:

``` r

data(geo_zctas_sim, package = "imuMAP")
data(populations_zctas_sim, package = "imuMAP")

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

The following map shows the source data on the ZCTAs: each ZCTA takes
the modeled coverage of its assigned county, and the circles show the
modeled coverage at each school. The black lines mark the county
boundaries:

Show plotting code

``` r

# County outlines, dissolved from the CBGs, which nest within counties
data(geo_cbgs_sim, package = "imuMAP")
county_shapes <- split(sf::st_geometry(geo_cbgs_sim), geo_cbgs_sim$county)
counties_sf <- sf::st_sf(
  county = names(county_shapes),
  geometry = do.call(c, lapply(county_shapes, sf::st_union))
)

# Each ZCTA takes its assigned county's coverage; schools take their own
zcta_county_cov <- merge(geo_zctas_sim, county_sim, by.x = "county", by.y = "id")
schools_geom <- merge(geo_schools_sim, schools_sim, by = "id", all.x = TRUE)

# Mirror the lowest coverage around 95% on the logit scale, so cream marks 95%
lo <- min(c(county_sim$coverage, schools_geom$coverage), na.rm = TRUE)
hi <- plogis(2 * qlogis(mid) - qlogis(lo))

scale_cov <- scale_fill_gradientn(
  colours = rev(piyg),
  limits = c(lo, hi), trans = "logit", oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "Coverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

ggplot() +
  geom_sf(
    data = zcta_county_cov, aes(fill = coverage),
    color = "white", linewidth = 0.2, alpha = 0.90
  ) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  # geom_sf(
  #   data = schools_geom, aes(fill = coverage),
  #   shape = 21, size = 4, color = "black", stroke = 0.8
  # ) +
  scale_cov
```

![ZCTAs filled with the modeled coverage of their assigned county, with
county boundaries in black and school coverage in the
circles.](zcta_files/figure-html/zcta_map_selection-1.png)

ZCTAs filled with the modeled coverage of their assigned county, with
county boundaries in black and school coverage in the circles.

Because we kept every ZCTA that has any share of land lying within the
three counties, several ZCTAs reach past the county boundaries (black
outlines).

Read the ZCTA results with this overhang in mind. Each ZCTA population
counts every child in the ZCTA, including children who live outside the
three counties, while the source data only includes schools inside them.
Some ZCTAs lie mostly outside, so their projected coverage and numbers
of unvaccinated children describe many children whom these schools may
not serve. For the same reason, the ZCTAs hold more children in total
than the CBGs, and the two sets of results do not describe the same
population.

The following map compares the spatial reach of the two target
geographies. The CBGs nest within the counties and stop at their
boundaries, while the ZCTAs are larger and several extend well past
them:

Show plotting code

``` r

ggplot() +
  geom_sf(
    data = geo_cbgs_sim, aes(colour = "CBG", linetype = "CBG"),
    fill = NA, linewidth = 0.3, key_glyph = "path"
  ) +
  geom_sf(
    data = geo_zctas_sim, aes(colour = "ZCTA", linetype = "ZCTA"),
    fill = NA, linewidth = 0.6, key_glyph = "path"
  ) +
  geom_sf(
    data = counties_sf, aes(colour = "County", linetype = "County"),
    fill = NA, linewidth = 0.8, key_glyph = "path"
  ) +
  scale_colour_manual(
    name = "Boundary",
    values = c(CBG = "#e08214", ZCTA = "#2166ac", County = "black"),
    breaks = c("County", "ZCTA", "CBG")
  ) +
  scale_linetype_manual(
    name = "Boundary",
    values = c(CBG = "solid", ZCTA = "dashed", County = "solid"),
    breaks = c("County", "ZCTA", "CBG")
  )
```

![Boundaries of the CBGs (orange, solid) and ZCTAs (blue, dashed), with
county boundaries in
black.](zcta_files/figure-html/zcta_map_reach-1.png)

Boundaries of the CBGs (orange, solid) and ZCTAs (blue, dashed), with
county boundaries in black.

------------------------------------------------------------------------

## 2. Input Canonicalization

We canonicalize the inputs using
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
and
[`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md).
Note that three ZCTAs, ‘28721’, ‘28742’, and ‘28772’, consist of more
than one polygon, so
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
warns that later steps split each one into its polygons and divide its
population between them by area:

``` r

geo <- canonicalize_geography(source = geo_schools_sim, target = geo_zctas_sim)
#> Warning: 3 target feature(s) have more than one polygon part: '28721', '28742',
#> '28772'; later steps split each into its polygons and divide its population
#> between them in proportion to area; to avoid this warning or divide the
#> population differently, split these multipolygons (and their demographic data)
#> into separate features with their own IDs before canonicalization

# Kindergarten enrollment per school, from the latest observed cohort
school_enrollment <- imuGAP::observations_sim[
  cohort == 28 & dose == 2 & age_min == 5,
  .(id = loc_id, population = sample_n)
]
schools_k <- merge(schools_sim, school_enrollment, by = "id")[
  ,
  .(id, population, coverage, age_min, age_max)
]
zctas_k <- populations_zctas_sim[
  age_min == ageband_min & age_max == ageband_max,
  .(id, population, age_min, age_max)
]

demo <- canonicalize_demography(
  source = schools_k,
  target = zctas_k,
  geography = geo
)
demo
#> <imumap_demography>
#> Sources:    24
#> Targets:    28
#> Age bands:  [5, 10)
```

------------------------------------------------------------------------

## 3. Institutional Eligibility

We use the exact same eligibility rules as for the CBG projections
([main vignette](https://accidda.github.io/imuMAP/articles/imuMAP.md)).
Public schools draw only from ZCTAs assigned to their own county and
private and charter schools draw from ZCTAs within 40 km.

``` r

rule_pub <- eligibility_rule(
  source_filter = list(school_type = "Public"),
  match_cols    = "county"
)
rule_priv <- eligibility_rule(
  source_filter = list(school_type = c("Private", "Charter")),
  max_distance  = 40000
)
```

------------------------------------------------------------------------

## 4. Coverage Projection

We project the modeled school coverage onto the ZCTAs, using the same
distance decay and allocation options as for the CBG projections.

``` r

alloc_options <- imumap_options(
  kernel_options = kernel_options(kernel = "power", params = list(power = 2.0)),
  eligibility = eligibility_rules(rule_pub, rule_priv)
)

zcta_modeled <- reproject(geography = geo, demography = demo, options = alloc_options)

head(zcta_modeled)
#>        id age_min age_max population allocated_population  coverage
#>    <char>   <int>   <int>      <num>                <num>     <num>
#> 1:  28707       5      10         46             6.307958 0.9426958
#> 2:  28708       5      10         29            12.548680 0.9500565
#> 3:  28712       5      10        824           282.857101 0.9593944
#> 4:  28716       5      10        974           339.050472 0.9502561
#> 5:  28717       5      10         62             3.281344 0.9577490
#> 6:  28718       5      10          0             0.000000        NA
```

------------------------------------------------------------------------

## 5. Mapping Projected Coverage

### Coverage by ZCTA

The following map shows projected kindergarten coverage by ZCTA, with
school coverage in the circles.

Show plotting code

``` r

zcta_map <- merge(geo_zctas_sim, zcta_modeled, by = "id")

# Rescale to include the projected ZCTA coverage, mirrored around 95% as above
lo <- min(c(zcta_map$coverage, schools_geom$coverage), na.rm = TRUE)
hi <- plogis(2 * qlogis(mid) - qlogis(lo))

scale_cov <- scale_fill_gradientn(
  colours = rev(piyg),
  limits = c(lo, hi), trans = "logit", oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "Coverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

ggplot() +
  geom_sf(data = zcta_map, aes(fill = coverage), color = "white", linewidth = 0.2) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  geom_sf(
    data = schools_geom, aes(fill = coverage),
    shape = 21, size = 4, color = "black", stroke = 0.8
  ) +
  scale_cov
```

![Projected kindergarten coverage by ZCTA, with school coverage in the
circles.](zcta_files/figure-html/zcta_map_coverage-1.png)

Projected kindergarten coverage by ZCTA, with school coverage in the
circles.

### Unvaccinated children by ZCTA

The following map provides an alternative representation of the results,
showing the projected number of unvaccinated kindergarten-age children
in each ZCTA with school coverage depicted by the circles:

Show plotting code

``` r

zcta_kids <- zcta_modeled[, .(id, unvaccinated = population * (1 - coverage))]
zcta_map <- merge(geo_zctas_sim, zcta_kids, by = "id")

scale_unvax <- scale_fill_gradientn(
  colours = piyg,
  limits = c(0, NA),
  trans = "sqrt", # counts are skewed, so spread out the low end
  labels = scales::label_number(accuracy = 1),
  name = "Unvaccinated\nchildren",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

# The ZCTAs use the fill scale, so the schools use the colour scale
scale_school_cov <- scale_colour_gradientn(
  colours = rev(piyg),
  limits = c(lo, hi), trans = "logit", oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "School\ncoverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

ggplot() +
  geom_sf(data = zcta_map, aes(fill = unvaccinated), color = "white", linewidth = 0.2) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  geom_sf(data = schools_geom, shape = 16, size = 4.6, color = "black") +
  geom_sf(data = schools_geom, aes(color = coverage), shape = 16, size = 3.4) +
  scale_unvax +
  scale_school_cov +
  theme(legend.box = "horizontal")
```

![Projected number of unvaccinated kindergarten-age children by ZCTA,
with school coverage in the
circles.](zcta_files/figure-html/zcta_map_unvaccinated-1.png)

Projected number of unvaccinated kindergarten-age children by ZCTA, with
school coverage in the circles.

Both these maps reveal spatial variation in immunity across residential
areas that were previously obscured when viewing discrete school
facilities in isolation.

### Coverage Distribution Summary

We can also compare the empirical distribution of coverage across ZCTAs
with the distribution at the originating school facilities:

``` r

# Summary statistics
summary(schools_k$coverage)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  0.7062  0.9309  0.9481  0.9270  0.9720  0.9883
summary(zcta_modeled$coverage)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.     NAs 
#>  0.8967  0.9449  0.9511  0.9469  0.9558  0.9632       2
```

------------------------------------------------------------------------

## 6. Comparing Census Block Groups (CBGs) and ZCTAs projections

We project the same school coverage onto the CBGs from the [main
vignette](https://accidda.github.io/imuMAP/articles/imuMAP.md), using
the same eligibility rules and allocation options, and map both results
on one color scale:

``` r

data(populations_cbgs_sim, package = "imuMAP")

geo_cbg <- canonicalize_geography(source = geo_schools_sim, target = geo_cbgs_sim)
cbgs_k <- populations_cbgs_sim[
  age_min <= 5 & age_max > 5,
  .(id, population, age_min, age_max)
]
demo_cbg <- canonicalize_demography(
  source = schools_k,
  target = cbgs_k,
  geography = geo_cbg
)
cbg_modeled <- reproject(
  geography = geo_cbg,
  demography = demo_cbg,
  options = alloc_options
)
```

Show plotting code

``` r

as_layer <- function(polygons, coverage, label) {
  layer <- merge(polygons[, "id"], coverage[, .(id, coverage)], by = "id")
  layer$target <- label
  layer
}
compare_map <- rbind(
  as_layer(geo_cbgs_sim, cbg_modeled, "Census Block Groups"),
  as_layer(geo_zctas_sim, zcta_modeled, "ZCTAs")
)

# Rescale to include both projections and the schools, mirrored around 95%
lo <- min(c(compare_map$coverage, schools_geom$coverage), na.rm = TRUE)
hi <- plogis(2 * qlogis(mid) - qlogis(lo))
scale_compare <- scale_fill_gradientn(
  colours = rev(piyg),
  limits = c(lo, hi), trans = "logit", oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "Coverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

ggplot() +
  # Default grey borders for the CBGs, white for the ZCTAs
  geom_sf(
    data = compare_map[compare_map$target == "Census Block Groups", ],
    aes(fill = coverage), alpha = 0.90
  ) +
  geom_sf(
    data = compare_map[compare_map$target == "ZCTAs", ],
    aes(fill = coverage), color = "white", linewidth = 0.2, alpha = 0.90
  ) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  geom_sf(
    data = schools_geom, aes(fill = coverage),
    shape = 21, size = 4, color = "black", stroke = 0.8
  ) +
  facet_wrap(~target, ncol = 1) +
  scale_compare
```

![Projected kindergarten coverage by census block group (top) and ZCTA
(bottom), with school coverage in the
circles.](zcta_files/figure-html/zcta_cbg_compare-1.png)

Projected kindergarten coverage by census block group (top) and ZCTA
(bottom), with school coverage in the circles.

The following summary compares the spread of projected coverage at the
two scales:

``` r

rbind(
  cbg = summary(cbg_modeled$coverage),
  zcta = summary(zcta_modeled$coverage)
)
#>           Min.   1st Qu.    Median      Mean   3rd Qu.      Max. NAs
#> cbg  0.8577992 0.9396917 0.9478563 0.9430726 0.9536410 0.9795275  11
#> zcta 0.8967181 0.9448515 0.9511392 0.9468951 0.9558197 0.9632164   2
```

------------------------------------------------------------------------

## Summary

This vignette shows how `imuMAP` projects school coverage onto ZIP Code
Tabulation Areas using the same workflow as that for projecting coverage
at the census block group level.
