# Getting Started: Typical Workflow

## Overview

Public health organizations often face issues where they have data
relevant to a decision they face, but those data don’t match their
specific needs. For example, you might collect vaccination uptake via
school enrollment but need to plan catch-up campaigns around a different
geography, like census blocks.

`imuMAP` (*Immunity: Mapping, Aggregation, and Projection*) addresses
this mismatch. Provide the source coverage you have, by its natural
where and who, then the target geography and population groups you want,
and `imuMAP` will take care of reprojecting your source data into your
target perspective. With `imuMAP` you can:

1.  **Re-project coverage onto compatible geography.** For example,
    spread school-level estimates onto census block groups or any other
    containing geographical divisions
2.  **Respect how people connect to places.** For example, you can
    restrict distribution to known boundaries (e.g. school districts),
    or apply distance-weighting (e.g. likely willingness to travel to
    private schools).
3.  **Weight by who lives where.** Allocation respects the density data
    you provide.

This guide walks through an end-to-end re-projection, from school-based,
grade-level coverage to census block groups by 5 year age bands. In a
separate [companion
guide](https://accidda.github.io/imuMAP/articles/zcta.md), we
demonstrate doing the re-projection to zip-code based populations. This
example uses synthetic school locations and data from the
[`imuGAP`](https://accidda.github.io/imuGAP) package and real census
geography, so you can run every step. The `imuGAP` package solves a
distinct vaccination data problem (when you have a bunch of different,
patchy data streams you want to integrate into a unified standard view),
but `imuMAP` can consume any source data that matches the schema
described below.

------------------------------------------------------------------------

## Workflow Outline

`imuMAP` transforms coverage estimates from the places and populations
they were measured or estimated for, such as schools, onto desired
targets, such as census block groups. In the typical `imuMAP` workflow,
you describe both sets of places and population breakdowns in them,
`imuMAP` verifies those fit together, and you can optionally provide
other constraints on how to allocate from one onto the other. You can
think of the `imuMAP` workflow as a few distinct stages:

1.  data transformation:
    [`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md),
    and then
    [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
2.  setting up allocation model:
    [`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md)
3.  and finally calculating the coverage values for the target:
    [`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)

![imuMAP spatial allocation pipeline
architecture.](figures/workflow.svg)

imuMAP spatial allocation pipeline architecture.

### Transformation

You can skip manually doing the first step, as canonicalization will
occur automatically within
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md).
However, we recommend you do this step when initially setting up an
analysis or troubleshooting. This canonicalization step performs several
compatibility checks and otherwise prepares the data for the
reallocation step, and you can inspect the intermediate products if you
do the step yourself.

The source and target must be compatible ways to represent the same
notional population in the same space. For example, a collection of
point populations in one-year increments (e.g. grades in schools) versus
a collection of areal populations in age bands (e.g. census block groups
by 5-year spans). In general, the *target geography* must enclose the
*source geography* (e.g. all of the schools must be contained in the
provided census block groups) and the *source demography* must enclose
the *target demography*. The canonicalization steps also ensure other
data requirements, like consistent, continuous age-bands within an
input, matching geographic and demographic IDs, among other constraints;
see the [function
reference](https://accidda.github.io/imuMAP/reference/index.md) for
details.

### Allocation Rules

The second step is also optional, though we expect you will want to
provide some allocation rules via
[`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md).
By default,
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
weights each target by its population and by its distance from the
source (a gravity kernel), with no eligibility limits. The allocation
rules let you set constraints, like school district boundaries or
straight-line distance weighting, to govern allocation from the source
to the target.

### Re-Projection

Given the input, output, and allocation specifications,
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
will calculate connections between the source and target arrangements,
subject to the allocation constraints, then compute the coverage result
for the target population arrangement. If you imagine the setup as
source geography $`\times`$ demography $`\times`$ coverage equals target
geography $`\times`$ demography $`\times`$ coverage,
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
takes in all of the elements except target coverage, uses them to solve
for that missing coverage, and then emits the target demography object
with coverage values attached (now mirroring the input source demography
object). A target that no source reaches gets `NA` coverage, which is
deliberately distinct from 0 coverage: `NA` means there is no
information, while 0 means that no one is vaccinated.

------------------------------------------------------------------------

## 1. Loading Packages and Input Data

In this vignette, we will walk through an example application to project
vaccination coverage from school-level to census block groups (CBGs).
However, as described above, this process can be implemented for
re-projection on to any spatial scale for any point-level surveillance
data of interest.

We begin by loading the packages and settings that the whole vignette
uses. The coverage estimates come from the example model fit in
`imuGAP`, so to run the vignette step by step you need `imuGAP`
installed as well:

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

The source datasets should include the surveillance data along and the
point location (coordinates) of the source.

As an example, we consider simulated latent immune coverage estimates
from `imuGAP`, which are estimated across age-groups on a yearly scale.
We specifically use coverage estimates for kindergartners and consider a
data set of 24 school point locations (`geo_schools_sim`) categorized by
institutional type (`Public`, `Private`, `Charter`) and home county
(`Scruggs`, `Simone`, `Watson`).

We then load the simulated school locations from `imuMAP`:

``` r

data(geo_schools_sim)
```

`imuGAP` ships an example model fit, `fit_sim`, rather than its
predictions, because predicting from a fit takes under a second. We
predict coverage “now” at every location for the age band the Census
population data use, ages 5 to 9, and both doses, at the latest time the
fit covers every age in the band. `imuGAP` predicts coverage for an age
range by mixing its single ages, weighted equally by default.
[`imuGAP::predict.imugap_fit()`](https://accidda.github.io/imuGAP/reference/predict.imugap_fit.html)
uses the last 100 posterior draws and warns that it does not check
whether so few draws are adequate; we silence that warning here.

``` r

data("fit_sim", "locations_sim", "populations_sim", package = "imuGAP")
locs <- imuGAP::canonicalize_locations(locations_sim)

# Predict coverage for the Census age band [5, 10), ages 5 to 9. In snapshot
# mode `cohort` is the birth cohort of the oldest age in the band; the latest
# time the fit covers every age in the band puts the youngest age in the last
# modeled cohort, so the oldest age is `(ageband_max - 1) - ageband_min` cohorts
# earlier.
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

predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)
#> 
#>  Elapsed Time: 0.012 seconds (Generated Quantities)
```

From these predictions, we extract the median first-dose coverage
estimates for children aged 5 to 9 at each school and county:

``` r

pred_sum <- summary(predict_sim)

# extract median school coverage
schools_sim <- pred_sum[
  loc_id %in% geo_schools_sim$id & dose == 1,
  .(id = loc_id, coverage = q50, age_min, age_max)
]

# extract median county coverage
county_sim <- pred_sum[
  loc_id %in% c("Scruggs", "Simone", "Watson") & dose == 1,
  .(id = loc_id, coverage = q50)
]
```

### Target data

The target data should describe the target polygon geometries and
population demographics.

For US-based analysis, the `get_census` function from the tidycensus
package can be used to extract American Community Survey (ACS)
population data (by age-groups if required) as well as polygon
geometries at the desired spatial scale (CBG, census tracts, division,
etc.).

We consider target data sets comprising 113 CBG polygon geometries
(`geo_cbgs_sim`) and child population counts by age band
(`populations_cbgs_sim`). We derived both from American Community Survey
data for three western North Carolina counties and relabeled the
counties with the simulated `imuGAP` county names. The script
`data-raw/cbgs_data.R` in the package source shows the full
construction; the core query looks like this:

``` r

library(tidycensus)

acs <- get_acs(
  geography = "block group",
  # male and female counts for ages 0-4, 5-9, 10-14, and 15-17
  variables = sprintf("B01001_%03d", c(3:6, 27:30)),
  state = "NC",
  county = c("Haywood", "Jackson", "Transylvania"),
  geometry = TRUE,
  year = 2024
)
```

For this vignette, you can load these datasets directly from the
package:

``` r

data(geo_cbgs_sim)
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

### Data visualization

The simulated school and county coverage data (i.e., the source data)
can be visualized as given below:

Show plotting code

``` r

# Dissolve inner CBG borders into county outlines, then add county coverage
county_shapes <- split(sf::st_geometry(geo_cbgs_sim), geo_cbgs_sim$county)
counties_sf <- sf::st_sf(
  county = names(county_shapes),
  geometry = do.call(c, lapply(county_shapes, sf::st_union))
) |>
  merge(county_sim, by.x = "county", by.y = "id")

# Join school coverage onto the school locations
schools_geom <- merge(geo_schools_sim, schools_sim, by = "id", all.x = TRUE)

all_cov <- c(counties_sf$coverage, schools_geom$coverage)
lo <- min(all_cov, na.rm = TRUE)
hi <- plogis(2 * qlogis(mid) - qlogis(lo)) # mirror of lo around 95% on the logit scale

scale_cov <- scale_fill_gradientn(
  colours = rev(piyg), # cream lands at 95% automatically
  limits = c(lo, hi), trans = "logit",
  oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "Coverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

ggplot() +
  # CBG polygons with no borders
  geom_sf(data = geo_cbgs_sim, fill = NA, color = NA) +
  # Layer 2: County outlines with coverage
  geom_sf(
    data = counties_sf, aes(fill = coverage),
    color = "black", linewidth = 0.4, alpha = 0.90
  ) +
  scale_cov +
  geom_sf(
    data = schools_geom, aes(fill = coverage),
    shape = 21, size = 4, color = "black", stroke = 0.8
  ) +
  theme_void()
```

## ![](imuMAP_files/figure-html/mapping_data-1.png)

## 2. Input Canonicalization

`imuMAP` enforces schema requirements on input spatial geometries and
demographic tables.
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
checks the source and target geometries, puts them in one CRS, and
returns them as `list(source = , target = )`.
[`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
then checks the source and target demographic tables against that
geography: every school and CBG in the geography needs demographic rows,
and rows for places outside the geography are dropped with a message.
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
accepts either these canonical objects or plain
`list(source = , target = )` inputs, which it canonicalizes itself.

The census block groups in `geo_cbgs_sim` use the North Carolina State
Plane coordinate system (EPSG:32119), which measures distances in
metres. The schools use longitude and latitude (WGS 84), so
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
moves them into the block groups’ coordinate system:

``` r

# Canonicalize spatial objects: verifies schemas and harmonizes CRS;
# the source moves into the target's CRS
geo <- canonicalize_geography(source = geo_schools_sim, target = geo_cbgs_sim)
geo
#> <imumap_geography>
#> 
#> Source:
#> Simple feature collection with 24 features and 3 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 216669.4 ymin: 154087.4 xmax: 272659.6 ymax: 215625.7
#> Projected CRS: NAD83 / North Carolina
#> First 3 features:
#>                     id  county school_type                  geometry
#> 1 Chickadee Elementary Scruggs      Public POINT (249087.1 215625.7)
#> 2     Nuthatch Academy Scruggs     Private POINT (251699.4 205172.9)
#> 3    Blue Heron School Scruggs     Charter POINT (246443.7 197266.4)
#> 
#> Target:
#> Simple feature collection with 113 features and 4 fields
#> Geometry type: MULTIPOLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 213499.1 ymin: 146572.2 xmax: 284004.6 ymax: 233858.8
#> Projected CRS: NAD83 / North Carolina
#> First 3 features:
#>             id  county    ALAND  AWATER                       geometry
#> 1 370879201011 Scruggs 87576133 1188807 MULTIPOLYGON (((238053.6 23...
#> 2 370879201012 Scruggs 13820534   23960 MULTIPOLYGON (((244101.1 20...
#> 3 370879201013 Scruggs 17547391       0 MULTIPOLYGON (((240292 2118...
```

The demographic tables pair each school’s modeled coverage for ages 5 to
9 with its enrollment, and each CBG with its population in the same age
band. We only have kindergarten enrollment for the schools, so we use it
as a measure of each school’s relative size:

``` r

# Kindergarten enrollment per school, from the latest observed cohort - we use
# simulated observed data to get the enrollment size
school_enrollment <- imuGAP::observations_sim[
  cohort == 28 & dose == 2 & age_min == 5,
  .(id = loc_id, population = sample_n)
]
schools_k <- merge(schools_sim, school_enrollment, by = "id")[
  ,
  .(id, population, coverage, age_min, age_max)
]
cbgs_k <- populations_cbgs_sim[
  age_min == ageband_min & age_max == ageband_max,
  .(id, population, age_min, age_max)
]

# Canonicalize demographic data against the canonical geography
demo <- canonicalize_demography(
  source = schools_k,
  target = cbgs_k,
  geography = geo
)
demo
#> <imumap_demography>
#> Sources:    24
#> Targets:    113
#> Age bands:  [5, 10)
```

------------------------------------------------------------------------

## 3. Institutional Eligibility

Schools draw students under different constraints depending on their
type. You can express these constraints as eligibility rules:

1.  **Public schools**: Students are typically constrained to reside
    within the school’s local school district / home county
    (`match_cols = "county"`).
2.  **Private and Charter schools**: Students can attend from across
    county boundaries up to a maximum commuting threshold (e.g., 40 km).

``` r

# Rule 1: Public schools restricted to CBGs within the same county
rule_pub <- eligibility_rule(
  source_filter = list(school_type = "Public"),
  match_cols    = "county"
)

# Rule 2: Private and charter schools draw within a 40 km regional radius
rule_priv <- eligibility_rule(
  source_filter = list(school_type = c("Private", "Charter")),
  max_distance  = 40000
)
```

------------------------------------------------------------------------

## 4. Distance Decay and Allocation Rules

We model the probability that a child in a census block group attends a
given school with a distance-decay kernel weighted by the destination
CBG’s population.
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
measures the distance from each school to each CBG centroid, in the
metric CRS that
[`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
harmonized, and gives no weight to any pair the eligibility rules
exclude.

Here, we define a gravity/power decay kernel
($`w_{ij} \propto d_{ij}^{-\beta}`$) and collect it with the eligibility
rules in
[`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md):

``` r

alloc_options <- imumap_options(
  kernel_options = kernel_options(kernel = "power", params = list(power = 2.0)),
  eligibility = eligibility_rules(rule_pub, rule_priv)
)

alloc_options
#> <imumap_options>
#> Allocation:       single pass
#> Kernel:           power
#> Eligibility:      imumap_eligibility_rules
#> Max distance:     Inf
#> Oversubscription: clamp
#> Sparse matrices:  TRUE
```

[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
normalizes each school’s weights to sum to 1.0, which keeps total
student enrollment conserved when it allocates across CBGs.

------------------------------------------------------------------------

## 5. Distributing Coverage from Schools to Census Block Groups

With the inputs and allocation rules in place, we project coverage
estimates from `imuGAP` onto the target CBGs.

``` r

# Re-project modeled coverage onto census block groups
cbg_modeled <- reproject(
  geography  = geo,
  demography = demo,
  options    = alloc_options
)

head(cbg_modeled)
#>              id age_min age_max population allocated_population  coverage
#>          <char>   <int>   <int>      <num>                <num>     <num>
#> 1: 370879201011       5      10         57             5.958621 0.9560060
#> 2: 370879201012       5      10         26             6.970929 0.9535991
#> 3: 370879201013       5      10         16             3.364940 0.9536550
#> 4: 370879201014       5      10          0             0.000000        NA
#> 5: 370879201021       5      10         19             1.735979 0.9576124
#> 6: 370879201022       5      10        146            28.589006 0.9549531
```

### Propagating Full Posterior Uncertainty

\[TODO: propagate posterior draws through
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md);
its contract does not cover draws yet.\]

------------------------------------------------------------------------

## 6. Geospatial Mapping & Visual Summaries

We merge the re-projected coverage estimates back onto the target census
block group polygons so we can visualize the continuous spatial
distribution of vaccine coverage:

Show plotting code

``` r

# Join allocated coverage to planar CBG polygons
cbg_map <- merge(geo_cbgs_sim, cbg_modeled, by = "id")

# Shared limits for all three layers, so the county and CBG maps use the same scale
all_cov <- c(cbg_map$coverage, schools_geom$coverage)
lo <- min(all_cov, na.rm = TRUE)
hi <- plogis(2 * qlogis(mid) - qlogis(lo)) # mirror of lo around 95% on the logit scale

scale_cov <- scale_fill_gradientn(
  colours = rev(piyg), # cream lands at 95% automatically
  limits = c(lo, hi), trans = "logit",
  oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "Coverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

# 2. Plot CBGs without borders, then overlay county borders w/ county and school coverage
ggplot() +
  # Layer 1: CBG fill data with no borders
  geom_sf(data = cbg_map, fill = NA, color = NA) +
  # Layer 2: County outlines with transparent fill
  geom_sf(
    data = counties_sf, aes(fill = coverage),
    color = "black", linewidth = 0.4, alpha = 0.90
  ) +
  # scale_fill_viridis_c(option = "inferno", begin = 0.3, end = 0.9, direction = -1) +
  scale_cov +
  geom_sf(
    data = schools_geom, aes(fill = coverage),
    shape = 21, size = 4, color = "black", stroke = 0.8
  ) +
  theme_void()
```

![](imuMAP_files/figure-html/map_projected_coverage-1.png)

Show plotting code

``` r


# Map of CBGs with school and projected CBG coverage
ggplot() +
  geom_sf(data = cbg_map, aes(fill = coverage), alpha = 0.90) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  geom_sf(
    data = schools_geom, aes(fill = coverage),
    shape = 21, size = 4, color = "black", stroke = 0.8
  ) +
  scale_cov +
  theme_void()
```

![](imuMAP_files/figure-html/map_projected_coverage-2.png)

We also look at the distribution of unvaccinated children based on the
projected CBG coverage.

Show plotting code

``` r

# Counts of children per CBG from projected coverage and known population
cbg_kids <- cbg_modeled[, .(id, population, coverage)]
cbg_kids[, `:=`(
  vaccinated   = population * coverage,
  unvaccinated = population * (1 - coverage)
)]

# Join the counts to the CBG polygons
cbg_map <- merge(geo_cbgs_sim, cbg_kids, by = "id")

# Same palette as the coverage maps, magenta marks the worse end in both maps
scale_unvax <- scale_fill_gradientn(
  colours = piyg,
  limits = c(0, NA),
  trans = "sqrt", # counts are skewed, so spread out the low end
  labels = scales::label_number(accuracy = 1),
  name = "Unvaccinated\nchildren",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

# School coverage on the same scale as the coverage maps above (`lo` and
# `hi` from that chunk). The CBGs use the fill scale, so the schools use the
# colour scale: a coloured point drawn over a slightly larger black one
scale_school_cov <- scale_colour_gradientn(
  colours = rev(piyg),
  limits = c(lo, hi), trans = "logit",
  oob = squish_all,
  breaks = cov_breaks,
  labels = scales::label_percent(accuracy = 0.1),
  name = "School\ncoverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

# Draw each school's black ring and coloured disc together, school by school,
# so a school's disc never covers a neighbouring school's ring
school_layers <- lapply(seq_len(nrow(schools_geom)), function(i) {
  school <- schools_geom[i, ]
  list(
    geom_sf(data = school, shape = 16, size = 4.6, color = "black"),
    geom_sf(data = school, aes(color = coverage), shape = 16, size = 3.4)
  )
})

ggplot() +
  geom_sf(data = cbg_map, aes(fill = unvaccinated)) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  school_layers +
  scale_unvax +
  scale_school_cov +
  theme_void() +
  theme(legend.box = "horizontal") # two legends side by side
```

![Projected number of unvaccinated kindergarten-age children by census
block group, with school locations
overlaid.](imuMAP_files/figure-html/map_unvaccinated-1.png)

Projected number of unvaccinated kindergarten-age children by census
block group, with school locations overlaid.

### Coverage Distribution Summary

We can compare the empirical distribution of coverage across census
block groups with the distribution at the originating school facilities:

``` r

# Summary statistics
summary(schools_k$coverage)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  0.7062  0.9309  0.9481  0.9270  0.9720  0.9883
summary(cbg_modeled$coverage)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.     NAs 
#>  0.8578  0.9397  0.9479  0.9431  0.9536  0.9795      11
```

The resulting maps reveal spatial variation in immunity across
residential areas that were previously obscured when viewing discrete
school facilities in isolation.

------------------------------------------------------------------------

## Summary

This workflow shows how `imuMAP`:

1.  **Ingests and canonicalizes** spatial layers (`geo_schools_sim`,
    `geo_cbgs_sim`) and demographic distributions
    (`populations_cbgs_sim`).
2.  **Builds reusable distance and eligibility matrices** that account
    for school district boundaries and catchment areas.
3.  **Applies distance-decay kernels** with population weighting to
    construct normalized spatial allocation matrices.
4.  **Distributes `imuGAP` coverage estimates** from point-level
    reporting facilities into continuous census block group geographies.
