# Getting Started: Typical Workflow

## Overview

The vaccination coverage data you have likely does not match the
geography you need. Tools like
[`imuGAP`](https://accidda.github.io/imuGAP) can make a unified story
out of disparate data like schools versus county versus state-wide
surveillance streams, but the relevant response work might best target a
different map entirely, like zip codes or census block groups.

`imuMAP` (*Immunity: Mapping, Aggregation, and Projection*) addresses
this mismatch. Provide the source coverage you have, by its natural
where and who, as well the target geography and population groups you
want. `imuMAP` reprojects coverage from your source to target. With
`imuMAP` you can:

1.  **Re-project coverage onto compatible geography.** For example,
    spread school-level estimates onto census block groups or any other
    containing geographical divisions
2.  **Respect how people connect to places.** For example, you can
    restrict distribution to known boundaries (e.g. school districts),
    or apply distance-weighting (e.g. likely willingness to travel to
    private schools).
3.  **Weight by who lives where.** Allocation respects the density data
    you provide.

This vignette walks through an end-to-end re-projection, from
school-level `imuGAP` estimates to a coverage map of census block
groups. The example uses synthetic school locations and real census
geometry, so you can run every step. We designed `imuMAP` to consume
`imuGAP` outputs directly, however the functions accept coverage from
any source once you shape inputs as described below.

------------------------------------------------------------------------

## Workflow Outline

`imuMAP` transforms coverage estimates from the places and populations
they were measured or estimated for, such as schools, onto desired
targets, such as Census Block Groups. In the typical `imuMAP` workflow,
you describe both sets of places and population breakdowns in them,
`imuMAP` verifies those fit together, and you then choose how to spread
coverage from one onto the other.

The source and target must be compatible ways to represent the same
notional population in the same space. For example, a collection of
point populations in one year increments (e.g. grades in schools) versus
a collection of areal populations in age bands (e.g. census block groups
by 5 year spans).

The `[reproject()]` step handles these checks automatically, but you can
check directly yourself using the `[canonicalize_*()]` functions. In
addition to the input and output geography and demography
specifications, you can provide allocation rules via
`[imumap_options()]`. The allocation rules let you provide additional
information, like school district boundaries or travel distance
weighting, to govern allocation from the source to the target.

Given the input, output, and allocation specifications, `imuMAP` weights
the connections between the source and target arrangements, then
iteratively allocates the population from the source to the target.

You can think of the `imuMAP` workflow a few distinct stages:

- data transformation: `[canonicalize_geography()]`, and then
  `[canonicalize_demography()]`
- setting up allocation model: `[imumap_options()]`
- and finally calculating the coverage values for the target:
  `[reproject()]`

![imuMAP spatial allocation pipeline
architecture.](figures/workflow.svg)

imuMAP spatial allocation pipeline architecture.

------------------------------------------------------------------------

## 1. Loading Packages and Input Data

In this vignette, we will walk through an example application to project
vaccination coverage from school-level to Census Block Groups
(CBG)-level. However, as described above, this process can be
implemented for re-projection on to any spatial scale for any
point-level surveillance data of interest.

### Source data

The source datasets should include the surveillance data along and the
point location (coordinates) of the source.

As an example, we consider simulated latent immune coverage estimates
from `imuGAP`, which are estimated across age-groups on a yearly scale.
We specifically use coverage estimates for kindergartners and consider a
data set of 24 school point locations (`geo_schools_sim`) categorized by
institutional type (`Public`, `Private`, `Charter`) and home county
(`Scruggs`, `Simone`, `Watson`).

We begin by loading `imuMAP` and `data.table`. The coverage estimates
come from the example model fit in `imuGAP`; we check that your
installed `imuGAP` provides it, and skip the sections that need it
otherwise:

``` r

library(imuMAP)
library(data.table)

# imuGAP example data used below; sections needing a missing one are skipped
imugap_data <- if (requireNamespace("imuGAP", quietly = TRUE)) {
  data(package = "imuGAP")$results[, "Item"]
} else {
  character()
}
has_observations <- "observations_sim" %in% imugap_data
has_predictions <- has_observations && "fit_sim" %in% imugap_data
```

> **Note:** the installed `imuGAP` does not provide `fit_sim`, so this
> vignette skips the sections that use modeled coverage.

We then load the simulated school locations from `imuMAP`:

``` r

data(geo_schools_sim)
```

`imuGAP` ships an example model fit, `fit_sim`, rather than its
predictions, because predicting from a fit takes under a second. We
predict coverage “now” at every location: a snapshot of ages 2 to 18 and
both doses, at the latest time the fit covers every age. This is the
standard `predict_sim` from the `imuGAP` examples.
[`predict()`](https://rdrr.io/r/stats/predict.html) uses the last 100
posterior draws and warns that it does not check whether so few draws
are adequate; we silence that warning here.

``` r

data("fit_sim", "locations_sim", "populations_sim", package = "imuGAP")
locs <- imuGAP::canonicalize_locations(locations_sim)

# In snapshot mode `cohort` is the birth cohort of the oldest age; the latest
# time the fit covers every age puts the youngest age in the last modeled
# cohort, so the oldest age is `diff(range(ages))` cohorts earlier.
ages <- 2:18
reference_cohort <- max(populations_sim$cohort) - diff(range(ages))
target_sim <- imuGAP::create_target(
  location = locs$loc_id,
  age = ages,
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)

predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)
```

From these predictions, we extract the median coverage estimates for
kindergartners at each school and county:

``` r

pred_sum <- summary(predict_sim)

# extract median kindergarten school coverage
schools_sim <- pred_sum[
  loc_id %in% geo_schools_sim$id & age == 5 & dose == 1,
  .(id = loc_id, coverage = q50) # mean
]

# extract median county coverage
county_sim <- pred_sum[
  loc_id %in% c("Scruggs", "Simone", "Watson") & age == 5 & dose == 1,
  .(id = loc_id, coverage = q50) # mean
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
can be visualized as given below: \[CREATE INSET PLOT OF DATA SUMMARY
FOR ONE SCHOOL\]

``` r

library(ggplot2)
library(scales)

# Dissolve inner CBG borders into county outlines, then add county coverage
county_shapes <- split(sf::st_geometry(geo_cbgs_sim), geo_cbgs_sim$county)
counties_sf <- sf::st_sf(
  county = names(county_shapes),
  geometry = do.call(c, lapply(county_shapes, sf::st_union))
) |>
  merge(county_sim, by.x = "county", by.y = "id")

# Join school coverage onto the school locations
schools_geom <- merge(geo_schools_sim, schools_sim, by = "id", all.x = TRUE)

piyg <- c(
  "#276419", "#4d9221", "#7fbc41", "#b8e186", "#e3efb4", "#fbefbe",
  "#f9d3df", "#f1b6da", "#de77ae", "#c51b7d", "#8e0152"
)

all_cov <- c(counties_sf$coverage, schools_geom$coverage)
lo <- min(all_cov, na.rm = TRUE)
mid <- 0.95
hi <- plogis(2 * qlogis(mid) - qlogis(lo)) # mirror of lo around 95% on the logit scale

scale_cov <- scale_fill_gradientn(
  colours = rev(piyg), # cream lands at 95% automatically
  limits = c(lo, hi), trans = "logit",
  oob = function(x, range) scales::squish(x, range, only.finite = FALSE),
  breaks = c(0.80, 0.85, 0.90, 0.925, 0.95, 0.975, 0.99),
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

------------------------------------------------------------------------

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

The Census Block Groups in `geo_cbgs_sim` use the North Carolina State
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

The demographic tables pair each school’s modeled kindergarten coverage
with its kindergarten enrollment, and each CBG with its population in
the age band that contains kindergartners (ages 5 to 9):

``` r

# Kindergarten enrollment per school, from the latest observed cohort
school_enrollment <- imuGAP::observations_sim[
  cohort == 28 & dose == 2 & age_min == 5,
  .(id = loc_id, count = sample_n)
]
schools_k <- merge(schools_sim, school_enrollment, by = "id")[
  ,
  .(id, count, coverage, age_min = 5L, age_max = 10L)
]
cbgs_k <- populations_cbgs_sim[
  age_min <= 5 & age_max > 5,
  .(id, count = population, age_min, age_max)
]

# Canonicalize demographic data against the canonical geography
demo <- canonicalize_demography(
  source = schools_k,
  target = cbgs_k,
  geography = geo
)
demo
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

We model the probability that a child in a Census Block Group attends a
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
estimates from `imuGAP` onto the target geography.

### Scenario A: Observed School Coverage (Counts)

We first project coverage estimates using kindergarten reported
observations from `imuGAP::observations_sim` (cohort 28) as an example
scenario of spatial projections performed with known data:

``` r

# Filter observations for the latest kindergarten cohort (age 5, dose 2)
obs_latest <- imuGAP::observations_sim[
  cohort == 28 & dose == 2 & age_min == 5
]

school_obs <- obs_latest[
  loc_id %in% geo_schools_sim$id,
  .(id = loc_id, count = sample_n, coverage = positive / sample_n, age_min = 5L, age_max = 10L)
]

head(school_obs, n = 3)

# Project observed coverage onto Census Block Groups
cbg_counts <- reproject(
  geography  = geo,
  demography = list(source = school_obs, target = cbgs_k),
  options    = alloc_options
)

head(cbg_counts)
```

### Scenario B: Bayesian Latent Coverage Predictions (`predict_sim`)

Next, we project coverage using the modeled latent immune coverage
estimates in `predict_sim`. We extract the model’s posterior mean
coverage for kindergarteners at each school:

``` r

pred_sum <- summary(predict_sim)

school_modeled <- pred_sum[
  loc_id %in% geo_schools_sim$id & age == 5 & dose == 2,
  .(id = loc_id, coverage = q50) # mean
]

# Add enrollment counts from the observations
school_modeled <- merge(
  school_modeled,
  school_obs[, .(id, count, age_min, age_max)],
  by = "id"
)

head(school_modeled, n = 3)

# Re-project modeled coverage onto Census Block Groups
cbg_modeled <- reproject(
  geography  = geo,
  demography = list(source = school_modeled, target = cbgs_k),
  options    = alloc_options
)

head(cbg_modeled)
```

### Comparing scenarios A and B?

### Scenario C: Propagating Full Posterior Uncertainty

\[TODO: propagate posterior draws through
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md);
its contract does not cover draws yet.\]

------------------------------------------------------------------------

## 6. Geospatial Mapping & Visual Summaries

We merge the re-projected coverage estimates back onto the target Census
Block Group polygons so we can visualize the continuous spatial
distribution of vaccine coverage:

``` r

# Join allocated coverage to planar CBG polygons
cbg_map <- merge(geo_cbgs_sim, cbg_modeled, by = "id")

# Shared limits for all three layers, so the county and CBG maps use the same scale
all_cov <- c(cbg_map$coverage, schools_geom$coverage)
lo <- min(all_cov, na.rm = TRUE)
mid <- 0.95
hi <- plogis(2 * qlogis(mid) - qlogis(lo)) # mirror of lo around 95% on the logit scale

scale_cov <- scale_fill_gradientn(
  colours = rev(piyg), # cream lands at 95% automatically
  limits = c(lo, hi), trans = "logit",
  oob = function(x, range) scales::squish(x, range, only.finite = FALSE),
  breaks = c(0.80, 0.85, 0.90, 0.925, 0.95, 0.975, 0.99),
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
  na.value = "grey85", # CBGs no school allocates to
  name = "Unvaccinated\nchildren",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

# School coverage on the same scale as the coverage maps above (`lo` and
# `hi` from that chunk). The CBGs use the fill scale, so the schools use the
# colour scale: a coloured point drawn over a slightly larger black one
scale_school_cov <- scale_colour_gradientn(
  colours = rev(piyg),
  limits = c(lo, hi), trans = "logit",
  oob = function(x, range) scales::squish(x, range, only.finite = FALSE),
  breaks = c(0.80, 0.85, 0.90, 0.925, 0.95, 0.975, 0.99),
  labels = scales::label_percent(accuracy = 0.1),
  name = "School\ncoverage",
  guide = guide_colourbar(barheight = unit(7, "cm"), nbin = 500)
)

ggplot() +
  geom_sf(data = cbg_map, aes(fill = unvaccinated), color = "white", linewidth = 0.1) +
  geom_sf(data = counties_sf, fill = NA, color = "black", linewidth = 0.4) +
  geom_sf(data = schools_geom, shape = 16, size = 4.6, color = "black") +
  geom_sf(data = schools_geom, aes(color = coverage), shape = 16, size = 3.4) +
  scale_unvax +
  scale_school_cov +
  theme_void() +
  theme(legend.box = "horizontal") # two legends side by side
```

### Coverage Distribution Summary

We can also compare the empirical distribution of coverage across Census
Block Groups with the distribution at the originating school facilities:

``` r

# Summary statistics
summary(school_modeled$coverage)
summary(cbg_modeled$coverage)
```

The resulting map reveals spatial variation in immunity across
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
4.  **Distributes `imuGAP` coverage estimates and posterior
    uncertainty** from point-level reporting facilities into continuous
    Census Block Group geographies.
