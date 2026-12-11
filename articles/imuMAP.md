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

imuMAP works with source populations / locations getting re-projected
onto target populations / locations.

The source and target should represent different ways to represent the
same notional population in the same space. For example, a collection of
point populations (e.g. schools) versus a collection of areal
populations (e.g. census block groups).

imuMAP figures out pair-wise distances between the source and target
spatial divisions then iteratively connects the population from the
source to the target, first starting with bounded populations
(e.g. public schools limited to school districts), then with
kernel-based (e.g. private schools with no fixed boundaries) on the
residual populations.

imuMAP wraps other spatial analysis packages (consider transport or
redist) to provide a focused interface for re-projecting coverage. \[IS
THIS CURRENTLY COVERED?\]

The connections are in terms of proportional allocations of the source
population to the target.

The source and target populations need not precisely balance; in
general, expect source to underfill target.

The `imuMAP` workflow separates into distinct stages:

- distance calculations, incorporating eligibility criteria (e.g. school
  districts),
- population- and distance-aware weighted connection between the initial
  and re-projected locations
- iterative allocation of the population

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
from `imuGAP::predict_sim` which are estimated across age-groups on a
yearly scale. We specifically use coverage estimates for kindergartners
and consider a data set of 24 school point locations (`geo_schools_sim`)
categorized by institutional type (`Public`, `Private`, `Charter`) and
home county (`Scruggs`, `Simone`, `Watson`).

We begin by loading `imuMAP` and `data.table`. The coverage estimates
come from example outputs in `imuGAP`; we check which of them your
installed `imuGAP` provides, and skip the sections that need missing
ones:

``` r

library(imuMAP)
library(data.table)

# imuGAP example outputs used below; sections needing a missing one are skipped
imugap_data <- if (requireNamespace("imuGAP", quietly = TRUE)) {
  data(package = "imuGAP")$results[, "Item"]
} else {
  character()
}
has_observations <- "observations_sim" %in% imugap_data
has_predictions <- has_observations && "predict_sim" %in% imugap_data
```

> **Note:** the installed `imuGAP` does not provide `predict_sim`, so
> this vignette skips the sections that use modeled coverage.

We then load the simulated school locations from `imuMAP`:

``` r

data(geo_schools_sim)
```

From `imuGAP`, we extract the median coverage estimates for
kindergartners at each school and county:

``` r

# load simulated estimated school and county coverage data from imuGAP
pred_sum <- summary(imuGAP::predict_sim)

# extract median kindergarten school coverage
schools_sim <- pred_sum[
  loc_id %in% geo_schools_sim$id & age == 5 & dose == 1, # age == 5 & dose == 2
  .(id = loc_id, coverage = q50) # mean
]

# extract median county coverage
county_sim <- pred_sum[
  loc_id %in% c("Scruggs", "Simone", "Watson") & age == 5 & dose == 1, # age == 5 & dose == 2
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
#> 1: 370879201011 Scruggs       0       4         12
#> 2: 370879201011 Scruggs       5       9         57
#> 3: 370879201011 Scruggs      10      14         98
#> 4: 370879201011 Scruggs      15      17        106
#> 5: 370879201012 Scruggs       0       4          0
#> 6: 370879201012 Scruggs       5       9         26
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

# Map school coverage data and location within CBGs
# ggplot() + geom_sf(data = data_cbgs) +
#    geom_sf(data = geo_schools_sim, aes(fill = coverage),
#           shape = 21, size = 4, color = "black", stroke = 0.8) +
#   scale_cov +
#     #scale_fill_viridis_c(option = "inferno", begin = 0.3, end = 0.9, direction = -1) +
#   # stat_sf_coordinates(data = geo_schools_sim, aes(size = coverage), color = "white", alpha = 0.5, ) +
#   theme_void()

# inset
```

------------------------------------------------------------------------

## 2. Input Canonicalization

`imuMAP` enforces schema requirements on input spatial geometries and
demographic tables:

- Both source and target layers must contain a unique `id` column.
- Coordinate Reference Systems (CRS) must be valid; if source and target
  CRS differ,
  [`canonicalize_spatial()`](https://accidda.github.io/imuMAP/reference/canonicalize_spatial.md)
  automatically re-projects `source` to match `target`.
- Geometries must be non-empty.

To keep distances in metric units, we transform the target Census Block
Groups into the North Carolina State Plane coordinate system
(EPSG:32119).
[`canonicalize_spatial()`](https://accidda.github.io/imuMAP/reference/canonicalize_spatial.md)
then reprojects the school coordinates to match that CRS automatically:

``` r

# Transform target units to a metric projected CRS (EPSG:32119, NAD83 / NC State Plane)
cbgs_planar <- sf::st_transform(geo_cbgs_sim, 32119)

# Canonicalize spatial objects: verifies schemas and harmonizes CRS
# canonicalize_spatial() automatically re-projects source to match sink CRS
spatial_data <- canonicalize_spatial(
  source = geo_schools_sim,
  target = cbgs_planar # sink
)

# Canonicalize demographic population data
# Use the age band that contains kindergartners (ages 5 to 9)
demographics <- canonicalize_demographics(
  populations_cbgs_sim[age_min <= 5 & age_max >= 5, .(id, population)]
)
```

------------------------------------------------------------------------

## 3. Pairwise Distances and Institutional Eligibility

The pairwise distances between schools and Census Block Groups remain
stable across estimation scenarios, so we can reuse them efficiently.
[`calc_distance_matrix()`](https://accidda.github.io/imuMAP/reference/calc_distance_matrix.md)
computes those distances and applies the institutional eligibility
filters:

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

# Compute pairwise distance matrix applying both eligibility rules
dist_mat <- calc_distance_matrix(
  source = spatial_data$source,
  target = spatial_data$target, # the sink
  eligibility = eligibility_rules(rule_pub, rule_priv)
)

dist_mat
#> <imumap_dist_matrix>
#> Sources: 24
#> Targets: 113
#> Max dist cutoff: Inf
```

------------------------------------------------------------------------

## 4. Distance Decay Kernels & Allocation Weights

We model the probability that a child in a Census Block Group attends a
given school with a distance-decay kernel weighted by the destination
CBG’s population.

Here, we define a gravity/power decay kernel
($`w_{ij} \propto d_{ij}^{-\beta}`$):

``` r

# Configure power decay kernel with beta = 2.0
decay_kernel <- kernel_options(
  kernel = "power",
  params = list(power = 2.0)
)

# Calculate normalized allocation weights matrix W
alloc_weights <- calc_allocation_weights(
  dist_matrix = dist_mat,
  target_pop = demographics, # sink_pop
  kernel_options = decay_kernel,
  normalize = TRUE
)

alloc_weights
#> <imumap_weights>
#> Sources:    24
#> Targets:    113
#> Normalized: TRUE
#> Format:     dgCMatrix
```

Each row in the resulting weights matrix represents a school, and each
column represents a Census Block Group. Because `normalize = TRUE`, each
row sums to 1.0, which keeps total student enrollment conserved when we
allocate across CBGs.

------------------------------------------------------------------------

## 5. Distributing Coverage from Schools to Census Block Groups

Once the allocation weights are in place, we project coverage estimates
from `imuGAP` onto the target geography.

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
  .(id = loc_id, vaccinated = positive, total = sample_n)
]

head(school_obs, n = 3)
#>                      id vaccinated total
#>                  <char>      <num> <int>
#> 1: Chickadee Elementary        120   133
#> 2:     Nuthatch Academy        328   362
#> 3:    Blue Heron School         99   111

# Project observed counts and calculate allocated CBG coverage
cbg_counts <- allocate(
  coverage_data = school_obs,
  weights       = alloc_weights
)

head(cbg_counts)
#>              id vaccinated     total  coverage
#>          <char>      <num>     <num>     <num>
#> 1: 370879201011   5.373304  5.952924 0.9026328
#> 2: 370879201012   6.276212  6.963669 0.9012795
#> 3: 370879201013   3.036127  3.370891 0.9006896
#> 4: 370879201014   0.000000  0.000000        NA
#> 5: 370879201021   1.564945  1.733540 0.9027453
#> 6: 370879201022  25.797807 28.609662 0.9017166
```

### Scenario B: Bayesian Latent Coverage Predictions (`imuGAP::predict_sim`)

Next, we project coverage using the modeled latent immune coverage
estimates from `imuGAP::predict_sim`. We extract the model’s posterior
mean coverage for kindergarteners at each school:

``` r

pred_sum <- summary(imuGAP::predict_sim)

school_modeled <- pred_sum[
  loc_id %in% geo_schools_sim$id & age == 5 & dose == 2, # age == 5 & dose == 1
  .(id = loc_id, coverage = q50) # mean
]

# Add sample sizes from the observed counts
school_modeled <- merge(school_modeled, school_obs[, .(id, total)], by = "id")

head(school_modeled, n = 3)

# Re-project modeled mean coverage onto Census Block Groups
cbg_modeled <- allocate(
  coverage_data = school_modeled,
  weights       = alloc_weights
)

head(cbg_modeled)
```

### Comparing scenarios A and B?

### Scenario C: Propagating Full Posterior Uncertainty

[`allocate()`](https://accidda.github.io/imuMAP/reference/allocate.md)
also propagates the full posterior distribution. If the input includes a
posterior draws column (`draws_col`), we can project the entire
distribution through the allocation weights matrix:

``` r

# Extract all MCMC draws from imuGAP prediction output
draws_dt <- as.data.table(as.data.frame(imuGAP::predict_sim))[
  loc_id %in% geo_schools_sim$id & age == 5 & dose == 2
]
draws_dt[, draw := paste0(chain, "_", iteration)]

school_draws <- draws_dt[, .(id = loc_id, draw, coverage)]

# Vectorized projection across all posterior draws
cbg_draws <- allocate(
  coverage_data = school_draws,
  weights       = alloc_weights,
  draws_col     = "draw"
)

# Summarize posterior median and 95% credible intervals per CBG
cbg_post_summary <- cbg_draws[, .(
  mean_cov = mean(value),
  q2_5     = quantile(value, 0.025),
  q50      = median(value),
  q97_5    = quantile(value, 0.975)
), by = id]

head(cbg_post_summary)
```

------------------------------------------------------------------------

## 6. Geospatial Mapping & Visual Summaries

We merge the re-projected coverage estimates back onto the target Census
Block Group polygons so we can visualize the continuous spatial
distribution of vaccine coverage:

``` r

# Join allocated coverage to planar CBG polygons
cbg_map <- merge(cbgs_planar, cbg_modeled, by = "id")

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
# ggplot() + geom_sf(data = counties_data, aes(fill = coverage), alpha = 0.90) +
#     scale_fill_viridis_c(option = "plasma", begin = 0.3, end = 0.9, direction = -1) +
#   geom_sf(data = geo_schools_sim, aes(fill = coverage),
#           shape = 21, size = 4, color = "black", stroke = 0.8) +
#   theme_void()
```

\[REDO THE FOLLOWING WITH GGPLOT\]

``` r

# Make plots of number of unvaccinated kids

# 1. Counts of children per CBG from projected coverage and known population
cbg_kids <- merge(cbg_modeled, demographics[, .(id, population)], by = "id")
cbg_kids[, `:=`(
  vaccinated   = population * coverage,
  unvaccinated = population * (1 - coverage)
)]

# 2. Join to the planar CBG polygons (contains coverage, population, vaccinated, unvaccinated)
cbg_map <- merge(cbgs_planar, cbg_kids, by = "id")

# 3. `bounds` keeps coverage within 0-1 but lets counts go higher
make_breaks <- function(x, n = 8, bounds = c(0, 1)) {
  r <- range(x, na.rm = TRUE)
  if (diff(r) == 0) r <- r + c(-0.01, 0.01)
  b <- pretty(r, n = n)
  unique(pmin(pmax(b, bounds[1]), bounds[2]))
}

# 4. Map any CBG variable with white school circles on top
plot_cbg_map <- function(cbg_map, var, schools, main = var, n = 8,
                         bounds = c(0, 1)) {
  brks <- make_breaks(cbg_map[[var]], n, bounds)
  plot(cbg_map[var],
    main = main, key.pos = 4, breaks = brks,
    pal = sf::sf.colors, reset = FALSE
  )
  plot(sf::st_geometry(schools),
    pch = 21, bg = "white", col = "black",
    cex = 1.1, add = TRUE
  )
  invisible(brks)
}

# # Coverage (a proportion)
# plot_cbg_map(cbg_map, "coverage", spatial_data$source,
#              main = "Projected Vaccine Coverage by Census Block Group")

# Unvaccinated children (a count)
plot_cbg_map(cbg_map, "unvaccinated", spatial_data$source,
  main = "Unvaccinated Children by Census Block Group",
  bounds = c(0, Inf)
)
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
