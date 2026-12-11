# Getting Started: Typical Workflow

## Overview

`imuMAP` (*Immunity: Mapping, Aggregation, and Projection*) gives
researchers a practical way to work with population prevalence data
across geographic scales. We designed the tool to re-project
[`imuGAP`](https://accidda.github.io/imuMAP/articles/...) immunity
estimates from one spatial arrangement to another, such as schools (a
population at a point) to Census Block Groups (a population across a
polygonal area). However, the `imuMAP` functions work with any source of
estimates as long as you can format those estimates in the required
format.

This vignette walks through an end-to-end re-projection workflow. We
demonstrate the workflow using mock spatial data combined with the
example estimate data included with `imuGAP`. The demonstration
reproduces a common public health scenario: you have point-level
surveillance data, such as vaccination coverage based on school
enrollment, but want to think about those estimates distributed across a
map, e.g. across Census Block Groups.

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
redist) to provide a focused interface for re-projecting coverage.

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

We begin by loading `imuMAP`, `sf`, and `data.table`. The coverage
estimates in later sections come from example outputs in `imuGAP`; we
check which of them your installed `imuGAP` provides, and skip the
sections that need missing ones:

``` r

library(imuMAP)
library(sf)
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

### Geospatial Layers in `imuMAP`

`imuMAP` includes sample geospatial layers for the three western North
Carolina counties that inspire the `imuGAP` simulation dataset:

- `nc_schools`: 24 school point locations categorized by institutional
  type (`Public`, `Private`, `Charter`) and home county (`Scruggs`,
  `Simone`, `Watson`), matching `imuGAP::locations_sim`.
- `nc_cbgs`: 113 Census Block Group polygon geometries across the three
  counties.
- `nc_demographics`: Census Block Group target demographic population
  counts (e.g., child population aged 0–5).

``` r

data(nc_schools)
data(nc_cbgs)
data(nc_demographics)

# Inspect source schools
head(nc_schools, n = 3)
#> Simple feature collection with 3 features and 3 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: -82.89624 ymin: 35.48449 xmax: -82.84283 ymax: 35.53298
#> Geodetic CRS:  WGS 84
#>                      id  county school_type                   geometry
#> 9  Chickadee Elementary Scruggs     Private POINT (-82.84283 35.53162)
#> 8      Nuthatch Academy Scruggs      Public POINT (-82.88698 35.48449)
#> 10    Blue Heron School Scruggs      Public POINT (-82.89624 35.53298)

# Inspect target Census Block Groups
head(nc_cbgs, n = 3)
#> Simple feature collection with 3 features and 4 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: -83.32315 ymin: 35.07628 xmax: -82.76151 ymax: 35.49621
#> Geodetic CRS:  WGS 84
#>               id county    ALAND AWATER                       geometry
#> 156 370999504003 Simone  2999962      0 POLYGON ((-83.25249 35.3692...
#> 157 370999402004 Simone 64186493      0 POLYGON ((-83.32314 35.4124...
#> 545 371759605011 Watson 25717945  15981 POLYGON ((-82.82412 35.1277...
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
cbgs_planar <- sf::st_transform(nc_cbgs, 32119)

# Canonicalize spatial objects: verifies schemas and harmonizes CRS
# canonicalize_spatial() automatically re-projects source to match sink CRS
spatial_data <- canonicalize_spatial(
  source = nc_schools,
  target   = cbgs_planar # sink
)

# Canonicalize demographic population data
demographics <- canonicalize_demographics(nc_demographics)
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
  source      = spatial_data$source,
  target        = spatial_data$target, # the sink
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

# Configure power decay kernel with exponent 2
decay_kernel <- kernel_options(
  kernel = "power",
  params = list(power = 2.0)
)

# Calculate normalized allocation weights matrix W
alloc_weights <- calc_allocation_weights(
  dist_matrix    = dist_mat,
  target_pop       = demographics, # sink_pop
  kernel_options = decay_kernel,
  normalize      = TRUE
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
  loc_id %in% nc_schools$id,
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
#> 1: 370999504003   4.529597  5.692864 0.7956623
#> 2: 370999402004  14.290202 16.111586 0.8869519
#> 3: 371759605011   9.428699 10.486187 0.8991543
#> 4: 371759604031   6.314840  6.987764 0.9036996
#> 5: 371759604032   5.193098  5.747310 0.9035702
#> 6: 371759602011  19.905390 21.605184 0.9213247
```

### Scenario B: Bayesian Latent Coverage Predictions (`imuGAP::predict_sim`)

Next, we project coverage using the modeled latent immune coverage
estimates from `imuGAP::predict_sim`. We extract the model’s posterior
mean coverage for kindergarteners at each school:

> **Note:** the installed `imuGAP` does not provide `predict_sim`, so
> this vignette skips the sections that use modeled coverage.

``` r

pred_sum <- summary(imuGAP::predict_sim)

school_modeled <- pred_sum[
  loc_id %in% nc_schools$id & age == 5 & dose == 2,
  .(id = loc_id, coverage = mean)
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
  loc_id %in% nc_schools$id & age == 5 & dose == 2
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


# Breaks that cover all coverage values
make_breaks <- function(x, n = 8) { # can change n = number of breaks
  r <- range(x, na.rm = TRUE)
  if (diff(r) == 0) r <- r + c(-0.01, 0.01)   # all values identical
  b <- pretty(r, n = n)
  unique(pmin(pmax(b, 0), 1))
}

# Join allocated coverage to planar CBG polygons
cbg_map <- merge(cbgs_planar, cbg_modeled, by = "id")

school_cov <- school_modeled[, .(id, school_cov = coverage)]
src <- merge(spatial_data$source, school_cov, by = "id", all.x = TRUE)

vals <- c(cbg_map$coverage, src$school_cov)
brks <- make_breaks(vals)
pal  <- sf::sf.colors(length(brks) - 1)

# Map coverage to colors
cov_clamped <- pmin(pmax(src$school_cov, min(brks)), max(brks))
src$col <- pal[cut(cov_clamped, breaks = brks, include.lowest = TRUE)]
src$col[is.na(src$col)] <- "white"   # schools with no observation

# Plot re-projected coverage choropleth
plot(
  cbg_map["coverage"],
  main = "Projected Vaccine Coverage by Census Block Group",
  key.pos = 4,
  breaks = brks,
  pal = sf::sf.colors,
  reset = FALSE
)

# Schools colored by their own coverage, with a black outline
plot(
  sf::st_geometry(src),
  pch = 21,
  bg  = src$col,
  col = "black",
  cex = 1.6,
  lwd = 1.5,
  add = TRUE
)

# Schools overlayed without coverage information

brks <- make_breaks(cbg_map$coverage)

plot(
  cbg_map["coverage"],
  main    = "Projected Vaccine Coverage by Census Block Group",
  key.pos = 4,
  breaks  = brks,
  pal     = sf::sf.colors,
  reset   = FALSE
)

plot(
  sf::st_geometry(spatial_data$source),
  col = "black",
  pch = 21,
  bg  = "white",
  cex = 1.1,
  add = TRUE
)
```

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
  plot(cbg_map[var], main = main, key.pos = 4, breaks = brks,
       pal = sf::sf.colors, reset = FALSE)
  plot(sf::st_geometry(schools), pch = 21, bg = "white", col = "black",
       cex = 1.1, add = TRUE)
  invisible(brks)
}

# # Coverage (a proportion)
# plot_cbg_map(cbg_map, "coverage", spatial_data$source,
#              main = "Projected Vaccine Coverage by Census Block Group")

# Unvaccinated children (a count)
plot_cbg_map(cbg_map, "unvaccinated", spatial_data$source,
             main = "Unvaccinated Children by Census Block Group",
             bounds = c(0, Inf))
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

1.  **Ingests and canonicalizes** spatial layers (`nc_schools`,
    `nc_cbgs`) and demographic distributions (`nc_demographics`).
2.  **Builds reusable distance and eligibility matrices** that account
    for school district boundaries and catchment areas.
3.  **Applies distance-decay kernels** with population weighting to
    construct normalized spatial allocation matrices.
4.  **Distributes `imuGAP` coverage estimates and posterior
    uncertainty** from point-level reporting facilities into continuous
    Census Block Group geographies.
