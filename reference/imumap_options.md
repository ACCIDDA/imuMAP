# Configure Allocation Rules

Collects the rules that govern how
[`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
spreads source coverage onto targets: the distance decay kernel,
eligibility constraints (such as district boundaries or travel limits),
optional sequential allocation tiers, and a global distance cutoff.

Without `tiers`, every source allocates in a single pass, weighted by
distance decay and target population. With `tiers`, sources allocate in
tier order, each tier against the target capacity the earlier tiers
left.

## Usage

``` r
imumap_options(
  kernel_options = imuMAP::kernel_options("gravity"),
  eligibility = NULL,
  tiers = NULL,
  max_distance = Inf,
  oversubscription = c("clamp", "proportional", "warn"),
  sparse = TRUE
)
```

## Arguments

- kernel_options:

  an `imumap_kernel_options` object from
  [`kernel_options()`](https://accidda.github.io/imuMAP/reference/kernel_options.md),
  or a named list of them whose names are regular expressions matched
  against source IDs (default: `kernel_options("gravity")`). Used for
  single-pass allocation; each tier carries its own kernel.

- eligibility:

  an `imumap_eligibility_rule` from
  [`eligibility_rule()`](https://accidda.github.io/imuMAP/reference/eligibility_rule.md),
  an `imumap_eligibility_rules` set from
  [`eligibility_rules()`](https://accidda.github.io/imuMAP/reference/eligibility_rules.md),
  a predicate function `f(source, target)` returning a logical
  source-by-target matrix, a logical source-by-target matrix, or `NULL`
  for no constraint (default: `NULL`).

- tiers:

  a list of `imumap_allocation_tier` objects from
  [`allocation_tier()`](https://accidda.github.io/imuMAP/reference/allocation_tier.md),
  in order of execution, or `NULL` for single-pass allocation (default:
  `NULL`).

- max_distance:

  numeric global distance cutoff in the canonical geography's CRS units;
  sources get no weight on targets farther away (default: `Inf`).

- oversubscription:

  character strategy for tiered allocation when a tier's demand exceeds
  a target's remaining capacity: `"clamp"` (truncate residual capacity
  at 0), `"proportional"` (scale down flows into saturated targets), or
  `"warn"` (default: `"clamp"`).

- sparse:

  logical; should weight matrices be stored as sparse `dgCMatrix`
  objects? (default: `TRUE`)

## Value

an `imumap_options` object, a list of the validated arguments.

## Examples

``` r
# Single pass: power decay, public schools bounded by district
opts <- imumap_options(
  kernel_options = kernel_options("power", list(power = 2)),
  eligibility = eligibility_rule(
    source_filter = list(school_type = "Public"),
    match_cols = "district_id"
  ),
  max_distance = 40000
)

# Tiered: public schools first, then private schools on residual capacity
opts <- imumap_options(
  tiers = list(
    allocation_tier("public", source_filter = list(school_type = "Public")),
    allocation_tier("private", source_filter = list(school_type = "Private"))
  )
)
```
