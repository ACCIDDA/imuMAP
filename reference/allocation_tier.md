# Define an Allocation Tier

Specifies source selection, institutional eligibility rules, distance
decay kernel, and allocation method for a single stage within an
iterative allocation pipeline.

## Usage

``` r
allocation_tier(
  name,
  source_filter = NULL,
  eligibility = NULL,
  kernel_options = imuMAP::kernel_options("gravity"),
  method = c("gravity", "transport"),
  options = list()
)
```

## Arguments

- name:

  Character. Unique identifier for the tier (e.g. `"public"`,
  `"private"`).

- source_filter:

  Named list, expression, logical vector, or function `f(source)`
  selecting the source facilities for this tier. Defaults to `NULL` (all
  sources).

- eligibility:

  An `imumap_eligibility_rule` or `imumap_eligibility_rules` object
  restricting candidate target units for this tier. Defaults to `NULL`.

- kernel_options:

  An `imumap_kernel_options` object configuring distance decay. Defaults
  to `kernel_options("gravity")`.

- method:

  Character specifying the allocation solver: `"gravity"` (default,
  distance-decay weighted by residual target capacity) or `"transport"`
  (optimal transport linear programming).

- options:

  Named list of solver-specific tuning options.

## Value

An S3 object of class `imumap_allocation_tier`.

## Examples

``` r
# Public school tier restricted to same county
rule_pub <- eligibility_rule(match_cols = "county")
tier_pub <- allocation_tier(
  name = "public",
  source_filter = list(school_type = "Public"),
  eligibility = rule_pub,
  kernel_options = kernel_options("power", list(power = 2.0))
)

# Private school tier using optimal transport
tier_priv <- allocation_tier(
  name = "private",
  source_filter = list(school_type = "Private"),
  method = "transport"
)
```
