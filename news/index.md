# Changelog

## imuMAP 0.0.0.9000

- Initial development version.
- [`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
  checks source and target `sf` layers and puts them in a shared CRS.
- [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
  checks source and target populations by age band, and aligns the
  source bands to the target bands.
- [`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md),
  [`kernel_options()`](https://accidda.github.io/imuMAP/reference/kernel_options.md),
  [`eligibility_rule()`](https://accidda.github.io/imuMAP/reference/eligibility_rule.md),
  [`eligibility_rules()`](https://accidda.github.io/imuMAP/reference/eligibility_rules.md)
  and
  [`allocation_tier()`](https://accidda.github.io/imuMAP/reference/allocation_tier.md)
  configure allocation.
- [`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
  allocates source populations and coverage onto target geographies, one
  age band at a time.
- Added example data for census block groups (`geo_cbgs_sim`,
  `populations_cbgs_sim`), ZIP Code Tabulation Areas (`geo_zctas_sim`,
  `populations_zctas_sim`) and schools (`geo_schools_sim`).
- Added vignettes projecting school coverage onto census block groups
  and ZIP Code Tabulation Areas.
