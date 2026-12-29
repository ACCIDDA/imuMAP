# imuMAP 0.0.0.9000

* Initial development version.
* `canonicalize_geography()` checks source and target `sf` layers and puts
  them in a shared CRS.
* `canonicalize_demography()` checks source and target populations by age band,
  and aligns the source bands to the target bands.
* `imumap_options()`, `kernel_options()`, `eligibility_rule()`,
  `eligibility_rules()` and `allocation_tier()` configure allocation.
* `reproject()` allocates source populations and coverage onto target geographies,
  one age band at a time.
* Added example data for census block groups (`geo_cbgs_sim`,
  `populations_cbgs_sim`), ZIP Code Tabulation Areas (`geo_zctas_sim`,
  `populations_zctas_sim`) and schools (`geo_schools_sim`).
* Added vignettes projecting school coverage onto census block groups and ZIP
  Code Tabulation Areas.
