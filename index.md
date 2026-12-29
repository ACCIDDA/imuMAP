# imuMAP: Immunity: Mapping, Aggregation, and Projection

> ⚠️ **Under construction.** Tools for geospatial mapping, spatial
> aggregation, and re-projecting vaccination coverage estimates onto new
> spatial organizations and scales.

A sibling R package to [`imuGAP`](https://github.com/ACCIDDA/imuGAP)
providing geospatial mapping, spatial aggregation across hierarchies,
re-projecting coverage estimates onto alternative
administrative/geographic scales, and cartographic visualizations.

## What’s here today

`imuMAP` re-projects coverage estimates from one set of places, such as
schools, onto another, such as census block groups:

1.  [`canonicalize_geography()`](https://accidda.github.io/imuMAP/reference/canonicalize_geography.md)
    checks the source and target `sf` layers.
2.  [`canonicalize_demography()`](https://accidda.github.io/imuMAP/reference/canonicalize_demography.md)
    checks the populations by age band for those places.
3.  [`imumap_options()`](https://accidda.github.io/imuMAP/reference/imumap_options.md)
    sets the allocation rules: distance decay, eligibility and tiers.
4.  [`reproject()`](https://accidda.github.io/imuMAP/reference/reproject.md)
    allocates source populations and coverage onto the targets.

The vignettes walk through the workflow:

- [`vignette("imuMAP", package = "imuMAP")`](https://accidda.github.io/imuMAP/articles/imuMAP.md)
  projects school coverage onto census block groups.
- [`vignette("zcta", package = "imuMAP")`](https://accidda.github.io/imuMAP/articles/zcta.md)
  projects the same coverage onto ZIP Code Tabulation Areas.

The package does not fit statistical models. It can take estimates from
`imuGAP`, or from any other source with the same input columns.

## Installation

``` r

# install.packages("pak")
pak::pak("ACCIDDA/imuMAP")
```

The vignettes also use `imuGAP` (0.3.0 or later), which is not yet on
CRAN. Until it is, `DESCRIPTION` points to a release candidate under
`Remotes:`, and installing it compiles Stan models from source.

## Repository status

- CI: Automated testing via GitHub Actions. R-CMD-check + pkgdown run on
  every PR; `man/` is regenerated from roxygen comments in CI and is not
  tracked in git.
- Issues and discussion are tracked in [the issue
  tracker](https://github.com/ACCIDDA/imuMAP/issues).

## License

MIT. See [LICENSE](https://accidda.github.io/imuMAP/LICENSE.md).
