# imuMAP: Immunity: Mapping, Aggregation, and Projection

> ⚠️ **Under construction.** Tools for geospatial mapping, spatial
> aggregation, and re-projecting vaccination coverage estimates onto new
> spatial organizations and scales.

A sibling R package to [`imuGAP`](https://github.com/ACCIDDA/imuGAP)
providing geospatial mapping, spatial aggregation across hierarchies,
re-projecting coverage estimates onto alternative
administrative/geographic scales, and cartographic visualizations.

## What’s here today

A thin wrapper around
[`imuGAP::imuGAP()`](https://accidda.github.io/imuGAP/reference/imuGAP-package.html)
packaged as a shell CLI:

- [`install_cli()`](https://accidda.github.io/imuMAP/reference/install_cli.md)
  — drops a symlink in `~/.local/bin` so `imugap` is on PATH.
- `inst/scripts/imugap.R` — the script the symlink points at. Reads
  `observations.{csv,rds}`, `populations.{csv,rds}`,
  `locations.{csv,rds}` from an input directory, runs imuGAP’s
  canonicalize + sampler, writes `fit.rds` (a raw stanfit) to the output
  directory.

Usage:

``` sh
imugap input/ output/
```

The current package focuses on the core workflow for model execution and
does not yet include post-processing, aggregation, or geospatial
functions.

## What might land here later

A few directions have been discussed; none are committed:

- Post-processing helpers that turn a stanfit into the tabular shapes
  downstream consumers (e.g. the [measles
  dashboard](https://github.com/ACCIDDA/measles-dashboard)) need.
- Geospatial joins between school-level model output and standardized
  location data from
  [USImmunityProfiles](https://github.com/ACCIDDA/USImmunityProfiles).
- CLI subcommands beyond “run the model.”

We expect the scope to firm up as the dashboard’s CSV consumption work
([measles-dashboard#20](https://github.com/ACCIDDA/measles-dashboard/issues/20))
and the broader release prep on imuGAP land.

## Installation

``` r

# install.packages("remotes")
remotes::install_github("ACCIDDA/imuMAP")
```

Requires imuGAP, which is currently a GitHub-only dependency (declared
under `Remotes:` in `DESCRIPTION`). Once imuGAP is on CRAN that line can
go away.

## Repository status

- CI: Automated testing via GitHub Actions. R-CMD-check + pkgdown run on
  every PR; `man/` is regenerated from roxygen comments in CI and is not
  tracked in git.
- Issues and discussion are tracked in [the issue
  tracker](https://github.com/ACCIDDA/imuMAP/issues).

## License

MIT. See [LICENSE](https://accidda.github.io/imuMAP/LICENSE.md).
