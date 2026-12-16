# Contributing to imuMAP

Thank you for your interest in contributing to `imuMAP`! This guide
explains how to develop, test, and propose changes to the package, and
how to keep code and documentation clear and consistent. For a condensed
rule list (also used by AI coding agents), see
[AGENTS.md](https://accidda.github.io/imuMAP/AGENTS.md). We keep these
conventions aligned with the sibling package
[`imuGAP`](https://github.com/ACCIDDA/imuGAP).

------------------------------------------------------------------------

## Code of Conduct

We expect all contributors to be respectful and professional in every
interaction: issues, pull requests, code reviews, and discussions.
Constructive feedback is welcome; personal attacks and dismissive
language are not.

------------------------------------------------------------------------

## Architecture & Scope

`imuMAP` (*Immunity: Mapping, Aggregation, and Projection*) provides
geospatial mapping, spatial aggregation, and re-projection tools to
translate and visualize vaccination coverage estimates across spatial
organizations and scales.

- **Relation to `imuGAP`**: `imuGAP` holds the statistical model
  definitions (Stan) and Bayesian parameter estimation. `imuMAP` should
  support consuming `imuGAP` predict outputs (after mild
  transformation), but should not be tightly coupled: support the
  *inputs* rather than the specific process that generated them.
  `imuMAP` concerns downstream mapping, spatial aggregation,
  re-projecting estimates onto alternative administrative or geographic
  scales, and cartographic visualization.

------------------------------------------------------------------------

## Reporting Bugs and Feature Requests

- **Bugs**: Use the [bug report
  template](https://github.com/ACCIDDA/imuMAP/issues/new?template=bug_report.yml).
  Include a minimal reproducible example (reprex), session info, and
  operating system.
- **Features**: Use the [feature request
  template](https://github.com/ACCIDDA/imuMAP/issues/new?template=feature_request.yml).
  Explain the use case and how it connects to the `imuMAP` workflow
  (canonicalize, distances and eligibility, weights, allocation,
  mapping).

------------------------------------------------------------------------

## Development Workflow & `just` Recipes

We use [`just`](https://github.com/casey/just) to automate development
tasks. The `justfile` is the **single authoritative reference** for
build, documentation, verification, and diagram actions, both locally
and in GitHub Actions CI.

| Recipe | Description |
|----|----|
| `just` | Standard validation pipeline: format, lint, docs, test |
| `just clean` | Remove build, check, and rendered diagram artifacts |
| `just format` | Format R code with `air` |
| `just lint` | Check formatting (`air format . --check`) and lint ([`lintr::lint_package()`](https://lintr.r-lib.org/reference/lint.html)) |
| `just docs` | Compile diagrams and regenerate roxygen documentation (`man/`, `NAMESPACE`, `R/globals.R`) |
| `just diagrams` | Compile Mermaid source diagrams (`.mmd` to `.svg` / `.pdf`) |
| `just install` | Install the package into the local R library |
| `just test` | Run the `testthat` suite |
| `just test-fast [filter]` | Run tests, stopping on first failure (optionally filtered) |
| `just coverage` | Measure test coverage with `covr` |
| `just spell` | Check spelling across docs and vignettes with `spelling` |
| `just render` | Render all vignettes to HTML and PDF |
| `just site` / `just site-quick` | Fast `pkgdown` build (no reinstall) |
| `just site-full` | Full `pkgdown` build with package reinstall (needed after data changes) |
| `just site-preview [item] [port]` | Preview the `pkgdown` site on localhost |
| `just build` | Build the package `.tar.gz` |
| `just check` | Check the package archive |
| `just check-cran` | Check the package archive with `--as-cran` |

------------------------------------------------------------------------

## Code Coverage and Spell Checking

- Run `just coverage` to measure coverage. CI
  (`.github/workflows/test-coverage.yaml`) uploads reports to Codecov on
  every pull request. Aim for high coverage (over 90%, targeting 100%)
  of manually authored files in `R/`. `.covrignore` excludes generated
  files (`R/globals.R`) and standalone scripts.
- Run `just spell` to check `.Rd` documentation, vignettes, and
  `README.md`. Keep legitimate technical terms in `inst/WORDLIST`;
  update it with `Rscript -e "spelling::update_wordlist()"`.

------------------------------------------------------------------------

## Code Style, Linting, and Documentation

### 1. Formatting & Linting

- Format R code with [`air`](https://github.com/posit-dev/air)
  (`just format`) and lint with `lintr` (`just lint`, rules in
  `.lintr`): line length of at most 100, snake_case naming, and implicit
  returns. `inst/scripts/`, `inst/analysis/`, and `data-raw/` are
  excluded from linting.
- Use the base R pipe (`|>`) rather than `%>%`, and prefer `data.table`
  and `sf` over `dplyr`.

### 2. Tracked vs. Untracked Artifacts

- **Untracked, generated**: `R/globals.R` and `man/*.Rd` (from
  `roxygen2` and `roxyglobals`, via `just docs`); diagram images in
  `vignettes/figures/` (via `just diagrams`); build outputs (`*.tar.gz`,
  `*.Rcheck/`, `docs/`).
- **Tracked**: `NAMESPACE`, Mermaid sources (`vignettes/figures/*.mmd`),
  package data (`data/*.rda`) and the `data-raw/` scripts that generate
  it.

### 3. Roxygen Documentation Conventions

- **Explicit `@title` and `@description`**: Always provide both tags
  rather than relying on inference from leading paragraphs.
- **Where content goes**:
  - `@title`: a one-line summary of what the function does.
  - `@description`: a few complete sentences saying what the function
    does. Keep it focused: no lists, column requirements, error
    catalogs, or guidance on the surrounding workflow.
  - `@details`: the rules and behavior behind the description, such as
    what is checked, how inputs are reconciled, and the assumptions the
    function makes. Enumerations of errors and warnings belong here as
    bullet lists, one condition per item, introduced by a sentence such
    as “The function raises errors for:” or “It warns when:”. A sentence
    on where the function fits in the workflow also belongs here; longer
    workflow guidance belongs in vignettes.
  - `@param` and `@return`: the precise structure of each input and
    output.
- **Tag order**: Write sections in the order the help page renders them:
  `@title`, `@description`, `@param` (rendered as Arguments),
  `@details`, `@return` (Value), `@examples`, then `@export` and other
  tags. Documentation that reads in the same order in the source and on
  the page is easier to review and keep consistent.
- **`data.table` and `@autoglobal`**: Mark functions that use
  `data.table` non-standard evaluation with `@autoglobal` so
  `roxyglobals` declares their symbols in `R/globals.R`.
- **Internal Functions**: Tag unexported helpers with
  `@keywords internal` and `@noRd`.
- **`@param`**:
  - Lead with a lowercase type, using the minimal type that works
    (e.g. `a [data.frame()]` rather than
    `[data.frame()] or [data.table()]`, `numeric vector`,
    `an object of class \`imumap_dist_matrix\`\`), and end with a
    period.
  - Frame logical flags as questions
    (e.g. `logical scalar; drop unmatched rows? (default: \`TRUE\`).\`).
  - Write defaults as `(default: <val>)`.
  - State the exact structure the argument needs: for a data frame, a
    bullet list of required columns with their types and constraints
    (e.g. `age_min`: non-negative number); for an object from another
    function, the function that creates it. Put this structure in the
    `@param`, not in `@description` or `@details`. Keep `@param` tightly
    focused on requirements; illustrative examples (e.g. “school
    points”) belong in `@details` or vignettes.
  - For an argument that serves as a reference for other inputs, say
    what it defines for them (e.g. “these values provide the set of
    locations that must appear in the demography”), written from the
    argument’s own point of view. Leave mechanical consequences, such as
    type agreement, to the `@param` of the function that enforces them.
    Check the direction of cross-references: if function B depends on
    the output of A, A’s documentation says what A supplies, and B’s
    says what B requires.
  - Document `...` as forwarded
    (`additional arguments passed to [fn()].`), ignored
    (`additional arguments (currently ignored).`), or via
    `@inheritDotParams <pkg>::<fn>`.
- **`@return`**:
  - Lead with `a <type>, ...` in lowercase
    (e.g. `a [data.table()], containing...`).
  - When functions share a topic via `@rdname`, prefix each with the
    function (e.g. `for \`fn()\`: a \[data.table()\], …\`).
  - State invisible returns explicitly (e.g. `invisibly returns \`TRUE\`
    on success.\`).
  - For lists, use an indented bullet list of element names (in
    backticks) and types.
- **External Generics**: Register methods for generics from other
  packages with `@exportS3Method <pkg>::<generic>`; do not define
  redundant generics in `imuMAP`.
- **Markdown**: `roxygen2` markdown mode is on. Use backticks, markdown
  links (e.g. `[allocate()]`, `[sf::st_transform()]`), lists, and tables
  rather than raw `\code{}`, `\link{}`, or `\tabular{}`.
- **Examples**: Exported functions include runnable, fast `@examples`.
  For slow examples, combine `@examplesIf interactive()` with
  `\donttest{ ... }`, which keeps `pkgdown` builds fast, satisfies
  `--as-cran` checks, and still runs in interactive sessions.

### 4. Package Data

- **Naming**: Synthetic datasets end in `_sim` (e.g. `geo_schools_sim`,
  `geo_cbgs_sim`), matching `imuGAP` (`locations_sim`,
  `populations_sim`). Prefix spatial layers with `geo_`.
- **Generation**: Every dataset has a generating script in `data-raw/`.
  The script’s object names become the dataset names; save with
  `usethis::use_data(..., overwrite = TRUE, compress = "xz")`.
- **No real-world identifiers**: Example data must not depend on, or be
  traceable to, real facilities or individuals. Relabeled public
  geometries (e.g. Census Block Groups) are fine; place point sources
  such as schools synthetically. Never read from paths on a developer’s
  machine.
- **Types**: Store spatial layers as plain `sf` data frames and tables
  as plain `data.table`s.
- **Documentation**: Document each dataset in `R/data.R` using
  `@name <data>`, `@docType data`, and `@keywords datasets` on a `NULL`
  object.
- **Reinstallation**: Vignettes load data with
  `data(..., package = "imuMAP")`, which reads the **installed**
  package. After changing data, reinstall (`just install`) before
  rendering vignettes, or use `just site-full`.

### 5. Voice and Clarity in Documentation and Vignettes

- Write user-facing prose in active voice with an explicit actor. Start
  with the person, package, or function doing the work: “We designed
  `imuMAP` to re-project coverage estimates” or “This workflow allocates
  school-level coverage to Census Block Groups.”
- Where possible, avoid pronouns in explanatory prose. Use a noun
  instead: for example, “the tool provides” instead of “it provides”.
  However, use “we” for authorial voice and “you” for the reader.
- Prefer concrete, direct verbs over passive phrasing or abstract
  placeholders. Avoid heavy nominalizations, redundant `to be`
  constructions, and jargon that readers must decode first.
- Keep the narrative conversational but formal. Explain the problem,
  then show how the code solves it in plain English.
- Introduce visuals directly (e.g. “The following map shows…”).
- Use consistent terminology so readers can follow one concept from the
  introduction to the examples.

### 6. Vignette Plots & Dark Mode

- **Solid backgrounds**: In vignette setup chunks, set
  `knitr::opts_chunk$set(dev.args = list(bg = "white"))`.
- **Thematic inversion**: Disable automatic plot inversion with
  `if (requireNamespace("thematic", quietly = TRUE)) thematic::thematic_off()`.
- **Theme**: Configure
  [`ggplot2::theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  with white `plot.background`, `panel.background`, and
  `legend.background`, and black text.
- **Limits**: Prefer coordinate limits (`coord_cartesian()`,
  `coord_sf()`) over scale limits, which silently drop out-of-range
  data.
- **Dependencies**: Declare every package a vignette uses in
  `DESCRIPTION` (`Suggests` is enough), and give every chunk a unique
  label.

### 7. Mermaid Diagrams

- The tracked source is the Mermaid file `vignettes/figures/*.mmd`;
  `just diagrams` (via `mmdc`) builds SVG (HTML / `pkgdown`) and PDF
  (LaTeX) outputs, which are gitignored.
- Embed with `knitr::include_graphics("figures/<name>.svg")` and list
  the SVG under `resource_files:` in the vignette YAML so `pkgdown`
  copies it.
- `pkgdown/extra.css` applies `invert(0.88) hue-rotate(180deg)` to SVG
  figures in dark mode.
- Omit step numbers from box labels (wiring conveys order), place box
  titles at the top, and keep detail text close to title styling so it
  stays legible when inverted.

### 8. Demos and Shared Helpers

`imuMAP` does not yet ship `demo/` or `inst/helpers/`. When adding them,
follow the `imuGAP` conventions: index demos in `demo/00Index`, guard
`Suggests`-only packages with
[`requireNamespace()`](https://rdrr.io/r/base/ns-load.html), attach
every package a demo uses (including
[`library(imuMAP)`](https://accidda.github.io/imuMAP/)), add a
`just demos` recipe (since `R CMD check` never runs demos), and load
shared non-API helpers with
`source(system.file("helpers", "<name>.R", package = "imuMAP", mustWork = TRUE))`.

------------------------------------------------------------------------

## Validation Architecture, Defaults, and Type Safety

- **Boundary validation**: Validate inputs at public entry points (e.g.
  `canonicalize_spatial()`, `canonicalize_demographics()`,
  [`kernel_options()`](https://accidda.github.io/imuMAP/reference/kernel_options.md)).
  Internal helpers rely on those invariants and do not re-validate, set
  defaults, or call
  [`match.arg()`](https://rdrr.io/r/base/match.arg.html), unless they
  are dedicated `check_*()` validators.
- **Explicit defaults**: Put defaults for user-facing functions in
  formal signatures, where documentation, autocomplete, and
  [`args()`](https://rdrr.io/r/base/args.html) show them. Avoid `NULL`
  defaults that hide the real default behind fallback chains such as
  `x %||% y %||% "default"`.
- **Type-based validation**: Favor classes (e.g. `imumap_dist_matrix`,
  `imumap_kernel_options`, `imumap_demographics`) over loose lists.
  Constructors guarantee that required fields are present and typed, so
  internal code needs no defensive `%||%`.

------------------------------------------------------------------------

## Error Messages, Signaling Standards, and Unit Testing

### 1. Centralized Named Template Constants

- Define error and warning templates as constants prefixed `ERR_` or
  `MSG_` at the top of each R file, with named `{var}` placeholders:

  ``` r

  ERR_INVALID_SF <- "argument `{arg}` must be an 'sf' object"
  ERR_MISSING_COLUMN <- "expected column '{col}' in '{name}'"
  ```

### 2. Signaling Functions: `stop_fmt_if` and `warn_fmt_if`

- Use `stop_fmt_if()` and `warn_fmt_if()` (in `R/errors.R`), passing
  named arguments that match the template placeholders:

  ``` r

  stop_fmt_if(!inherits(x, "sf"), ERR_INVALID_SF, arg = "source")
  ```

- They raise `imumap_error` and `imumap_warning` conditions, which also
  inherit from base `error` / `warning`, so callers can catch them by
  class.

- **Planned (port from `imuGAP`)**: attach the template name as
  `condition$id` and raw values as `condition$fields`, so callers branch
  on those instead of parsing
  [`conditionMessage()`](https://rdrr.io/r/base/conditions.html), and
  add the `err_pattern()` test helper described below.

### 3. Testing Error Messages

- Assert on error messages with exact regex or template pattern
  matching. Once `err_pattern()` is ported, use
  `expect_error(..., err_pattern(ERR_..., arg = "source"))`; it escapes
  literal template text and treats unsupplied slots as wildcards, so
  tests check key values without depending on exact phrasing.

### 4. Typography: Backticks vs. Single Quotes

- **Backticks (`` `code` ``)**: R symbols, argument names, function
  names, expressions, and classes
  (e.g. `` argument `{arg}` must be an 'sf' object ``).
- **Single quotes (`'value'`)**: user-supplied values, file paths,
  column names, and discrete inputs
  (e.g. `expected column '{col}' in '{name}'`).

### 5. Markdown List Formatting

- Separate introductory text from a list with a blank line.
- Use `-` for unordered lists and `1.` for ordered lists; indent
  sub-lists by 2 or 4 spaces.
- Align multi-line continuations with the item text (2 spaces for `-`, 3
  for `1.`).
- Avoid em-dashes in vignettes, documentation, and comments; prefer
  commas, parentheses, colons, semicolons, or separate sentences.

------------------------------------------------------------------------

## Pull Request and CI Workflows

Every pull request triggers GitHub Actions workflows that delegate to
`justfile` recipes:

1.  **`R-CMD-check`**: Runs `R CMD check --as-cran` using shared build
    artifacts. Pull requests check R release on Ubuntu, macOS, and
    Windows; pushes to `main` run the full matrix (release, oldrel, and
    devel on each OS), with R-devel allowed to fail.
2.  **`lint`**: Runs `just lint`.
3.  **`test-coverage`**: Computes coverage with `covr` and uploads
    results to Codecov.
4.  **`pkgdown`**: Builds the documentation site and confirms that
    vignettes compile; deploys to GitHub Pages on pushes to `main` and
    on releases.

All checks must pass before merging.
