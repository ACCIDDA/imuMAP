#' @title Reproject Coverage from Source to Target Populations
#'
#' @description Spreads source coverage (e.g. by school) onto target
#'   populations (e.g. by census block group) under the allocation rules in
#'   `options`.
#'
#'   `reproject()` runs the whole workflow:
#'
#'   1. Canonicalizes `geography` with [canonicalize_geography()], unless it
#'      is already an `imumap_geography`. This harmonizes the CRS and checks
#'      geometry types, overlaps, and containment.
#'   1. Canonicalizes `demography` against that geography with
#'      [canonicalize_demography()] when it is a plain list. This checks
#'      counts, coverage, and age bands, and drops rows for IDs the
#'      geography lacks. An `imumap_demography` is not canonicalized again,
#'      but its IDs are always rechecked against the geography, because it
#'      does not record which geography it was canonicalized against: the
#'      same errors and messages as [canonicalize_demography()] apply.
#'   1. Weights each source-target pair by distance decay, eligibility, and
#'      target population, in a single pass or tier by tier as `options`
#'      sets.
#'   1. Allocates source populations and coverage onto targets with those
#'      weights.
#'
#'   Errors and warnings from the canonicalization steps propagate unchanged,
#'   so you can call [canonicalize_geography()] and
#'   [canonicalize_demography()] yourself to check inputs before reprojecting,
#'   then pass their results here.
#'
#' @param geography an `imumap_geography` object from
#'   [canonicalize_geography()], or a list with elements `source` (an `sf`
#'   object of source points with an `id` column) and `target` (an `sf`
#'   object of target polygons with an `id` column). Either layer may carry
#'   attribute columns that `options` filters on (e.g. `school_type`,
#'   `county`).
#' @param demography an `imumap_demography` object from
#'   [canonicalize_demography()], or a list with elements `source` (a
#'   [data.frame()] with columns `id`, `age_min`, `age_max`, `population`,
#'   and `coverage`) and `target` (a [data.frame()] with columns `id`, `age_min`,
#'   `age_max`, and `population`).
#' @param options an `imumap_options` object from [imumap_options()]
#'   (default: `imumap_options()`).
#'
#' @return a [data.table::data.table()] with one row per target `id` and
#'   target age band, and columns:
#'   - `id`: the target ID.
#'   - `age_min`, `age_max`: the target age band `[age_min, age_max)`.
#'   - `population`: the target population in that age band, as provided.
#'   - `allocated_population`: the source population allocated to the target.
#'   - `coverage`: the allocated coverage, or `NA` where no source allocates
#'     to the target.
#'   - any other columns of the target demography.
#'
#'   `id` keeps the type it has in the target demography.
#'
#' @examples
#' pts <- sf::st_sfc(
#'   sf::st_point(c(0.5, 0.5)), sf::st_point(c(1.5, 1.5)),
#'   crs = 32119
#' )
#' sq <- function(x0) {
#'   sf::st_polygon(list(rbind(
#'     c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 2), c(x0, 2), c(x0, 0)
#'   )))
#' }
#' cbg_coverage <- reproject(
#'   geography = list(
#'     source = sf::st_sf(id = c("s1", "s2"), geometry = pts),
#'     target = sf::st_sf(
#'       id = c("c1", "c2"),
#'       geometry = sf::st_sfc(sq(0), sq(1), crs = 32119)
#'     )
#'   ),
#'   demography = list(
#'     source = data.frame(
#'       id = c("s1", "s2"), age_min = 5, age_max = 10,
#'       population = c(40, 60), coverage = c(0.9, 0.8)
#'     ),
#'     target = data.frame(
#'       id = c("c1", "c2"), age_min = 5, age_max = 10, population = c(100, 150)
#'     )
#'   ),
#'   options = imumap_options(kernel_options = kernel_options("uniform"))
#' )
#' cbg_coverage
#'
#' @autoglobal
#' @export
reproject <- function(
  geography,
  demography,
  options = imuMAP::imumap_options()
) {
  # check that inputs are of the correct type: geography and demography are
  # canonical objects or lists with 'source' and 'target', options comes
  # from imumap_options()
  stop_fmt_if(
    !inherits(demography, "imumap_demography") &&
      !is_source_target_list(demography),
    ERR_INVALID_DEMOGRAPHY,
    arg = "demography"
  )
  stop_fmt_if(
    !inherits(options, "imumap_options"),
    ERR_INVALID_OPTIONS,
    arg = "options"
  )

  # canonicalize the geography, unless it is already an imumap_geography
  # (as_geography() also errors when geography is neither)
  geography <- as_geography(geography, "geography")

  if (inherits(demography, "imumap_demography")) {
    # an imumap_demography does not record which geography it was
    # canonicalized against, so recheck its IDs against this one, with the
    # same errors and messages as canonicalize_demography()
    for (r in c("source", "target")) {
      check_id_type(demography[[r]]$id, geography[[r]]$id, r)
      demography[[r]] <- reconcile_ids(demography[[r]], geography[[r]]$id, r)
    }
  } else {
    # canonicalize the demography against the geography
    demography <- canonicalize_demography(
      source = demography$source,
      target = demography$target,
      geography = geography
    )
  }

  # allocate source populations and coverage onto targets, one age band at a time;
  # canonicalization has aligned the source bands to the target bands, and
  # each band weights its targets by their own population in that band
  src <- demography$source
  tgt <- demography$target
  bands <- unique(tgt[, c("age_min", "age_max")])

  # distances and eligibility do not depend on age, so compute them once, at
  # the level of target polygon parts, and reuse them in every band
  base_parts <- split_geography(geography)
  dist_matrix <- calc_part_distances(base_parts, options)

  out <- data.table::rbindlist(lapply(seq_len(nrow(bands)), function(i) {
    lo <- bands$age_min[i]
    hi <- bands$age_max[i]
    band_src <- src[age_min == lo & age_max == hi]
    pop <- tgt[age_min == lo & age_max == hi]

    # weight each source-target pair by distance decay, eligibility, and
    # target population: in a single pass, or tier by tier when options sets
    # tiers
    band_demography <- demography
    band_demography$source <- band_src
    band_demography$target <- pop
    band_parts <- set_populations(base_parts, band_demography)
    weights <- if (is.null(options$tiers)) {
      calc_allocation_weights(
        geography,
        band_demography,
        options,
        band_parts,
        dist_matrix
      )
    } else {
      calc_iterative_weights(
        geography,
        band_demography,
        options,
        band_parts,
        dist_matrix
      )
    }
    allocated <- allocate(coverage_data = band_src, weights = weights)

    # the target's own rows, in geography order, keep their ID type and columns
    res <- pop[match(allocated$id, as.character(pop$id))]
    data.table::set(
      res,
      j = c("allocated_population", "coverage"),
      value = list(allocated$allocated_population, allocated$coverage)
    )
    data.table::setcolorder(
      res,
      c(
        "id",
        "age_min",
        "age_max",
        "population",
        "allocated_population",
        "coverage"
      )
    )
    res
  }))

  out
}
