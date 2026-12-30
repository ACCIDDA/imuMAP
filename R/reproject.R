ERR_SOURCE_NO_RULE <- paste(
  "{count} source location(s) match no rule in age band {band}: {ids:list}"
)
ERR_UNALLOCATED <- "source population left over after all rules: {detail:list}"
MSG_RULE_NO_PAIRS <- "rule(s) {rules} match no source-target pairs"

#' @title Reproject Coverage from Source to Target Populations
#'
#' @description Spreads source coverage (e.g. by school) onto target
#'   populations (e.g. by census block group), following the allocation rules
#'   in order.
#'
#' @param geography an `imumap_geography` object from
#'   [canonicalize_geography()], or a list with elements `source` (an `sf`
#'   object of source points with an `id` column) and `target` (an `sf`
#'   object of target polygons with an `id` column). Either layer may carry
#'   columns that rule filters use (e.g. `school_type`, `county`).
#' @param demography an `imumap_demography` object from
#'   [canonicalize_demography()], or a list with elements `source` (a
#'   [data.frame()] with columns `id`, `age_min`, `age_max`, `population`,
#'   and `coverage`) and `target` (a [data.frame()] with columns `id`,
#'   `age_min`, `age_max`, and `population`).
#' @param rules an `imumap_rules` object from [allocation_rules()]
#'   (default: `allocation_rules()`).
#'
#' @details
#'   `reproject()` canonicalizes `geography` and `demography` when they are
#'   plain lists, then allocates one age band at a time. See
#'   [allocation_rules()] for how rules place population.
#'
#'   The function raises errors, during allocation, for:
#'   - a source with population that no rule covers.
#'   - a rule whose boundary lacks a polygon for a source it covers.
#'   - a rule that asks more of a target than it has room for.
#'   - population left over after the last rule.
#'
#'   The last two are conditions of class `imumap_oversubscription_error` and
#'   `imumap_unallocated_error`. Their `fields` hold the `flows` placed so far,
#'   and the `oversubscribed` targets or the `unallocated` population.
#'
#'   It warns when a rule matches no source-target pairs, and when a boundary
#'   names sources that do not exist.
#'
#' @return an `imumap_allocation` object, a list with elements:
#'   - `estimate`: a [data.table::data.table()] with one row per target and age
#'     band: `id`, `age_min`, `age_max`, `population` (as provided),
#'     `allocated_population`, `coverage` (`NA` where no source allocates to
#'     the target), and any other columns of the target demography.
#'   - `flows`: a `data.table` with one row per source, target, age band and
#'     rule: `source_id`, `target_id`, `age_min`, `age_max`, `rule` (its
#'     position in `rules`), `allocated_population`, and `distance`.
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
#' res <- reproject(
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
#'       id = c("c1", "c2"), age_min = 5, age_max = 10,
#'       population = c(100, 150)
#'     )
#'   ),
#'   rules = allocation_rules(rule(kernel = uniform()))
#' )
#' res$estimate
#' res$flows
#'
#' @autoglobal
#' @export
reproject <- function(
  geography,
  demography,
  rules = imuMAP::allocation_rules()
) {
  stop_fmt_if(
    !inherits(demography, "imumap_demography") &&
      !is_source_target_list(demography),
    ERR_INVALID_DEMOGRAPHY,
    arg = "demography"
  )
  stop_fmt_if(
    !inherits(rules, "imumap_rules"),
    ERR_INVALID_RULES,
    arg = "rules"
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
    demography <- canonicalize_demography(
      source = demography$source,
      target = demography$target,
      geography = geography
    )
  }
  src <- demography$source
  tgt <- demography$target
  bands <- unique(tgt[, c("age_min", "age_max")])
  labels <- age_band_label(bands)

  # target pieces and distances do not depend on age
  source_ids <- as.character(geography$source$id)
  bounds <- gather_boundaries(
    rules,
    source_ids,
    sf::st_crs(geography$target)
  )
  pieces <- cut_targets(split_geography(geography), bounds)
  distance <- matrix(
    as.numeric(sf::st_distance(
      sf::st_geometry(geography$source),
      sf::st_centroid(pieces$geometry)
    )),
    nrow = length(source_ids)
  )
  unit_index <- match(pieces$unit, as.character(geography$target$id))

  # the pairs each rule's kernel may reach, whatever the age
  reach <- lapply(seq_along(rules), function(r) {
    out <- distance <= rules[[r]]$kernel$max_distance
    uses <- bounds$uses[[r]]
    if (!is.null(uses)) {
      out <- out & (uses %*% t(pieces$inside)) > 0
    }
    out
  })

  # work out every band's eligibility first, so that problems with the rules
  # are reported before any allocation
  matched_any <- logical(length(rules))
  setup <- lapply(seq_len(nrow(bands)), function(b) {
    lo <- bands$age_min[b]
    hi <- bands$age_max[b]
    band_src <- src[age_min == lo & age_max == hi]
    band_src <- band_src[match(source_ids, as.character(band_src$id))]
    band_tgt <- tgt[age_min == lo & age_max == hi]
    supply <- band_src$population
    supply[is.na(supply)] <- 0

    columns <- function(layer) {
      out <- sf::st_drop_geometry(layer)
      out$age_min <- rep(lo, nrow(out))
      out$age_max <- rep(hi, nrow(out))
      out
    }
    source_columns <- columns(geography$source)
    target_columns <- columns(geography$target)

    eligible <- lapply(seq_along(rules), function(r) {
      keep <- eval_rule_filter(
        rules[[r]],
        source_columns,
        target_columns,
        r
      )
      if (!is.null(bounds$uses[[r]])) {
        lacking <- rowSums(keep) > 0 & rowSums(bounds$uses[[r]]) == 0
        stop_fmt_if(
          any(lacking),
          ERR_BOUNDARY_MISSING_SOURCE,
          rule = r,
          count = sum(lacking),
          ids = source_ids[lacking]
        )
      }
      keep[, unit_index, drop = FALSE] & reach[[r]]
    })
    matched_any <<- matched_any | vapply(eligible, any, logical(1))

    covered <- Reduce(`|`, lapply(eligible, \(m) rowSums(m) > 0))
    stranded <- supply > 0 & !covered
    stop_fmt_if(
      any(stranded),
      ERR_SOURCE_NO_RULE,
      count = sum(stranded),
      band = labels[b],
      ids = source_ids[stranded]
    )

    # a target feature's population is divided between its pieces by area
    population <- band_tgt$population[match(
      pieces$unit,
      as.character(band_tgt$id)
    )]
    population[is.na(population)] <- 0

    coverage <- band_src$coverage
    list(
      lo = lo,
      hi = hi,
      source_id = band_src$id,
      target = band_tgt[match(
        as.character(geography$target$id),
        as.character(band_tgt$id)
      )],
      supply = supply,
      coverage = coverage,
      capacity = population * pieces$share,
      eligible = eligible
    )
  })
  warn_fmt_if(!all(matched_any), MSG_RULE_NO_PAIRS, rules = which(!matched_any))

  flows <- list()
  estimates <- list()
  leftover <- list()
  for (b in seq_along(setup)) {
    band <- setup[[b]]
    placed <- allocate(
      band$supply,
      band$capacity,
      band$eligible,
      distance,
      rules,
      pieces$unit
    )
    band_flows <- summarize_flows(placed$flows, band, pieces, distance)
    flows <- c(flows, list(band_flows$flows))

    if (!is.null(placed$oversubscribed)) {
      detail <- placed$oversubscribed
      stop_fmt_if(
        TRUE,
        ERR_OVERSUBSCRIBED,
        rule = detail$rule[1],
        count = nrow(detail),
        band = labels[b],
        detail = sprintf(
          "%s (requested %s, room %s)",
          detail$target_id,
          signif(detail$requested, 4),
          signif(detail$room, 4)
        ),
        flows = data.table::rbindlist(flows),
        oversubscribed = detail,
        class = "imumap_oversubscription_error"
      )
    }

    left <- placed$remaining > 0
    leftover <- c(
      leftover,
      list(data.table::data.table(
        source_id = band$source_id[left],
        age_min = rep(band$lo, sum(left)),
        age_max = rep(band$hi, sum(left)),
        population = placed$remaining[left]
      ))
    )
    estimates <- c(estimates, list(band_flows$estimate))
  }
  flows <- data.table::rbindlist(flows)
  leftover <- data.table::rbindlist(leftover)
  stop_fmt_if(
    nrow(leftover) > 0,
    ERR_UNALLOCATED,
    detail = sprintf(
      "%s [%s, %s): %s",
      leftover$source_id,
      leftover$age_min,
      leftover$age_max,
      signif(leftover$population, 4)
    ),
    flows = flows,
    unallocated = leftover,
    class = "imumap_unallocated_error"
  )

  structure(
    list(estimate = data.table::rbindlist(estimates), flows = flows),
    class = "imumap_allocation"
  )
}

#' @title Summarize One Age Band's Flows
#'
#' @description Adds the pieces of each target back together, giving the flows
#'   by ID and the target table with its allocated population and coverage.
#'
#' @param placed the `flows` element of `allocate()`'s result.
#' @param band the list of the band's inputs built by [reproject()].
#' @param pieces the list returned by `cut_targets()`.
#' @param distance numeric source-by-piece distance matrix.
#'
#' @return a list with elements `flows` and `estimate`, as described for
#'   [reproject()].
#'
#' @keywords internal
#' @noRd
#' @autoglobal
summarize_flows <- function(placed, band, pieces, distance) {
  target <- data.table::copy(band$target)
  unit <- match(pieces$unit, as.character(target$id))
  by_pair <- data.table::data.table(
    source = placed$source,
    target = unit[placed$piece],
    rule = placed$rule,
    n = placed$allocated_population,
    d = distance[cbind(placed$source, placed$piece)]
  )[,
    .(n = sum(n), d = sum(n * d) / sum(n)),
    by = .(source, target, rule)
  ]
  data.table::setorder(by_pair, rule, source, target)

  flows <- data.table::data.table(
    source_id = band$source_id[by_pair$source],
    target_id = target$id[by_pair$target],
    age_min = rep(band$lo, nrow(by_pair)),
    age_max = rep(band$hi, nrow(by_pair)),
    rule = by_pair$rule,
    allocated_population = by_pair$n,
    distance = by_pair$d
  )

  total <- vaccinated <- numeric(nrow(target))
  sums <- by_pair[,
    .(n = sum(n), v = sum(n * band$coverage[source])),
    by = target
  ]
  total[sums$target] <- sums$n
  vaccinated[sums$target] <- sums$v
  data.table::set(
    target,
    j = c("allocated_population", "coverage"),
    value = list(total, ifelse(total > 0, vaccinated / total, NA_real_))
  )
  data.table::setcolorder(
    target,
    c(
      "id",
      "age_min",
      "age_max",
      "population",
      "allocated_population",
      "coverage"
    )
  )
  list(flows = flows, estimate = target)
}

#' @title Print an Allocation
#'
#' @description Prints the totals of an `imumap_allocation` and the first rows
#'   of its two tables.
#'
#' @param x an `imumap_allocation` object.
#' @param ... ignored.
#' @param n an integer, the number of rows to show from each table
#'   (default: 3).
#'
#' @return `x`, invisibly.
#' @export
print.imumap_allocation <- function(x, ..., n = 3) {
  cat(
    "<imumap_allocation>\n",
    "Allocated population: ",
    format(sum(x$flows$allocated_population)),
    "\n\nEstimate:\n",
    sep = ""
  )
  print(utils::head(x$estimate, n))
  cat("\nFlows:\n")
  print(utils::head(x$flows, n))
  invisible(x)
}
