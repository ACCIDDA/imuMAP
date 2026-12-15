#' @title Canonicalize Source and Target Geographies
#'
#' @description Canonicalizing source and target geographies means:
#'  - validating that both source and target are [`sf`][sf::sf] objects with at least
#'    one row, no empty geometries, and a CRS.
#'  - checking both for valid `id` columns. Each `id` column must be an
#'    atomic vector of a single type, internally unique, and free of `NA`;
#'    source and target may use different types. Each must ultimately match
#'    the type of the corresponding demography IDs (see
#'    [canonicalize_demography()]).
#'  - checking geometry types. Neither layer may mix points and polygons.
#'    Currently, source geometries must be points (`POINT`) and target
#'    geometries polygons (`POLYGON` or `MULTIPOLYGON`); future releases may
#'    relax this.
#'  - harmonizing their coordinate reference systems (CRS); if different, the
#'    target CRS will be preferred.
#'  - ensuring that polygon layers are valid (e.g. not self-intersecting) and
#'    internally non-overlapping (polygons may share boundaries), and that the
#'    target encloses all source locations (a location exactly on a boundary
#'    counts as enclosed).
#'
#' @details
#'   This method raises errors when canonicalization criteria fail. It
#'   reports every failing criterion it can check, not just the first one
#'   encountered: it checks each layer on its own first, and only checks
#'   overlap and enclosure once both layers pass. When several criteria
#'   fail, the error lists them all, and the condition carries their messages
#'   in `failures`.
#'
#'   A projected CRS in metres (e.g. EPSG:32119 for North Carolina) is
#'   recommended for `target`, so that geometry checks use planar geometry
#'   and later distance calculations are in metres.
#'
#' @param source an [`sf`][sf::sf] object representing source geometries (e.g. school
#'   points).
#' @param target an [`sf`][sf::sf] object representing target geometries (e.g. CBG
#'   polygons).
#'
#' @return an `imumap_geography` object, a list with elements:
#'   - `source`: the `source` `sf` object, in `target`'s CRS.
#'   - `target`: the `target` `sf` object.
#'
#'   Both keep their attribute columns, and guarantee an `id` column.
#'
#' @examples
#' data(geo_schools_sim)
#' data(geo_cbgs_sim)
#'
#' # Schools (WGS 84) are moved into the block groups' CRS (NC State Plane)
#' geo <- canonicalize_geography(source = geo_schools_sim, target = geo_cbgs_sim)
#' geo
#'
#' # Every failing check is reported together: here, a duplicated school ID
#' # and block groups without a CRS
#' bad_schools <- rbind(geo_schools_sim, geo_schools_sim[1, ])
#' no_crs_cbgs <- sf::st_set_crs(geo_cbgs_sim, NA)
#' try(canonicalize_geography(source = bad_schools, target = no_crs_cbgs))
#' @export
canonicalize_geography <- function(source, target) {
  context <- "`canonicalize_geography()`"
  layers <- list(source = source, target = target)
  expected_types <- list(
    source = "POINT",
    target = c("POLYGON", "MULTIPOLYGON")
  )

  # Stage 1: check each layer on its own
  failures <- character()
  for (r in names(layers)) {
    failures <- c(failures, check_valid_sf(layers[[r]], r, expected_types[[r]]))
  }
  stop_fmt_if(
    length(failures) > 0,
    ERR_MULTIPLE_FAILURES,
    context = context,
    count = length(failures),
    failures = failures
  )

  # make sure source and target CRS match
  if (sf::st_crs(source) != sf::st_crs(target)) {
    inform_fmt_if(
      TRUE,
      MSG_TRANSFORMED_SOURCE_CRS,
      from = sf::st_crs(source)$input,
      to = sf::st_crs(target)$input
    )
    source <- sf::st_transform(source, sf::st_crs(target))
  }

  # Stage 2: polygon layers must not overlap internally, and the target
  # must enclose the source
  failures <- character()
  layers <- list(source = source, target = target)
  for (r in names(layers)) {
    types <- unique(as.character(sf::st_geometry_type(layers[[r]])))
    if (identical(unique(geometry_kind(types)), "polygon")) {
      failures <- c(failures, check_overlaps(layers[[r]], r))
    }
  }

  # check that no source location falls outside every target polygon
  # (a point exactly on a polygon boundary counts as inside)
  n_hits <- lengths(sf::st_intersects(source, target))
  failures <- add_failure_if(
    failures,
    any(n_hits == 0),
    ERR_SOURCE_OUTSIDE_TARGET,
    count = sum(n_hits == 0),
    ids = source$id[n_hits == 0]
  )
  stop_fmt_if(
    length(failures) > 0,
    ERR_MULTIPLE_FAILURES,
    context = context,
    count = length(failures),
    failures = failures
  )

  n_parts <- count_parts(target)
  warn_fmt_if(
    any(n_parts > 1),
    MSG_MULTIPART_TARGETS,
    count = sum(n_parts > 1),
    ids = target$id[n_parts > 1]
  )

  structure(
    list(source = source, target = target),
    class = "imumap_geography"
  )
}

#' @title Check One Spatial Layer Is a Valid sf
#'
#' @description Collects every failure of the per-layer criteria of
#'   [canonicalize_geography()]: `sf` class, rows, `id` column, empty
#'   geometries, CRS, geometry kinds and types, and polygon validity. Checks
#'   that need an earlier criterion to hold (e.g. `id` values need an `id`
#'   column) are skipped when it fails.
#'
#' @param x the layer to check.
#' @param name string naming the layer in messages (`"source"` or
#'   `"target"`).
#' @param expected character vector of allowed geometry types.
#'
#' @return a character vector of failure messages, empty if `x` passes.
#' @keywords internal
#' @noRd
check_valid_sf <- function(x, name, expected) {
  failures <- add_failure_if(
    character(),
    !inherits(x, "sf"),
    ERR_INVALID_SF,
    arg = name
  )
  if (length(failures) > 0) {
    return(failures)
  }

  failures <- add_failure_if(failures, nrow(x) == 0, ERR_NO_ROWS, name = name)

  # id column: present, one atomic type, no NA, unique
  has_valid_id <- "id" %in% names(x) && is.atomic(x$id) && is.null(dim(x$id))
  if (!("id" %in% names(x))) {
    failures <- add_failure_if(
      failures,
      TRUE,
      ERR_MISSING_COLUMN,
      col = "id",
      name = name
    )
  } else if (!(is.atomic(x$id) && is.null(dim(x$id)))) {
    failures <- add_failure_if(
      failures,
      TRUE,
      ERR_INVALID_ID_TYPE,
      name = name,
      found = class(x$id)[1]
    )
  } else {
    if (anyNA(x$id)) {
      failures <- add_failure_if(failures, TRUE, ERR_MISSING_ID, name = name)
    }
    if (anyDuplicated(x$id) > 0) {
      failures <- add_failure_if(failures, TRUE, ERR_DUPLICATE_ID, name = name)
    }
  }

  failures <- add_failure_if(
    failures,
    any(sf::st_is_empty(x)),
    ERR_EMPTY_GEOMETRY,
    name = name
  )
  failures <- add_failure_if(
    failures,
    is.na(sf::st_crs(x)),
    ERR_INVALID_CRS,
    name = name
  )

  # geometry kinds: no mixing points and polygons, then the supported types
  geom_types <- as.character(sf::st_geometry_type(x))
  types <- unique(geom_types)
  kinds <- unique(geometry_kind(types))
  mixed <- length(kinds) > 1
  failures <- add_failure_if(
    failures,
    mixed,
    ERR_MIXED_GEOMETRY,
    name = name,
    found = types
  )

  # multipoints get their own, actionable message when points are expected
  multipoint <- geom_types == "MULTIPOINT" & "POINT" %in% expected
  if (any(multipoint)) {
    failures <- add_failure_if(
      failures,
      TRUE,
      ERR_MULTIPOINT_GEOMETRY,
      name = name,
      ids = if (has_valid_id) x$id[multipoint] else which(multipoint)
    )
    types <- setdiff(types, "MULTIPOINT")
  }
  failures <- add_failure_if(
    failures,
    !mixed && !all(types %in% expected),
    ERR_GEOMETRY_TYPE,
    role = name,
    expected = paste(expected, collapse = " or "),
    found = types
  )

  # polygon layers must be valid (e.g. no self-intersecting rings)
  if (!mixed && identical(kinds, "polygon")) {
    valid <- sf::st_is_valid(x)
    failures <- add_failure_if(
      failures,
      any(!valid, na.rm = TRUE),
      ERR_INVALID_GEOMETRY,
      name = name,
      ids = x$id[!valid & !is.na(valid)]
    )
  }

  failures
}

#' @title Count Polygon Parts per Feature
#'
#' @description Counts the polygons in each feature of a polygon layer: 1 for
#'   a `POLYGON` (whatever its holes), the number of polygons in a
#'   `MULTIPOLYGON`.
#'
#' @param x an `sf` layer of `POLYGON` and `MULTIPOLYGON` features.
#'
#' @return an integer vector with one element per row of `x`.
#' @keywords internal
#' @noRd
count_parts <- function(x) {
  is_multi <- as.character(sf::st_geometry_type(x)) == "MULTIPOLYGON"
  ifelse(is_multi, lengths(sf::st_geometry(x)), 1L)
}

#' @title Classify Geometry Types by Kind
#'
#' @description Maps `sf` geometry type names to `"point"`, `"polygon"`, or
#'   `"other"`, so single and multi variants count as one kind.
#'
#' @param types character vector of geometry type names.
#'
#' @return a character vector the length of `types`.
#' @keywords internal
#' @noRd
geometry_kind <- function(types) {
  kind <- rep("other", length(types))
  kind[types %in% c("POINT", "MULTIPOINT")] <- "point"
  kind[types %in% c("POLYGON", "MULTIPOLYGON")] <- "polygon"
  kind
}

#' @title Check a Polygon Layer for Overlaps
#'
#' @description Finds pairs of polygons whose interiors overlap. The DE-9IM
#'   pattern `"2********"` (interiors share a 2D area) catches partial
#'   overlaps, containment and duplicate polygons in one pass, while polygons
#'   that only share a boundary, like adjacent CBGs, do not count.
#'
#' @param x a valid polygon `sf` layer with an `id` column.
#' @param name string naming the layer in messages.
#'
#' @return a character vector with one failure message, or empty.
#' @keywords internal
#' @noRd
check_overlaps <- function(x, name) {
  overlap_idx <- suppressMessages(
    sf::st_relate(x, x, pattern = "2********", sparse = TRUE)
  )
  pairs <- unlist(lapply(seq_along(overlap_idx), function(i) {
    j <- overlap_idx[[i]]
    j <- j[j > i] # drop self-matches and keep each pair once
    if (length(j) == 0) {
      return(NULL)
    }
    paste(x$id[i], "&", x$id[j])
  }))
  add_failure_if(
    character(),
    length(pairs) > 0,
    ERR_OVERLAPPING_POLYGONS,
    count = length(pairs),
    name = name,
    pairs = pairs
  )
}

#' @title Print Canonical Geography Summary
#'
#' @description Prints an `imumap_geography` object as its source and target
#'   layers, each in the abbreviated format of [sf::print.sf()]: a header
#'   (features, fields, geometry type, bounding box, CRS) and the first few
#'   features.
#'
#' @param x an `imumap_geography` object.
#' @param ... ignored.
#' @param n an integer, the number of features to print from each layer
#'   (default: 3).
#'
#' @return `x`, invisibly.
#' @export
print.imumap_geography <- function(x, ..., n = 3) {
  cat("<imumap_geography>\n\nSource:\n")
  print(x$source, n = n)
  cat("\nTarget:\n")
  print(x$target, n = n)
  invisible(x)
}

#' @title Coerce Input to a Canonical Geography
#'
#' @description Passes an `imumap_geography` through unchanged, and
#'   canonicalizes a `list(source = , target = )` with
#'   [canonicalize_geography()].
#'
#' @param x an `imumap_geography` object, or a list with elements `source`
#'   and `target`.
#' @param arg string naming `x` in conditions.
#'
#' @return an `imumap_geography` object.
#' @keywords internal
#' @noRd
as_geography <- function(x, arg) {
  if (inherits(x, "imumap_geography")) {
    return(x)
  }
  stop_fmt_if(
    !is_source_target_list(x),
    ERR_INVALID_GEOGRAPHY,
    arg = arg
  )
  canonicalize_geography(source = x$source, target = x$target)
}

#' @title Check for a Source and Target List
#'
#' @description Tests whether `x` is a plain list with `source` and `target`
#'   elements.
#'
#' @param x any object.
#'
#' @return a logical scalar.
#' @keywords internal
#' @noRd
is_source_target_list <- function(x) {
  is.list(x) && !is.data.frame(x) && all(c("source", "target") %in% names(x))
}

#' @title Canonicalize Source and Target Demographic Data
#'
#' @description Validates the source (e.g. school) and target (e.g. CBG)
#'   demographic tables against a geography and against each other.
#'
#'   The geography is the reference. Every source and target ID in
#'   `geography` must have demographic rows, or `canonicalize_demography()`
#'   errors. Rows for IDs that `geography` lacks are dropped, with a message.
#'
#'   Source data must contain `id`, `count` (or `population`, which is
#'   renamed to `count`), `coverage` and `age_group`. Target data must
#'   contain `id`, `population` and `age_group`.
#'
#'   Errors are raised for: a `geography` that is neither an
#'   `imumap_geography` nor a list with `source` and `target`, any error from
#'   canonicalizing such a list, non-data-frame inputs, missing required
#'   columns, `id` columns whose type differs from the geography's `id`
#'   columns (integer and double count as one numeric type), geography IDs
#'   without demographic rows, non-numeric or negative
#'   counts/populations, coverage outside \[0, 1\], negative numeric age
#'   groups, duplicate `id`/`age_group` combinations, source age groups absent
#'   from the target, and source counts that exceed the target population
#'   within an age group.
#'
#'   Warnings are raised for: a `coverage` column in the target, target age
#'   groups absent from the source, and missing values in any column.
#'
#' @param source a [data.frame()] of source counts and coverage by age group.
#' @param target a [data.frame()] of target population counts by age group.
#' @param geography an `imumap_geography` object from
#'   [canonicalize_geography()], or a list with `sf` elements `source` and
#'   `target`, which `canonicalize_demography()` canonicalizes first.
#'
#' @return an `imumap_demography` object, a list with elements:
#'   - `source`: a [data.table::data.table()] with columns `id`, `age_group`,
#'     `count` and `coverage`, plus any other `source` columns, one row per
#'     `id`/`age_group`.
#'   - `target`: a [data.table::data.table()] with columns `id`, `age_group`
#'     and `population`, plus any other `target` columns except `coverage`,
#'     one row per `id`/`age_group`.
#'
#'   In both, `id` keeps the type it has in the geography, `age_group` is
#'   character, and only IDs in the geography remain.
#'
#' @examples
#' pts <- sf::st_sfc(sf::st_point(c(0.5, 0.5)), sf::st_point(c(1, 1)), crs = 4326)
#' src <- sf::st_sf(id = c("s1", "s2"), geometry = pts)
#' poly_mat <- matrix(c(0, 0, 2, 0, 2, 2, 0, 2, 0, 0), ncol = 2, byrow = TRUE)
#' tgt <- sf::st_sf(id = "c1", geometry = sf::st_sfc(sf::st_polygon(list(poly_mat)), crs = 4326))
#'
#' dem <- canonicalize_demography(
#'   source = data.frame(
#'     id = c("s1", "s2"), age_group = "5-9",
#'     count = c(40, 60), coverage = c(0.88, 0.93)
#'   ),
#'   target = data.frame(id = "c1", age_group = "5-9", population = 250),
#'   geography = list(source = src, target = tgt)
#' )
#'
#' @importFrom data.table as.data.table setnames
#' @export
canonicalize_demography <- function(source, target, geography) {
  geography <- as_geography(geography, "geography")

  # check that source and target are data frames
  stop_fmt_if(!is.data.frame(source), ERR_INVALID_DF, arg = "source")
  stop_fmt_if(!is.data.frame(target), ERR_INVALID_DF, arg = "target")

  src <- data.table::as.data.table(source)
  tgt <- data.table::as.data.table(target)

  # accept "population" as an alias for the source "count" column
  if (!"count" %in% names(src) && "population" %in% names(src)) {
    data.table::setnames(src, "population", "count")
  }

  # check that columns id, count, coverage and age group are in the source
  for (col in c("id", "count", "coverage", "age_group")) {
    stop_fmt_if(
      !col %in% names(src),
      ERR_MISSING_COLUMN,
      col = col,
      name = "source"
    )
  }

  # check that columns id, population and age groups are in the target
  for (col in c("id", "population", "age_group")) {
    stop_fmt_if(
      !col %in% names(tgt),
      ERR_MISSING_COLUMN,
      col = col,
      name = "target"
    )
  }

  # warning message if coverage column is in the target
  warn_fmt_if(
    "coverage" %in% names(tgt),
    WARN_COVERAGE_IN_TARGET,
    name = "target"
  )

  # warnings if there are missing data/NAs in any column of source or target
  # (checked up front so the user sees them before any error that NAs cause)
  src_na_cols <- names(src)[vapply(src, anyNA, logical(1))]
  tgt_na_cols <- names(tgt)[vapply(tgt, anyNA, logical(1))]
  warn_fmt_if(
    length(src_na_cols) > 0,
    WARN_MISSING_VALUES,
    name = "source",
    cols = src_na_cols
  )
  warn_fmt_if(
    length(tgt_na_cols) > 0,
    WARN_MISSING_VALUES,
    name = "target",
    cols = tgt_na_cols
  )

  # IDs must have the type the geography uses for the same role
  check_id_type(src$id, geography$source$id, "source")
  check_id_type(tgt$id, geography$target$id, "target")

  # the geography is the reference: every geography ID needs demographic
  # rows, and rows for IDs outside the geography are dropped
  src <- reconcile_ids(src, geography$source$id, "source")
  tgt <- reconcile_ids(tgt, geography$target$id, "target")

  # check if target population is numeric and non-negative
  stop_fmt_if(
    !is.numeric(tgt$population) || any(tgt$population < 0, na.rm = TRUE),
    ERR_NON_NUMERIC_POP
  )

  # check if source count is numeric and non-negative - error if not
  stop_fmt_if(
    !is.numeric(src$count) || any(src$count < 0, na.rm = TRUE),
    ERR_NON_NUMERIC_COUNT
  )

  # check that coverage in source is between 0 and 1; error message if not
  stop_fmt_if(
    !is.numeric(src$coverage) ||
      any(src$coverage < 0 | src$coverage > 1, na.rm = TRUE),
    ERR_INVALID_COVERAGE,
    name = "source"
  )

  # check that age groups in source and target are non-negative - error if
  # they are negative (only applies when age groups are stored as numbers;
  # labels such as "5-9" are not checked)
  stop_fmt_if(
    is.numeric(src$age_group) && any(src$age_group < 0, na.rm = TRUE),
    ERR_NEGATIVE_AGE_GROUP,
    name = "source"
  )
  stop_fmt_if(
    is.numeric(tgt$age_group) && any(tgt$age_group < 0, na.rm = TRUE),
    ERR_NEGATIVE_AGE_GROUP,
    name = "target"
  )

  # make age groups in source and target as characters
  src$age_group <- as.character(src$age_group)
  tgt$age_group <- as.character(tgt$age_group)

  # check that each id appears at most once per age group
  stop_fmt_if(
    anyDuplicated(src[, c("id", "age_group")]) > 0,
    ERR_DUPLICATE_ID_AGE,
    name = "source"
  )
  stop_fmt_if(
    anyDuplicated(tgt[, c("id", "age_group")]) > 0,
    ERR_DUPLICATE_ID_AGE,
    name = "target"
  )

  # NA age groups are reported by the missing-value warning above, so they
  # are left out of the comparisons below
  src_ages <- unique(stats::na.omit(src$age_group))
  tgt_ages <- unique(stats::na.omit(tgt$age_group))

  # check that all source age groups are in target age groups - error if not
  missing_in_tgt <- setdiff(src_ages, tgt_ages)
  stop_fmt_if(
    length(missing_in_tgt) > 0,
    ERR_UNMATCHED_AGE_GROUP,
    groups = missing_in_tgt
  )

  # warning if there are target age groups that are not in source age groups
  missing_in_src <- setdiff(tgt_ages, src_ages)
  warn_fmt_if(
    length(missing_in_src) > 0,
    WARN_UNUSED_TARGET_AGE_GROUP,
    groups = missing_in_src
  )

  # warning if some targets don't have a row for every target age group
  has_age <- !is.na(tgt$age_group)
  ages_per_id <- tapply(
    tgt$age_group[has_age],
    tgt$id[has_age],
    function(a) length(unique(a))
  )
  incomplete <- names(ages_per_id)[ages_per_id < length(tgt_ages)]
  warn_fmt_if(
    length(incomplete) > 0,
    WARN_INCOMPLETE_AGE_GROUPS,
    count = length(incomplete),
    ids = incomplete
  )

  # check if sum of source counts (grouped by age group) <= sum of target
  # population (grouped by age group); error if not
  src_tot <- tapply(src$count, src$age_group, sum, na.rm = TRUE)
  tgt_tot <- tapply(tgt$population, tgt$age_group, sum, na.rm = TRUE)
  exceeds <- names(src_tot)[src_tot > tgt_tot[names(src_tot)]]
  stop_fmt_if(
    length(exceeds) > 0,
    ERR_SOURCE_EXCEEDS_TARGET,
    groups = paste0(
      exceeds,
      " (",
      src_tot[exceeds],
      " > ",
      tgt_tot[exceeds],
      ")"
    )
  )

  # drop the target coverage column (warned about above) so it doesn't mix
  # with the source coverage values in the combined table
  if ("coverage" %in% names(tgt)) {
    tgt <- tgt[, setdiff(names(tgt), "coverage"), with = FALSE]
  }

  structure(
    list(source = src, target = tgt),
    class = "imumap_demography"
  )
}

#' @title Check a Demographic ID Type Against the Geography
#'
#' @description Errors when demographic IDs and geography IDs for one role
#'   have different types. Integer and double count as one numeric type, so
#'   `1L` and `1` match.
#'
#' @param ids the demographic `id` column.
#' @param geo_ids the geography `id` column for the same role.
#' @param name string naming the role in messages.
#'
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
check_id_type <- function(ids, geo_ids, name) {
  id_type <- function(x) if (is.numeric(x)) "numeric" else class(x)[1]
  stop_fmt_if(
    id_type(ids) != id_type(geo_ids),
    ERR_ID_TYPE_MISMATCH,
    name = name,
    found = id_type(ids),
    expected = id_type(geo_ids)
  )
  invisible(NULL)
}

#' @title Reconcile Demographic IDs Against the Geography
#'
#' @description Errors when geography IDs have no demographic rows, and drops
#'   (with a message) rows whose IDs the geography lacks.
#'
#' @param dt a [data.table::data.table()] with a character `id` column.
#' @param geo_ids character vector of the geography IDs for one role.
#' @param name string naming `dt` in conditions.
#'
#' @return a [data.table::data.table()], `dt` without rows outside `geo_ids`.
#' @keywords internal
#' @noRd
reconcile_ids <- function(dt, geo_ids, name) {
  missing_ids <- setdiff(geo_ids, dt$id)
  stop_fmt_if(
    length(missing_ids) > 0,
    ERR_DEMOGRAPHY_MISSING_IDS,
    name = name,
    count = length(missing_ids),
    ids = missing_ids
  )
  extra_ids <- setdiff(dt$id, geo_ids)
  inform_fmt_if(
    length(extra_ids) > 0,
    MSG_DROPPED_DEMOGRAPHY_IDS,
    name = name,
    count = length(extra_ids),
    ids = extra_ids
  )
  dt[dt$id %in% geo_ids]
}

#' @title Print Canonical Demography Summary
#'
#' @description Prints a concise summary of an `imumap_demography` object.
#'
#' @param x an `imumap_demography` object.
#' @param ... ignored.
#'
#' @return `x`, invisibly.
#' @export
print.imumap_demography <- function(x, ...) {
  cat(
    "<imumap_demography>\n",
    "Sources:    ",
    length(unique(x$source$id)),
    "\n",
    "Targets:    ",
    length(unique(x$target$id)),
    "\n",
    "Age groups: ",
    paste(unique(x$source$age_group), collapse = ", "),
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @title Split Canonical Inputs into Solver Inputs
#'
#' @description Pairs the canonical source and target layers with per-ID
#'   population vectors. Relies on the invariants that
#'   [canonicalize_geography()] and [canonicalize_demography()] guarantee
#'   and does not re-validate.
#'
#'   Populations sum over the age groups present in the source data: source
#'   `count` per source ID and target `population` per target ID.
#'
#' @param geography an `imumap_geography` object.
#' @param demography an `imumap_demography` object canonicalized against
#'   `geography`.
#'
#' @return a list with elements:
#'   - `source`: the source `sf` layer.
#'   - `target`: the target `sf` layer.
#'   - `source_count`: a named numeric vector of source counts, aligned to
#'     `source$id`.
#'   - `target_population`: a named numeric vector of target populations,
#'     aligned to `target$id` (`0` for targets without a matching row).
#'
#' @keywords internal
#' @noRd
#' @autoglobal
split_inputs <- function(geography, demography) {
  src <- geography$source
  unit_ids <- as.character(geography$target$id)

  # one target row per polygon part, so each part is allocated to by its own
  # centroid; attributes repeat across the parts of a feature
  tgt <- suppressWarnings(
    sf::st_cast(sf::st_cast(geography$target, "MULTIPOLYGON"), "POLYGON")
  )
  part_unit <- as.character(tgt$id)

  src_ages <- unique(demography$source$age_group)
  src_count <- demography$source[, .(n = sum(count, na.rm = TRUE)), by = id]
  tgt_pop <- demography$target[
    age_group %in% src_ages,
    .(n = sum(population, na.rm = TRUE)),
    by = id
  ]

  # look totals up by ID name, whatever the ID type
  aligned <- function(totals, ids) {
    ids <- as.character(ids)
    v <- stats::setNames(totals$n, as.character(totals$id))[ids]
    v[is.na(v)] <- 0
    stats::setNames(v, ids)
  }

  # a feature's population is divided between its parts by area
  unit_pop <- aligned(tgt_pop, unit_ids)
  part_area <- as.numeric(sf::st_area(tgt))
  unit_area <- tapply(part_area, factor(part_unit, levels = unit_ids), sum)
  part_pop <- unname(
    unit_pop[part_unit] * part_area / as.numeric(unit_area[part_unit])
  )

  list(
    source = src,
    target = tgt,
    source_count = aligned(src_count, src$id),
    target_population = stats::setNames(part_pop, part_unit),
    target_units = unit_ids,
    part_unit = part_unit
  )
}

#' @title Collapse Target Parts to Target Features
#'
#' @description Sums values held per target polygon part (the columns of a
#'   matrix, or the elements of a vector) into one value per target feature,
#'   in the order of the geography's target. Does not re-validate its input.
#'
#' @param x a numeric matrix with one column per part, or a numeric vector
#'   with one element per part.
#' @param parts the list returned by `split_inputs()`.
#'
#' @return a numeric matrix with one column per target feature, or a numeric
#'   vector with one element per feature, named by feature ID.
#' @keywords internal
#' @noRd
collapse_parts <- function(x, parts) {
  idx <- match(parts$part_unit, parts$target_units)
  if (is.matrix(x)) {
    out <- t(rowsum(t(x), idx))
    dimnames(out) <- list(rownames(x), parts$target_units)
    out
  } else {
    stats::setNames(as.vector(rowsum(x, idx)), parts$target_units)
  }
}

#' @title Expand Eligibility to Target Parts
#'
#' @description A logical eligibility matrix has one column per target
#'   feature; this repeats each column for the parts of its feature. Any other
#'   eligibility form is returned unchanged, since rules and predicates see
#'   the part rows, which carry their feature's attributes.
#'
#' @param eligibility the `eligibility` element of validated options.
#' @param parts the list returned by `split_inputs()`.
#'
#' @return `eligibility`, with matrix columns expanded to parts.
#' @keywords internal
#' @noRd
expand_eligibility <- function(eligibility, parts) {
  if (!is.matrix(eligibility)) {
    return(eligibility)
  }
  eligibility[, match(parts$part_unit, parts$target_units), drop = FALSE]
}
