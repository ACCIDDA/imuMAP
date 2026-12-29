#' @title Canonicalize Source and Target Geographies
#'
#' @description Checks that source and target spatial layers are valid,
#'   compatible inputs, and puts them in the target's coordinate reference
#'   system (CRS).
#'
#' @param source an [`sf`][sf::sf] object of source locations, with:
#'   - `id`: a column of unique, non-missing IDs, all of one atomic type. These
#'     values provide the set of locations that must appear in the source demography (see
#'     [canonicalize_demography()]).
#'   - geometry: non-empty single points (`POINT`), with a CRS.
#'
#'   Other columns are kept, and can be used by eligibility rules.
#' @param target an [`sf`][sf::sf] object of target locations, with:
#'   - `id`: a column of unique, non-missing IDs, all of one atomic type
#'     (which may differ from the source's). These values provide the set of
#'     locations that must appear in the target demography (see
#'     [canonicalize_demography()]).
#'   - geometry: non-empty, valid, mutually non-overlapping polygons
#'     (`POLYGON` or `MULTIPOLYGON`), with a CRS, that together enclose every
#'     source location.
#'
#'   Other columns are kept, and can be used by eligibility rules.
#'
#' @details
#'   Working step by step, this is the first step: [canonicalize_demography()]
#'   and [reproject()] take its result as the reference for locations.
#'   [reproject()] also accepts a `list(source = ..., target = ...)` directly,
#'   and calls this function on it.
#'
#'   Currently, source locations must be single points (e.g. schools) and
#'   target locations polygons (e.g. census block groups); future releases
#'   may relax this. The function reports every
#'   failing check it can make, not just the first: it checks each layer on
#'   its own first, and checks overlaps and enclosure only once both layers
#'   pass. When several checks fail, the error lists them all, and the
#'   condition carries their messages in `failures`.
#'
#'   The function raises errors for:
#'   - inputs that are not [`sf`][sf::sf] objects, have no rows, have empty
#'     geometries, or lack a CRS.
#'   - missing `id` columns, or `id` columns that are not a single atomic type,
#'     contain `NA`, or contain duplicates.
#'   - layers that mix points and polygons, or whose geometry types differ
#'     from the current support (single points for source, polygons for
#'     target). A source feature with several points (`MULTIPOINT`) gets its
#'     own error: split it into single points with their own IDs, and divide
#'     its population between them.
#'   - polygon layers with invalid geometries (e.g. self-intersecting) or
#'     overlapping polygons (polygons may share boundaries).
#'   - source locations outside every target polygon (a location exactly on a
#'     boundary counts as inside).
#'
#'   It also informs you when it transforms the source into the target's CRS,
#'   and warns when a target feature has several polygons. Later steps
#'   split such a feature into its polygons automatically, allocating to each
#'   by its own centroid and dividing the feature's population between them in
#'   proportion to area. To avoid the warning, or to divide the population
#'   differently, split these multipolygon locations (and their demographic
#'   data) into separate features with their own IDs before canonicalization.
#'
#'   A projected CRS in metres (e.g. EPSG:32119 for North Carolina) is
#'   recommended for `target`: the overlap check treats coordinates as planar,
#'   which is only meaningful for projected coordinates.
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
#' @description Checks the source (e.g. school) and target (e.g. CBG)
#'   demographic tables against the geography and against each other, aligns
#'   the source age bands to the target age bands, and returns tables keyed to
#'   the geography's locations.
#'
#' @param source a [data.frame()] of source populations and coverage by age band,
#'   with columns:
#'   - `id`: location IDs, of the same type as the geography's source IDs.
#'   - `age_min`: non-negative numbers, with no missing values, giving the
#'     inclusive start of the age band.
#'   - `age_max`: numbers greater than `age_min`, giving the exclusive end of
#'     the age band. This column is optional, and missing values (or a
#'     missing column) mean `age_min + 1`.
#'   - `population`: non-negative numbers.
#'   - `coverage`: numbers from 0 to 1, with no missing values.
#'
#'   Within each location, the age bands must not overlap and must leave no
#'   gaps. Every location must have the same age bands, so the table has one
#'   age range and one breakdown. The source age range must cover the target
#'   age range. Other columns are kept.
#' @param target a [data.frame()] of target populations by age band, with columns:
#'   - `id`: location IDs, of the same type as the geography's target IDs.
#'   - `age_min`: non-negative numbers, with no missing values, giving the
#'     inclusive start of the age band.
#'   - `age_max`: numbers greater than `age_min`, giving the exclusive end of
#'     the age band. This column is optional, and missing values (or a
#'     missing column) mean `age_min + 1`.
#'   - `population`: non-negative numbers.
#'
#'   Within each location, the age bands must not overlap and must leave no
#'   gaps. Every location must have the same age bands, so the table has one
#'   age range and one breakdown, which may differ from the source's. Other
#'   columns are kept, except `coverage` and `allocated_population`, which are
#'   dropped with a warning.
#' @param geography an `imumap_geography` object from
#'   [canonicalize_geography()], or a list with `sf` elements `source` and
#'   `target`, which `canonicalize_demography()` canonicalizes first.
#'
#' @details
#'   This step follows [canonicalize_geography()], whose result is the
#'   `geography` argument. The geography is the reference for locations, and
#'   the two sides are matched separately: `source` `id`s against the
#'   geography's source locations, and `target` `id`s against its target
#'   locations. Every location in the geography must have rows in the
#'   corresponding table, and rows for locations the corresponding geography
#'   layer lacks are dropped, with a message. Each row gives the
#'   population of one location in one age band, from `age_min` (inclusive) to
#'   `age_max` (exclusive), as in `imuGAP`. For example, the band for ages 5 to
#'   9 is `age_min = 5` and `age_max = 10`. When `age_max` is missing, the
#'   function fills in `age_min + 1`, as in `imuGAP`, and informs you.
#'
#'   Source and target may use different age bands, but the source age range
#'   must cover the target age range. Source rows whose age band lies wholly
#'   outside the target age range are dropped, with a message. The function
#'   then gives the source the target's bands in two steps:
#'   1. Split: each source band is split at every target band boundary inside
#'      it. Its population is divided between the pieces in proportion to their age
#'      span, assuming ages are spread evenly within the band, and its
#'      coverage stays the same. Pieces outside the target age range are
#'      dropped. The function warns when it splits a band.
#'   1. Merge: within each location, the pieces inside each target band are
#'      merged. Populations are summed, and coverage is the average weighted by
#'      population (a plain mean if the populations sum to zero). Other `source` columns
#'      describe a location, so each must have one value per location, and
#'      the merged rows carry it.
#'
#'   Within each table, all locations must currently share one breakdown into
#'   bands; future releases may relax this.
#'
#'   The function raises errors for:
#'   - a `geography` that is neither an `imumap_geography` nor a list with
#'     `source` and `target` that can be converted to one, and any error from
#'     canonicalizing such a list.
#'   - non-data-frame inputs.
#'   - missing required columns.
#'   - `source` or `target` `id` columns whose type differs from the type of
#'     the `id` column in the corresponding `geography` layer (integer and
#'     double count as one numeric type).
#'   - `geography` source or target locations that have no rows in the
#'     corresponding `source` or `target` table.
#'   - non-numeric or negative populations.
#'   - coverage that is missing, non-numeric, or outside \[0, 1\].
#'   - missing `age_min` values.
#'   - age bands that are non-numeric, negative, or have `age_max` not above
#'     `age_min`.
#'   - duplicate `id`/age band combinations.
#'   - age bands that overlap, or leave gaps, within a location.
#'   - locations in one table that cover different age ranges, or use
#'     different breakdowns into bands.
#'   - a source age range that does not cover the target age range.
#'   - `source` columns other than the standard ones that take more than one
#'     value within a location.
#'   - source populations that exceed the target population in an age band, once the
#'     source is aligned.
#'
#'   It warns when:
#'   - the target has a `coverage` or `allocated_population` column (the
#'     function ignores it).
#'   - a source age band is split to match the target age bands.
#'   - any column has missing values.
#'
#' @return an `imumap_demography` object, a list with elements:
#'   - `source`: a [data.table::data.table()] with columns `id`, `age_min`,
#'     `age_max`, `population` and `coverage`, plus any other `source` columns whose
#'     values survive merging, with one row per `id` and target age band.
#'   - `target`: a [data.table::data.table()] with columns `id`, `age_min`,
#'     `age_max` and `population`, plus any other `target` columns except
#'     `coverage` and `allocated_population`, one row per `id` and age band.
#'
#'   In both, `id` keeps the type it has in the geography, only IDs in the
#'   geography remain, and the age bands are the target's.
#'
#' @examples
#' pts <- sf::st_sfc(sf::st_point(c(0.5, 0.5)), sf::st_point(c(1, 1)), crs = 4326)
#' src <- sf::st_sf(id = c("s1", "s2"), geometry = pts)
#' poly_mat <- matrix(c(0, 0, 2, 0, 2, 2, 0, 2, 0, 0), ncol = 2, byrow = TRUE)
#' tgt <- sf::st_sf(id = "c1", geometry = sf::st_sfc(sf::st_polygon(list(poly_mat)), crs = 4326))
#'
#' dem <- canonicalize_demography(
#'   source = data.frame(
#'     id = c("s1", "s2"), age_min = 5, age_max = 10,
#'     population = c(40, 60), coverage = c(0.88, 0.93)
#'   ),
#'   target = data.frame(id = "c1", age_min = 5, age_max = 10, population = 250),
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

  # copies, so renaming below never touches the caller's tables
  src <- data.table::copy(data.table::as.data.table(source))
  tgt <- data.table::copy(data.table::as.data.table(target))

  # check that the source has the required columns
  for (col in c("id", "age_min", "population", "coverage")) {
    stop_fmt_if(
      !col %in% names(src),
      ERR_MISSING_COLUMN,
      col = col,
      name = "source"
    )
  }

  # check that the target has the required columns
  for (col in c("id", "age_min", "population")) {
    stop_fmt_if(
      !col %in% names(tgt),
      ERR_MISSING_COLUMN,
      col = col,
      name = "target"
    )
  }

  # age_min is required; a missing age_max means age_min + 1
  src <- fill_age_max(src, "source")
  tgt <- fill_age_max(tgt, "target")

  # warn about columns in the target that the output replaces
  ignored <- intersect(c("coverage", "allocated_population"), names(tgt))
  for (col in ignored) {
    warn_fmt_if(TRUE, MSG_IGNORED_TARGET_COLUMN, col = col, name = "target")
  }

  # warnings if there are missing data/NAs in any column of source or target
  # (checked up front so the user sees them before any error that NAs cause)
  src_na_cols <- names(src)[vapply(src, anyNA, logical(1))]
  tgt_na_cols <- names(tgt)[vapply(tgt, anyNA, logical(1))]
  warn_fmt_if(
    length(src_na_cols) > 0,
    MSG_MISSING_VALUES,
    name = "source",
    cols = src_na_cols
  )
  warn_fmt_if(
    length(tgt_na_cols) > 0,
    MSG_MISSING_VALUES,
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

  # populations must be numeric and non-negative
  stop_fmt_if(
    !is.numeric(src$population) || any(src$population < 0, na.rm = TRUE),
    ERR_INVALID_POPULATION,
    name = "source"
  )
  stop_fmt_if(
    !is.numeric(tgt$population) || any(tgt$population < 0, na.rm = TRUE),
    ERR_INVALID_POPULATION,
    name = "target"
  )

  # check that coverage in source is between 0 and 1; error message if not
  stop_fmt_if(
    !is.numeric(src$coverage) ||
      any(src$coverage < 0 | src$coverage > 1, na.rm = TRUE),
    ERR_INVALID_COVERAGE,
    name = "source"
  )

  # missing coverage has no safe default: 0 would mean no one is vaccinated
  stop_fmt_if(
    anyNA(src$coverage),
    ERR_MISSING_COVERAGE,
    name = "source",
    ids = src$id[is.na(src$coverage)]
  )

  # age bands must be numeric, non-negative and ordered
  stop_fmt_if(!valid_age_bands(src), ERR_INVALID_AGE_BANDS, name = "source")
  stop_fmt_if(!valid_age_bands(tgt), ERR_INVALID_AGE_BANDS, name = "target")

  # check that each id appears at most once per age band
  stop_fmt_if(
    anyDuplicated(src[, c("id", "age_min", "age_max")]) > 0,
    ERR_DUPLICATE_ID_AGE,
    name = "source"
  )
  stop_fmt_if(
    anyDuplicated(tgt[, c("id", "age_min", "age_max")]) > 0,
    ERR_DUPLICATE_ID_AGE,
    name = "target"
  )

  # age bands: each table must cover one age range, without overlaps or gaps,
  # in one breakdown shared by all its locations; the source range must then
  # cover the target range. Report every failing check of a stage together.
  failures <- c(
    check_age_structure(src, "source"),
    check_age_structure(tgt, "target"),
    check_location_columns(src, "source")
  )
  stop_fmt_if(
    length(failures) > 0,
    ERR_MULTIPLE_FAILURES,
    context = "`canonicalize_demography()`",
    count = length(failures),
    failures = failures
  )

  src_range <- range_label(src)
  tgt_range <- range_label(tgt)
  failures <- add_failure_if(
    character(),
    min(src$age_min) > min(tgt$age_min) | max(src$age_max) < max(tgt$age_max),
    ERR_SOURCE_NOT_COVERING_TARGET,
    source_range = src_range,
    target_range = tgt_range
  )
  stop_fmt_if(
    length(failures) > 0,
    ERR_MULTIPLE_FAILURES,
    context = "`canonicalize_demography()`",
    count = length(failures),
    failures = failures
  )

  # source bands wholly outside the target age range cannot inform the target
  irrelevant <- src$age_max <= min(tgt$age_min) |
    src$age_min >= max(tgt$age_max)
  inform_fmt_if(
    any(irrelevant),
    MSG_DROPPED_SOURCE_AGE_BANDS,
    count = sum(irrelevant),
    target_range = tgt_range,
    bands = unique(age_band_label(src)[irrelevant])
  )
  src <- src[which(!irrelevant)]

  # align the source to the target bands: split source bands at the target
  # band boundaries, then merge the pieces within each target band
  aligned <- align_source(src, tgt)
  warn_fmt_if(
    length(aligned$split_bands) > 0,
    MSG_SPLIT_SOURCE_BANDS,
    groups = aligned$split_bands
  )
  src <- aligned$source

  # source populations cannot exceed target populations in an age band; error if they do
  src_band <- age_band_label(src)
  tgt_band <- age_band_label(tgt)
  src_tot <- tapply(src$population, src_band, sum, na.rm = TRUE)
  tgt_tot <- tapply(tgt$population, tgt_band, sum, na.rm = TRUE)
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

  # drop the ignored target columns (warned about above) so they don't mix
  # with the source coverage or the allocated output
  if (length(ignored) > 0) {
    tgt <- tgt[, setdiff(names(tgt), ignored), with = FALSE]
  }

  structure(
    list(source = src, target = tgt),
    class = "imumap_demography"
  )
}

#' @title Fill Missing Demographic Age Band Ends
#'
#' @description Replaces missing `age_max` values, or a missing `age_max`
#'   column, with `age_min + 1`, and informs the user when it does. Errors if
#'   `age_min` is non-numeric or has missing values.
#'
#' @param x a demographic [data.table::data.table()] with an `age_min` column.
#' @param name string naming the table in messages (`"source"` or `"target"`).
#'
#' @return `x`, with a complete `age_max` column.
#' @keywords internal
#' @noRd
fill_age_max <- function(x, name) {
  stop_fmt_if(anyNA(x$age_min), ERR_MISSING_AGE_MIN, name = name)
  stop_fmt_if(!is.numeric(x$age_min), ERR_INVALID_AGE_BANDS, name = name)

  age_max <- if ("age_max" %in% names(x)) x$age_max else rep(NA, nrow(x))
  unset <- is.na(age_max)
  if (
    inform_fmt_if(
      any(unset),
      MSG_FILLED_AGE_MAX,
      name = name,
      count = sum(unset)
    )
  ) {
    data.table::set(
      x,
      j = "age_max",
      value = ifelse(unset, x$age_min + 1, age_max)
    )
  }
  x
}

#' @title Align Source Age Bands to Target Age Bands
#'
#' @description Gives the source the target's age bands in two steps. First,
#'   each source band is split at every target band boundary inside it, with
#'   its population divided between the pieces in proportion to their age span and
#'   its coverage kept. Pieces outside the target age range are dropped. Then
#'   the pieces within each target band are merged per location, summing the
#'   populations and averaging the coverage weighted by population (a plain mean
#'   if the populations sum to zero). Other columns carry their one value per location.
#'   Relies on the invariants that `canonicalize_demography()` has checked: contiguous
#'   bands, with a source age range that covers the target's.
#'
#' @param src the source [data.table::data.table()], with `id`, `age_min`,
#'   `age_max`, `population` and `coverage` columns.
#' @param tgt the target [data.table::data.table()], with `age_min` and
#'   `age_max` columns.
#'
#' @return a list with elements:
#'   - `source`: the aligned source, one row per `id` and target band.
#'   - `split_bands`: labels of the source bands that were split, or had ages
#'     outside the target range cut off.
#'
#' @keywords internal
#' @noRd
#' @autoglobal
align_source <- function(src, tgt) {
  tgt_bands <- unique(tgt[, c("age_min", "age_max")])
  data.table::setorder(tgt_bands, age_min)
  cuts <- sort(unique(c(tgt_bands$age_min, tgt_bands$age_max)))
  range_lo <- min(cuts)
  range_hi <- max(cuts)

  # split each source band at the cuts inside it
  pieces <- data.table::rbindlist(lapply(seq_len(nrow(src)), function(i) {
    pts <- sort(unique(c(
      src$age_min[i],
      cuts[cuts > src$age_min[i] & cuts < src$age_max[i]],
      src$age_max[i]
    )))
    data.table::data.table(
      row = i,
      piece_min = pts[-length(pts)],
      piece_max = pts[-1]
    )
  }))
  cut_off <- pieces[piece_min < range_lo | piece_max > range_hi, unique(row)]
  split_rows <- union(pieces[, .N, by = row][N > 1, row], cut_off)
  pieces <- pieces[piece_min >= range_lo & piece_max <= range_hi]

  split <- src[pieces$row]
  share <- (pieces$piece_max - pieces$piece_min) /
    (split$age_max - split$age_min)
  split[, population := population * share]
  band <- findInterval(pieces$piece_min, tgt_bands$age_min)
  split[, `:=`(
    age_min = tgt_bands$age_min[band],
    age_max = tgt_bands$age_max[band]
  )]

  # merge the pieces within each target band, location by location
  # other columns describe a location (one value per location, checked by
  # check_location_columns()), so each carries its first value
  keep <- setdiff(
    names(src),
    c("id", "age_min", "age_max", "population", "coverage")
  )
  merged <- split[,
    c(
      list(
        population = sum(population),
        coverage = if (sum(population) == 0) {
          mean(coverage)
        } else {
          sum(coverage * population) / sum(population)
        }
      ),
      lapply(.SD, function(x) x[1])
    ),
    by = .(id, age_min, age_max),
    .SDcols = keep
  ]
  data.table::setcolorder(
    merged,
    c("id", "age_min", "age_max", "population", "coverage", keep)
  )
  data.table::setorder(merged, id, age_min)

  list(
    source = merged,
    split_bands = unique(age_band_label(src[split_rows]))
  )
}

#' @title Check the Age Band Structure of a Demographic Table
#'
#' @description Collects every failure of the age band structure criteria of
#'   [canonicalize_demography()] for one table: within each location, bands
#'   must not overlap and must leave no gaps; all locations must cover the
#'   same age range; and all locations must share one breakdown into bands.
#'   Relies on valid bands (see `valid_age_bands()`).
#'
#' @param x a demographic [data.table::data.table()] with `id`, `age_min`
#'   and `age_max` columns.
#' @param name string naming the table in messages (`"source"` or `"target"`).
#'
#' @return a character vector of failure messages, empty if `x` passes.
#' @keywords internal
#' @noRd
#' @autoglobal
check_age_structure <- function(x, name) {
  bands <- x[, c("id", "age_min", "age_max")]
  data.table::setorder(bands, id, age_min, age_max)

  # compare each band's start with the furthest end of the bands before it
  bands[, prev_max := data.table::shift(cummax(age_max)), by = id]
  overlapping <- unique(bands[age_min < prev_max, id])
  gapped <- unique(bands[age_min > prev_max, id])

  ranges <- bands[, .(lo = min(age_min), hi = max(age_max)), by = id]
  range_labels <- unique(paste0("[", ranges$lo, ", ", ranges$hi, ")"))
  breakdowns <- unique(
    bands[, .(b = paste(age_min, age_max, collapse = ";")), by = id]$b
  )

  failures <- add_failure_if(
    character(),
    length(overlapping) > 0,
    ERR_AGE_OVERLAP,
    name = name,
    ids = overlapping
  )
  failures <- add_failure_if(
    failures,
    length(gapped) > 0,
    ERR_AGE_GAP,
    name = name,
    ids = gapped
  )
  failures <- add_failure_if(
    failures,
    length(range_labels) > 1,
    ERR_AGE_RANGE_MISMATCH,
    name = name,
    ranges = range_labels
  )
  add_failure_if(
    failures,
    length(breakdowns) > 1,
    ERR_AGE_BREAKDOWN_MISMATCH,
    name = name,
    count = length(breakdowns)
  )
}

#' @title Check Other Columns Hold One Value per Location
#'
#' @description Collects a failure when a column other than the standard
#'   demographic columns takes more than one value within a location, since
#'   such columns describe the location and not its age bands.
#'
#' @param x a demographic [data.table::data.table()] with an `id` column.
#' @param name string naming the table in messages.
#'
#' @return a character vector of failure messages, empty if `x` passes.
#' @keywords internal
#' @noRd
#' @autoglobal
check_location_columns <- function(x, name) {
  other <- setdiff(
    names(x),
    c("id", "age_min", "age_max", "population", "coverage")
  )
  varying <- other[vapply(
    other,
    \(col) x[, data.table::uniqueN(get(col)), by = id][, any(V1 > 1)],
    logical(1)
  )]
  add_failure_if(
    character(),
    length(varying) > 0,
    ERR_VARYING_COLUMNS,
    name = name,
    cols = varying
  )
}

#' @title Label the Age Range of a Demographic Table
#'
#' @description Labels the age range a table covers as
#'   `"[<min age_min>, <max age_max>)"`.
#'
#' @param x a demographic [data.table::data.table()] with `age_min` and
#'   `age_max` columns.
#'
#' @return a string.
#' @keywords internal
#' @noRd
range_label <- function(x) {
  paste0("[", min(x$age_min), ", ", max(x$age_max), ")")
}

#' @title Check Demographic Age Bands
#'
#' @description Age bands `[age_min, age_max)` are valid when `age_min` and
#'   `age_max` are numeric, `age_min` is non-negative, and `age_max` is greater
#'   than `age_min`. Both columns are complete by this point, because
#'   `fill_age_max()` runs first.
#'
#' @param x a demographic [data.table::data.table()] with `age_min` and
#'   `age_max` columns.
#'
#' @return `TRUE` if the age bands are valid, `FALSE` otherwise.
#' @keywords internal
#' @noRd
valid_age_bands <- function(x) {
  is.numeric(x$age_min) &&
    is.numeric(x$age_max) &&
    !any(x$age_min < 0 | x$age_max <= x$age_min, na.rm = TRUE)
}

#' @title Label Demographic Age Bands
#'
#' @description Labels each row's age band as `"[<age_min>, <age_max>)"`, or `NA`
#'   when either bound is missing. Equal bands get equal labels, so labels
#'   compare bands across tables.
#'
#' @param x a demographic [data.table::data.table()] with `age_min` and
#'   `age_max` columns.
#'
#' @return a character vector with one element per row of `x`.
#' @keywords internal
#' @noRd
age_band_label <- function(x) {
  ifelse(
    is.na(x$age_min) | is.na(x$age_max),
    NA_character_,
    paste0("[", x$age_min, ", ", x$age_max, ")")
  )
}

#' @title Check a Demographic ID Type Against the Geography"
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
    "Age bands:  ",
    paste(unique(age_band_label(x$source)), collapse = ", "),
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
#'   Populations sum over all age bands in `demography`: source `population` per
#'   source ID and target `population` per target ID.
#'
#' @param geography an `imumap_geography` object.
#' @param demography an `imumap_demography` object canonicalized against
#'   `geography`.
#'
#' @return a list with elements:
#'   - `source`: the source `sf` layer.
#'   - `target`: the target `sf` layer, one row per polygon part.
#'   - `source_population`: a named numeric vector of source populations, aligned to
#'     `source$id`.
#'   - `target_population`: a named numeric vector of target populations,
#'     aligned to the rows of `target` (`0` for targets without a matching
#'     row).
#'   - `target_units`, `part_unit`: the target feature IDs, and the feature
#'     ID of each `target` row.
#'
#' @keywords internal
#' @noRd
split_inputs <- function(geography, demography) {
  parts <- split_geography(geography)
  set_populations(parts, demography)
}

#' @title Split the Target Layer into Polygon Parts
#'
#' @description The geometric half of `split_inputs()`: one target row per
#'   polygon part, so each part is allocated to by its own centroid, with
#'   attributes repeated across the parts of a feature. Populations are not
#'   set; see `set_populations()`.
#'
#' @param geography an `imumap_geography` object.
#'
#' @return a list with elements `source`, `target`, `target_units`,
#'   `part_unit` (as for `split_inputs()`) and `part_share`, the share of its
#'   feature's area held by each part.
#'
#' @keywords internal
#' @noRd
split_geography <- function(geography) {
  unit_ids <- as.character(geography$target$id)
  tgt <- suppressWarnings(
    sf::st_cast(sf::st_cast(geography$target, "MULTIPOLYGON"), "POLYGON")
  )
  part_unit <- as.character(tgt$id)

  part_area <- as.numeric(sf::st_area(tgt))
  unit_area <- tapply(part_area, factor(part_unit, levels = unit_ids), sum)

  list(
    source = geography$source,
    target = tgt,
    target_units = unit_ids,
    part_unit = part_unit,
    part_share = part_area / as.numeric(unit_area[part_unit])
  )
}

#' @title Set Populations on Split Geography
#'
#' @description The demographic half of `split_inputs()`: sums `population` per ID
#'   over the rows of `demography`, and divides each target feature's
#'   population between its parts by area.
#'
#' @param parts the list returned by `split_geography()`.
#' @param demography an `imumap_demography` object canonicalized against the
#'   geography `parts` came from; it may hold a subset of age bands.
#'
#' @return `parts` with `source_population` and `target_population` added, as
#'   described for `split_inputs()`.
#'
#' @keywords internal
#' @noRd
#' @autoglobal
set_populations <- function(parts, demography) {
  src_pop <- demography$source[, .(n = sum(population, na.rm = TRUE)), by = id]
  tgt_pop <- demography$target[, .(n = sum(population, na.rm = TRUE)), by = id]

  # look totals up by ID name, whatever the ID type
  aligned <- function(totals, ids) {
    ids <- as.character(ids)
    v <- stats::setNames(totals$n, as.character(totals$id))[ids]
    v[is.na(v)] <- 0
    stats::setNames(v, ids)
  }

  # a feature's population is divided between its parts by area
  unit_pop <- aligned(tgt_pop, parts$target_units)
  part_pop <- unname(unit_pop[parts$part_unit] * parts$part_share)

  parts$source_population <- aligned(src_pop, parts$source$id)
  parts$target_population <- stats::setNames(part_pop, parts$part_unit)
  parts$part_share <- NULL
  parts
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
