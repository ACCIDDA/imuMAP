#' @title Canonicalize Spatial Source and Target Geometries
#'
#' @description Validates source and target geometries, harmonizes their 
#'   coordinate reference systems (CRS) by transforming `source` to match 
#'   `target`'s CRS if they differ, and combines them into a single `sf` object.
#'
#'   Both inputs must be `sf` objects with an `id` column, which is converted
#'   to character. A projected CRS in metres (e.g. `32119` for North
#'   Carolina) is recommended for `target`, so that all geometry checks use
#'   planar geometry and later distance calculations are in meters.
#'
#'   Errors are raised for: non-`sf` inputs, a missing `id` column, missing
#'   (`NA`) or duplicate IDs, empty geometries, invalid target geometries
#'   (e.g. self-intersecting rings), a missing CRS,
#'   target polygons whose interiors overlap (including one polygon inside
#'   another, or the same polygon twice; polygons that only share a boundary
#'   are allowed), and source locations that fall outside all target
#'   polygons (a location exactly on a boundary counts as inside).
#' 
#' Validates schema requirements (required `id` column, non-empty
#'   geometries, unique identifiers), checks for overlapping polygon geometries,
#'   and harmonizes coordinate reference systems (CRS) by transforming `source` 
#'   to match `target`'s CRS if they differ.
#'
#' @param source An `sf` object representing source geometries (e.g. school points).
#' @param target An `sf` object representing target geometries (e.g. CBG polygons).
#'
#' @return An `sf` object of class `imumap_spatial` with one row per source
#'   and target geometry, all in `target`'s CRS. The `role` column
#'   (`"source"` or `"target"`) says which input each row came from; columns
#'   present in only one input are `NA` for the other. Rows are identified by
#'   `role` and `id` together.
#'
#' @examples
#' pts <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 4326)
#' src <- sf::st_sf(id = c("s1", "s2"), geometry = pts)
#' poly_mat <- matrix(c(0, 0, 2, 0, 2, 2, 0, 2, 0, 0), ncol = 2, byrow = TRUE)
#' tgt <- sf::st_sf(id = "c1", geometry = sf::st_sfc(sf::st_polygon(list(poly_mat)), crs = 4326))
#' res <- canonicalize_geography(src, tgt)
#' @importFrom data.table rbindlist setcolorder
#' @export
canonicalize_geography <- function(source, target) {
  
  # checks if source and target are sf objects
  stop_fmt_if(!inherits(source, "sf"), ERR_INVALID_SF, arg = "source") 
  stop_fmt_if(!inherits(target, "sf"), ERR_INVALID_SF, arg = "target") 
  
  # check if source and target have "id" as column name 
  stop_fmt_if(
    !"id" %in% names(source),
    ERR_MISSING_COLUMN,
    col = "id",
    name = "source"
  )
  stop_fmt_if(
    !"id" %in% names(target),
    ERR_MISSING_COLUMN,
    col = "id",
    name = "target"
  )
  
  source$id <- as.character(source$id)
  target$id <- as.character(target$id)
  
  # error if any source and target "id" values are NA
  stop_fmt_if(anyNA(source$id), ERR_MISSING_ID, name = "source")
  stop_fmt_if(anyNA(target$id), ERR_MISSING_ID, name = "target")
  
  # check if there are any duplicated ids
  stop_fmt_if(anyDuplicated(source$id) > 0, ERR_DUPLICATE_ID, name = "source")
  stop_fmt_if(anyDuplicated(target$id) > 0, ERR_DUPLICATE_ID, name = "target")
  
  # make sure that geometry is not empty
  stop_fmt_if(any(sf::st_is_empty(source)), ERR_EMPTY_GEOMETRY, name = "source")
  stop_fmt_if(any(sf::st_is_empty(target)), ERR_EMPTY_GEOMETRY, name = "target")
  
  # make sure target geometries are valid (e.g. no self-intersecting rings) - CHECK
  valid <- sf::st_is_valid(target)
  stop_fmt_if(
    any(!valid, na.rm = TRUE),
    ERR_INVALID_GEOMETRY,
    name = "target",
    ids = fmt_list(target$id[!valid])
  )
  
  src_crs <- sf::st_crs(source)
  tgt_crs <- sf::st_crs(target)
  
  # make sure CRS is valid
  stop_fmt_if(is.na(src_crs), ERR_INVALID_CRS, name = "source")
  stop_fmt_if(is.na(tgt_crs), ERR_INVALID_CRS, name = "target")
  
  # make sure source and target CRS match
  if (src_crs != tgt_crs) {
    source <- sf::st_transform(source, tgt_crs)
  }
  
  # check that there are no overlapping target polygons. - CHECK
  # DE-9IM pattern "2********" = the interiors share a 2D area. This catches
  # partial overlaps, containment and duplicate polygons in one pass
  # (st_overlaps() alone misses containment), while polygons that only share
  # a boundary, like adjacent CBGs, do not count as overlapping.
  overlap_idx <- suppressMessages(
    sf::st_relate(target, target, pattern = "2********", sparse = TRUE)
  )
  overlap_pairs <- do.call(rbind, lapply(seq_along(overlap_idx), function(i) {
    j <- overlap_idx[[i]]
    j <- j[j > i] # drop self-matches and keep each pair once
    if (length(j) == 0) return(NULL)
    data.frame(a = target$id[i], b = target$id[j], stringsAsFactors = FALSE)
  }))
  stop_fmt_if(
    !is.null(overlap_pairs),
    ERR_OVERLAPPING_TARGETS,
    count = NROW(overlap_pairs),
    pairs = fmt_list(paste(overlap_pairs$a, "&", overlap_pairs$b))
  )
  
  # check that no source point location falls outside of any target polygons
  # (a point exactly on a polygon boundary counts as inside)
  n_hits <- lengths(sf::st_intersects(source, target))
  stop_fmt_if(
    any(n_hits == 0),
    ERR_SOURCE_OUTSIDE_TARGET,
    count = sum(n_hits == 0),
    ids = fmt_list(source$id[n_hits == 0])
  )
  
  # combine source and target into one sf object, labelled by a "role" column.
  # Columns found in only one of them (e.g. school_type, ALAND) are filled
  # with NA for the other.
  geom <- c(sf::st_geometry(source), sf::st_geometry(target))
  attrs <- data.table::rbindlist(
    list(
      source = sf::st_drop_geometry(source),
      target = sf::st_drop_geometry(target)
    ),
    idcol = "role", use.names = TRUE, fill = TRUE
  )
  data.table::setcolorder(attrs, c("role", "id"))
  out <- sf::st_sf(as.data.frame(attrs), geometry = geom)
  
  class(out) <- c("imumap_spatial", class(out))
  out
  
  # structure(
  #   list(source = source, target = target),
  #   class = "imumap_spatial"
  # )
}

#' @title Canonicalize Source and Target Demographic Data
#'
#' @description Validates the schemas of the source (e.g. school) and target
#'   (e.g. CBG) demographic tables and checks that they are consistent with
#'   each other.
#'
#'   Source data must contain `id`, `count` (or `population`, which is
#'   renamed to `count`), `coverage` and `age_group`. Target data must
#'   contain `id`, `population` and `age_group`.
#'
#'   Errors are raised for: non-data-frame inputs, missing required columns,
#'   non-numeric or negative counts/populations, coverage outside \[0, 1\],
#'   negative numeric age groups, duplicate `id`/`age_group` combinations,
#'   source age groups absent from the target, and source counts that exceed
#'   the target population within an age group.
#'
#'   Warnings are raised for: a `coverage` column in the target, target age
#'   groups absent from the source, and missing values in any column.
#'
#' @param source_data A `data.frame` or `data.table` of source counts and
#'   coverage by age group.
#' @param target_data A `data.frame` or `data.table` of target population
#'   counts by age group.
#'
#' @return A `data.table` of class `imumap_demography` with one row per
#'   source and target `id`/`age_group`. The `role` column (`"source"` or
#'   `"target"`) says which input each row came from. Source rows have `count`
#'   and `coverage` (and `NA` `population`); target rows have `population`
#'   (and `NA` `count` and `coverage`). `id` and `age_group` are character.
#'
#' @examples
#' src <- data.frame(
#'   id = c("s1", "s2"), age_group = c("5-9", "5-9"),
#'   count = c(40, 60), coverage = c(0.88, 0.93)
#' )
#' tgt <- data.frame(
#'   id = c("c1", "c2"), age_group = c("5-9", "5-9"),
#'   population = c(100, 250)
#' )
#' dem <- canonicalize_demography(src, tgt)
#'
#' @importFrom data.table as.data.table setattr setnames
#' @export
#' 
canonicalize_demography <- function(source_data, target_data) {
  
  # check that source and target are data frames
  stop_fmt_if(!is.data.frame(source_data), ERR_INVALID_DF, arg = "source_data")
  stop_fmt_if(!is.data.frame(target_data), ERR_INVALID_DF, arg = "target_data")
  
  src <- data.table::as.data.table(source_data)
  tgt <- data.table::as.data.table(target_data)
  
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
      name = "source_data"
    )
  }
  
  # check that columns id, population and age groups are in the target
  for (col in c("id", "population", "age_group")) {
    stop_fmt_if(
      !col %in% names(tgt),
      ERR_MISSING_COLUMN,
      col = col,
      name = "target_data"
    )
  }
  
  # warning message if coverage column is in the target
  warn_fmt_if(
    "coverage" %in% names(tgt),
    WARN_COVERAGE_IN_TARGET,
    name = "target_data"
  )
  
  # warnings if there are missing data/NAs in any column of source or target
  # (checked up front so the user sees them before any error that NAs cause)
  src_na_cols <- names(src)[vapply(src, anyNA, logical(1))]
  tgt_na_cols <- names(tgt)[vapply(tgt, anyNA, logical(1))]
  warn_fmt_if(
    length(src_na_cols) > 0,
    WARN_MISSING_VALUES,
    name = "source_data",
    cols = fmt_list(src_na_cols, max_n = Inf)
  )
  warn_fmt_if(
    length(tgt_na_cols) > 0,
    WARN_MISSING_VALUES,
    name = "target_data",
    cols = fmt_list(tgt_na_cols, max_n = Inf)
  )
  
  src$id <- as.character(src$id)
  tgt$id <- as.character(tgt$id)
  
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
    name = "source_data"
  )
  
  # check that age groups in source and target are non-negative - error if
  # they are negative (only applies when age groups are stored as numbers;
  # labels such as "5-9" are not checked)
  stop_fmt_if(
    is.numeric(src$age_group) && any(src$age_group < 0, na.rm = TRUE),
    ERR_NEGATIVE_AGE_GROUP,
    name = "source_data"
  )
  stop_fmt_if(
    is.numeric(tgt$age_group) && any(tgt$age_group < 0, na.rm = TRUE),
    ERR_NEGATIVE_AGE_GROUP,
    name = "target_data"
  )
  
  # make age groups in source and target as characters
  src$age_group <- as.character(src$age_group)
  tgt$age_group <- as.character(tgt$age_group)
  
  # check that each id appears at most once per age group
  stop_fmt_if(
    anyDuplicated(src[, c("id", "age_group")]) > 0,
    ERR_DUPLICATE_ID_AGE,
    name = "source_data"
  )
  stop_fmt_if(
    anyDuplicated(tgt[, c("id", "age_group")]) > 0,
    ERR_DUPLICATE_ID_AGE,
    name = "target_data"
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
    groups = fmt_list(missing_in_tgt)
  )
  
  # warning if there are target age groups that are not in source age groups
  missing_in_src <- setdiff(tgt_ages, src_ages)
  warn_fmt_if(
    length(missing_in_src) > 0,
    WARN_UNUSED_TARGET_AGE_GROUP,
    groups = fmt_list(missing_in_src)
  )
  
  # warning if some targets don't have a row for every target age group
  has_age <- !is.na(tgt$age_group)
  ages_per_id <- tapply(
    tgt$age_group[has_age], tgt$id[has_age],
    function(a) length(unique(a))
  )
  incomplete <- names(ages_per_id)[ages_per_id < length(tgt_ages)]
  warn_fmt_if(
    length(incomplete) > 0,
    WARN_INCOMPLETE_AGE_GROUPS,
    count = length(incomplete),
    ids = fmt_list(incomplete)
  )
  
  # check if sum of source counts (grouped by age group) <= sum of target
  # population (grouped by age group); error if not
  src_tot <- tapply(src$count, src$age_group, sum, na.rm = TRUE)
  tgt_tot <- tapply(tgt$population, tgt$age_group, sum, na.rm = TRUE)
  exceeds <- names(src_tot)[src_tot > tgt_tot[names(src_tot)]]
  stop_fmt_if(
    length(exceeds) > 0,
    ERR_SOURCE_EXCEEDS_TARGET,
    groups = fmt_list(paste0(
      exceeds, " (", src_tot[exceeds], " > ", tgt_tot[exceeds], ")"
    ))
  )

  # drop the target coverage column (warned about above) so it doesn't mix
  # with the source coverage values in the combined table
  if ("coverage" %in% names(tgt)) {
    tgt <- tgt[, setdiff(names(tgt), "coverage"), with = FALSE]
  }
  
  # combine source and target into one table, labelled by a "role" column
  dt <- data.table::rbindlist(
    list(source = src, target = tgt),
    idcol = "role", use.names = TRUE, fill = TRUE
  )
  data.table::setcolorder(dt, c("role", "id", "age_group"))
  
  data.table::setattr(dt, "class", c("imumap_demography", class(dt)))
  dt  
  # structure(
  #   list(source = src, target = tgt),
  #   class = "imumap_demographics"
  # )
}

#' @title Cross-Validate Canonicalized Geography and Demography
#'
#' @description Checks that the outputs of [canonicalize_geography()] and
#'   [canonicalize_demography()] are consistent with each other
#'
#'   Errors are raised when:
#'   * either input is not the output of its canonicalize function;
#'   * the geography has no geometry column, empty geometries or no CRS;
#'   * either input is missing the `role` or `id` columns, has `role` values
#'     other than `"source"` / `"target"`, or has no rows for a role;
#'   * the geography has missing or duplicate IDs within a role;
#'   * source geometries are not points, or target geometries are not
#'     polygons or multipolygons;
#'   * the source (or target) IDs differ between geography and demography,
#'     including when their numbers differ.
#'
#' @param geography An `imumap_spatial` object from [canonicalize_geography()].
#' @param demography An `imumap_demography` object from
#'   [canonicalize_demography()].
#'
#' @return A list of class `imumap_geodemo` with elements `geography` and
#'   `demography`, unchanged from the inputs.
#'
#' @examples
#' pts <- sf::st_sfc(sf::st_point(c(0.5, 0.5)), sf::st_point(c(1, 1)), crs = 4326)
#' src <- sf::st_sf(id = c("s1", "s2"), geometry = pts)
#' poly_mat <- matrix(c(0, 0, 2, 0, 2, 2, 0, 2, 0, 0), ncol = 2, byrow = TRUE)
#' tgt <- sf::st_sf(id = "c1", geometry = sf::st_sfc(sf::st_polygon(list(poly_mat)), crs = 4326))
#' geo <- canonicalize_geography(src, tgt)
#'
#' dem <- canonicalize_demography(
#'   data.frame(id = c("s1", "s2"), age_group = "5-9", count = c(40, 60),
#'              coverage = c(0.88, 0.93)),
#'   data.frame(id = "c1", age_group = "5-9", population = 250)
#' )
#' gd <- canonicalize_geodemo(geo, dem)
#'
#' @export
canonicalize_geodemo <- function(geography, demography) {
  
  # check that the inputs come from canonicalize_geography() and
  # canonicalize_demography()
  stop_fmt_if(
    !inherits(geography, "imumap_spatial"),
    ERR_INVALID_GEOGRAPHY,
    arg = "geography"
  )
  stop_fmt_if(
    !inherits(demography, "imumap_demography"),
    ERR_INVALID_DEMOGRAPHY,
    arg = "demography"
  )
  
  # check that the geography data has geometry information
  geom_col <- attr(geography, "sf_column")
  stop_fmt_if(
    !inherits(geography, "sf") || is.null(geom_col) ||
      !geom_col %in% names(geography) ||
      !inherits(geography[[geom_col]], "sfc"),
    ERR_NO_GEOMETRY,
    name = "geography"
  )
  stop_fmt_if(
    any(sf::st_is_empty(geography)),
    ERR_EMPTY_GEOMETRY,
    name = "geography"
  )
  stop_fmt_if(
    is.na(sf::st_crs(geography)),
    ERR_INVALID_CRS,
    name = "geography"
  )
  
  # check that both inputs have the role and id columns, that role only has
  # "source" and "target", and that both roles are present
  inputs <- list(geography = geography, demography = demography)
  for (nm in names(inputs)) {
    x <- inputs[[nm]]
    for (col in c("role", "id")) {
      stop_fmt_if(!col %in% names(x), ERR_MISSING_COLUMN, col = col, name = nm)
    }
    bad_roles <- setdiff(unique(x$role), c("source", "target"))
    stop_fmt_if(
      length(bad_roles) > 0,
      ERR_INVALID_ROLE,
      name = nm,
      values = fmt_list(bad_roles)
    )
    for (r in c("source", "target")) {
      stop_fmt_if(!any(x$role == r), ERR_EMPTY_ROLE, name = nm, role = r)
    }
  }
  
  geo_role <- geography$role
  geo_id <- as.character(geography$id)
  dem_role <- demography$role
  dem_id <- as.character(demography$id)
  
  # geography should have one row per id within each role (the demography
  # has one row per id and age group, so its ids repeat by design)
  for (r in c("source", "target")) {
    ids <- geo_id[geo_role == r]
    label <- paste("geography", r, "rows")
    stop_fmt_if(anyNA(ids), ERR_MISSING_ID, name = label)
    stop_fmt_if(anyDuplicated(ids) > 0, ERR_DUPLICATE_ID, name = label)
  }
  
  # sources should be points and targets should be polygons
  geom_types <- as.character(sf::st_geometry_type(geography))
  expected_types <- list(
    source = "POINT",
    target = c("POLYGON", "MULTIPOLYGON")
  )
  for (r in names(expected_types)) {
    found <- unique(geom_types[geo_role == r])
    stop_fmt_if(
      !all(found %in% expected_types[[r]]),
      ERR_GEOMETRY_TYPE,
      role = r,
      expected = paste(expected_types[[r]], collapse = " or "),
      found = fmt_list(found)
    )
  }
  
  # number of sources (and targets) in geography must match demography, and
  # they must be the same IDs 
  for (r in c("source", "target")) {
    g <- unique(geo_id[geo_role == r])
    d <- unique(stats::na.omit(dem_id[dem_role == r]))
    only_geo <- setdiff(g, d)
    only_dem <- setdiff(d, g)
    detail <- c(
      if (length(only_geo) > 0) paste("only in geography:", fmt_list(only_geo)),
      if (length(only_dem) > 0) paste("only in demography:", fmt_list(only_dem))
    )
    stop_fmt_if(
      length(detail) > 0,
      ERR_ID_MISMATCH,
      role = r,
      n_geo = length(g),
      n_dem = length(d),
      detail = paste(detail, collapse = "; ")
    )
  }
  
  structure(
    list(geography = geography, demography = demography),
    class = "imumap_geodemo"
  )
}

#' @title Split a Canonicalized Geodemo into Solver Inputs
#'
#' @description Unpacks an `imumap_geodemo` into separate source and target
#'   layers and per-ID population vectors. Relies on the invariants that
#'   [canonicalize_geodemo()] guarantees and does not re-validate.
#'
#'   Each layer keeps `id`, the geometry, and the attribute columns that have
#'   at least one non-missing value for that role, so columns that
#'   [canonicalize_geography()] filled with `NA` for the other role drop out.
#'   Populations sum over the age groups present in the source data: source
#'   `count` per source ID and target `population` per target ID.
#'
#' @param geodemo an `imumap_geodemo` object from [canonicalize_geodemo()].
#'
#' @return a list with elements:
#'   - `source`: an `sf` object of source rows, in geography order.
#'   - `target`: an `sf` object of target rows, in geography order.
#'   - `source_count`: a named numeric vector of source counts, aligned to
#'     `source$id`.
#'   - `target_population`: a named numeric vector of target populations,
#'     aligned to `target$id` (`0` for targets without a matching row).
#'
#' @keywords internal
#' @noRd
#' @autoglobal
split_geodemo <- function(geodemo) {
  geo <- geodemo$geography
  dem <- geodemo$demography

  layer <- function(r) {
    x <- geo[geo$role == r, ]
    class(x) <- setdiff(class(x), "imumap_spatial")
    attrs <- sf::st_drop_geometry(x)
    has_values <- vapply(attrs, function(col) !all(is.na(col)), logical(1))
    keep <- setdiff(union("id", names(attrs)[has_values]), "role")
    x <- x[, keep]
    row.names(x) <- NULL
    x
  }
  src <- layer("source")
  tgt <- layer("target")

  src_ages <- unique(dem[role == "source", age_group])
  src_count <- dem[role == "source", .(n = sum(count, na.rm = TRUE)), by = id]
  tgt_pop <- dem[
    role == "target" & age_group %in% src_ages,
    .(n = sum(population, na.rm = TRUE)),
    by = id
  ]

  aligned <- function(totals, ids) {
    v <- stats::setNames(totals$n, totals$id)[ids]
    v[is.na(v)] <- 0
    stats::setNames(v, ids)
  }

  list(
    source = src,
    target = tgt,
    source_count = aligned(src_count, src$id),
    target_population = aligned(tgt_pop, tgt$id)
  )
}
