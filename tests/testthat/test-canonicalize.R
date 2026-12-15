test_that("canonicalize_geography returns source and target layers", {
  src <- points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10), type = "pub")
  tgt <- squares_sf(c(1, 2), cx = c(0, 0), cy = c(0, 10), urban = TRUE)

  res <- canonicalize_geography(src, tgt)
  expect_s3_class(res, "imumap_geography")
  expect_named(res, c("source", "target"))
  expect_s3_class(res$source, "sf")
  expect_s3_class(res$target, "sf")
  expect_equal(res$source$id, c("s1", "s2"))
  expect_equal(res$source$type, c("pub", "pub"))
  # IDs keep their type, and each layer keeps only its own columns
  expect_equal(res$target$id, c(1, 2))
  expect_false("type" %in% names(res$target))

  out <- capture.output(print(res))
  expect_true(any(grepl("<imumap_geography>", out)))
  expect_true(any(grepl("^Source:", out)))
  expect_true(any(grepl("^Target:", out)))
  expect_true(any(grepl("Simple feature collection with 2 features", out)))
})

test_that("canonicalize_geography reprojects source to match target CRS", {
  tgt <- squares_sf("c1", cx = 0, cy = 0, r = 1e5)
  src <- sf::st_transform(points_sf("s1", x = 0, y = 0), 4326)

  expect_message(
    res <- canonicalize_geography(src, tgt),
    "transforming source geometries from CRS"
  )
  expect_equal(sf::st_crs(res$source), sf::st_crs(tgt))
})

test_that("canonicalize_geography is silent when CRS already match", {
  tgt <- squares_sf("c1", cx = 0, cy = 0, r = 1e5)
  src <- points_sf("s1", x = 0, y = 0)
  expect_no_message(canonicalize_geography(src, tgt))
})

test_that("canonicalize_geography errors on missing sf class or columns", {
  tgt <- squares_sf("c1", cx = 0, cy = 0)
  src_no_id <- points_sf("s1", x = 0, y = 0)
  names(src_no_id)[names(src_no_id) == "id"] <- "name"

  expect_error(
    canonicalize_geography(data.frame(id = "s1"), tgt),
    "argument `source` must be an 'sf' object"
  )
  expect_error(
    canonicalize_geography(src_no_id, tgt),
    "expected column 'id' in 'source'"
  )
})

test_that("canonicalize_geography errors on duplicate IDs", {
  tgt <- squares_sf("c1", cx = 0, cy = 0)
  src_dup <- points_sf(c("s1", "s1"), x = c(0, 0.5), y = c(0, 0.5))

  expect_error(
    canonicalize_geography(src_dup, tgt),
    "duplicate IDs found in 'source'"
  )
})

test_that("canonicalize_geography errors on overlapping targets", {
  src <- points_sf("s1", x = 0, y = 0)

  # Adjacent squares share an edge without overlapping
  touching <- squares_sf(c("c1", "c2"), cx = c(-1, 1), cy = c(0, 0))
  expect_s3_class(canonicalize_geography(src, touching), "imumap_geography")

  overlapping <- squares_sf(c("c1", "c2"), cx = c(-0.5, 0.5), cy = c(0, 0))
  expect_error(
    canonicalize_geography(src, overlapping),
    "1 pair\\(s\\) of target polygons overlap: 'c1 & c2'"
  )
})

test_that("canonicalize_geography accepts non-overlapping multipolygon targets", {
  src <- points_sf("s1", x = 0, y = 0)
  tgt <- multisquares_sf(
    c("c1", "c2"),
    list(list(c(0, 0), c(10, 0)), list(c(20, 0), c(30, 0)))
  )
  expect_warning(
    geo <- canonicalize_geography(src, tgt),
    "2 target feature\\(s\\) have more than one polygon part: 'c1', 'c2'"
  )
  expect_s3_class(geo, "imumap_geography")
})

test_that("canonicalize_geography errors on overlap between multipolygons", {
  src <- points_sf("s1", x = 0, y = 0)
  tgt <- multisquares_sf(
    c("c1", "c2"),
    list(list(c(0, 0), c(10, 0)), list(c(0.5, 0), c(20, 0)))
  )
  expect_error(
    canonicalize_geography(src, tgt),
    "1 pair\\(s\\) of target polygons overlap: 'c1 & c2'"
  )
})

test_that("canonicalize_geography errors on overlapping parts of one multipolygon", {
  src <- points_sf("s1", x = 0, y = 0)
  tgt <- multisquares_sf("c1", list(list(c(0, 0), c(0.5, 0))))
  expect_error(
    canonicalize_geography(src, tgt),
    "invalid \\(e.g. self-intersecting\\) geometries.*'c1'"
  )
})

test_that("canonicalize_geography errors on sources outside all targets", {
  src <- points_sf(c("s1", "s2"), x = c(0, 5), y = c(0, 5))
  tgt <- squares_sf("c1", cx = 0, cy = 0)

  expect_error(
    canonicalize_geography(src, tgt),
    "1 source location\\(s\\) fall outside all target polygons: 's2'"
  )
})

test_that("canonicalize_geography reports every per-layer failure together", {
  bad_src <- points_sf(c("s1", "s1", NA), x = c(0, 0.2, 0.4), y = c(0, 0, 0))
  bad_tgt <- sf::st_set_crs(squares_sf("c1", cx = 0, cy = 0), NA)

  err <- expect_error(
    canonicalize_geography(bad_src, bad_tgt),
    "`canonicalize_geography\\(\\)` found 3 problem\\(s\\)",
    class = "imumap_error"
  )
  expect_equal(
    err$fields$failures,
    c(
      "missing (NA) IDs found in 'source'",
      "duplicate IDs found in 'source'",
      "spatial layer 'target' must have a valid CRS"
    )
  )

  # Non-sf inputs are reported for both layers at once
  err <- expect_error(
    canonicalize_geography(data.frame(id = "s1"), data.frame(id = "c1"))
  )
  expect_equal(
    err$fields$failures,
    c(
      "argument `source` must be an 'sf' object",
      "argument `target` must be an 'sf' object"
    )
  )
})

test_that("canonicalize_geography checks rows, ID types, and empty geometries", {
  tgt <- squares_sf("c1", cx = 0, cy = 0)

  expect_error(
    canonicalize_geography(points_sf("s1", x = 0, y = 0)[0, ], tgt),
    "spatial layer 'source' has no rows"
  )

  list_id <- points_sf("s1", x = 0, y = 0)
  list_id$id <- list("s1")
  expect_error(
    canonicalize_geography(list_id, tgt),
    "column 'id' in 'source' must be an atomic vector of a single type; found: list"
  )

  empty_geom <- sf::st_sf(
    id = "s1",
    geometry = sf::st_sfc(sf::st_point(), crs = 3857)
  )
  expect_error(
    canonicalize_geography(empty_geom, tgt),
    "spatial layer 'source' contains empty or NA geometries"
  )
})

test_that("canonicalize_geography rejects mixed and self-intersecting geometry", {
  src <- points_sf("s1", x = 0, y = 0)

  mixed <- rbind(
    squares_sf("c1", cx = 0, cy = 0),
    points_sf("c2", x = 5, y = 5)
  )
  expect_error(
    canonicalize_geography(src, mixed),
    "spatial layer 'target' mixes geometry kinds; use only points or only polygons"
  )

  # A bowtie ring crosses itself
  bowtie <- sf::st_sf(
    id = "c1",
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(-1, -1),
        c(1, 1),
        c(1, -1),
        c(-1, 1),
        c(-1, -1)
      ))),
      crs = 3857
    )
  )
  expect_error(
    canonicalize_geography(src, bowtie),
    "spatial layer 'target' contains invalid \\(e.g. self-intersecting\\) geometries"
  )
})

test_that("canonicalize_geography reports overlap and enclosure failures together", {
  src <- points_sf(c("s1", "s2"), x = c(0, 9), y = c(0, 9))
  overlapping <- squares_sf(c("c1", "c2"), cx = c(-0.5, 0.5), cy = c(0, 0))

  err <- expect_error(canonicalize_geography(src, overlapping))
  expect_equal(
    err$fields$failures,
    c(
      "1 pair(s) of target polygons overlap: 'c1 & c2'",
      "1 source location(s) fall outside all target polygons: 's2'"
    )
  )
})

one_to_two <- function() {
  canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  )
}

test_that("canonicalize_geography errors on wrong geometry types", {
  expect_error(
    canonicalize_geography(
      squares_sf("s1", cx = 0, cy = 0),
      squares_sf("c1", cx = 0, cy = 0, r = 5)
    ),
    "source geometries must be POINT; found: 'POLYGON'"
  )
  expect_error(
    canonicalize_geography(
      points_sf("s1", x = 0, y = 0),
      points_sf("c1", x = 0, y = 0)
    ),
    "target geometries must be POLYGON or MULTIPOLYGON; found: 'POINT'"
  )
})

test_that("canonicalize_demography returns checked source and target tables", {
  geo <- one_to_two()
  dem <- canonicalize_demography(
    source = data.frame(
      id = "s1",
      age_min = 5,
      age_max = 10,
      population = 40,
      coverage = 0.9
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 10,
      population = c(100, 250)
    ),
    geography = geo
  )

  expect_s3_class(dem, "imumap_demography")
  expect_named(dem, c("source", "target"))
  expect_s3_class(dem$source, "data.table")
  expect_s3_class(dem$target, "data.table")
  expect_equal(dem$source$age_min, 5)
  expect_equal(dem$source$age_max, 10)
  expect_false("age_group" %in% names(dem$source))
  # A 'population' column is renamed to 'count', in source and target
  expect_equal(dem$source$count, 40)
  expect_equal(dem$target$id, c("c1", "c2"))
  expect_equal(dem$target$count, c(100, 250))

  out <- capture.output(print(dem))
  expect_true(any(grepl("<imumap_demography>", out)))
  expect_true(any(grepl("Targets: +2", out)))
})

test_that("canonicalize_demography canonicalizes a source and target list", {
  src <- points_sf("s1", x = 0, y = 0)
  tgt <- squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  src_data <- data.frame(
    id = "s1",
    age_min = 5,
    age_max = 10,
    count = 10,
    coverage = 0.9
  )
  tgt_data <- data.frame(
    id = c("c1", "c2"),
    age_min = 5,
    age_max = 10,
    count = 100
  )

  expect_identical(
    canonicalize_demography(
      src_data,
      tgt_data,
      geography = list(source = src, target = tgt)
    ),
    canonicalize_demography(
      src_data,
      tgt_data,
      geography = canonicalize_geography(src, tgt)
    )
  )

  # A list geography is canonicalized, so its errors propagate
  expect_error(
    canonicalize_demography(
      src_data,
      tgt_data,
      geography = list(source = src, target = points_sf("c1", x = 0, y = 0))
    ),
    "target geometries must be POLYGON or MULTIPOLYGON"
  )
})

test_that("canonicalize_demography requires a geography or source/target list", {
  src_data <- data.frame(
    id = "s1",
    age_min = 5,
    age_max = 10,
    count = 10,
    coverage = 0.9
  )
  tgt_data <- data.frame(id = "c1", age_min = 5, age_max = 10, count = 100)
  expect_error(
    canonicalize_demography(
      src_data,
      tgt_data,
      geography = points_sf("s1", x = 0, y = 0)
    ),
    "argument `geography` must be an 'imumap_geography' object"
  )
  expect_error(
    canonicalize_demography(
      src_data,
      tgt_data,
      geography = list(source = points_sf("s1", x = 0, y = 0))
    ),
    "or a list with elements 'source' and 'target'"
  )
})

test_that("canonicalize_demography errors on geography IDs without rows", {
  expect_error(
    canonicalize_demography(
      source = data.frame(
        id = "s1",
        age_min = 5,
        age_max = 10,
        count = 10,
        coverage = 0.9
      ),
      target = data.frame(id = "c1", age_min = 5, age_max = 10, count = 100),
      geography = one_to_two()
    ),
    "1 geography ID\\(s\\) have no rows in 'target': 'c2'"
  )
})

test_that("canonicalize_demography drops rows for IDs outside the geography", {
  expect_message(
    dem <- canonicalize_demography(
      source = data.frame(
        id = c("s1", "s9"),
        age_min = 5,
        age_max = 10,
        count = c(10, 20),
        coverage = 0.9
      ),
      target = data.frame(
        id = c("c1", "c2"),
        age_min = 5,
        age_max = 10,
        count = 100
      ),
      geography = one_to_two()
    ),
    "dropping rows for 1 ID\\(s\\) in 'source' that are not in the geography: 's9'",
    class = "imumap_message"
  )
  expect_equal(dem$source$id, "s1")
})

test_that("canonicalize_demography rejects invalid columns or values", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )
  tgt <- data.frame(id = "c1", age_min = 5, age_max = 10, count = 100)

  expect_error(
    canonicalize_demography(
      data.frame(id = "s1", age_min = 5, age_max = 10, count = 10),
      tgt,
      geo
    ),
    "expected column 'coverage' in 'source'"
  )
  expect_error(
    canonicalize_demography(
      data.frame(
        id = "s1",
        age_min = 5,
        age_max = 10,
        count = 10,
        coverage = 1.5
      ),
      tgt,
      geo
    ),
    "column 'coverage' in 'source' must be numeric and between 0 and 1"
  )
  expect_error(
    canonicalize_demography(
      data.frame(
        id = "s1",
        age_min = 5,
        age_max = 10,
        count = 10,
        coverage = 0.9
      ),
      data.frame(id = "c1", age_min = 5, age_max = 10, count = -5),
      geo
    ),
    "column 'count' in 'target' must be numeric and non-negative"
  )
  expect_error(
    canonicalize_demography(
      data.frame(
        id = "s1",
        age_min = 5,
        age_max = 10,
        count = 500,
        coverage = 0.9
      ),
      tgt,
      geo
    ),
    "source counts exceed target counts for age band\\(s\\): '\\[5, 10\\) \\(500 > 100\\)'"
  )
})

test_that("canonicalize_demography requires ID types to match the geography", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf(1L, cx = 0, cy = 0)
  )
  src_data <- data.frame(
    id = "s1",
    age_min = 5,
    age_max = 10,
    count = 10,
    coverage = 0.9
  )

  # Integer and double IDs count as one numeric type
  dem <- canonicalize_demography(
    src_data,
    data.frame(id = 1, age_min = 5, age_max = 10, count = 100),
    geo
  )
  expect_equal(dem$target$id, 1)

  expect_error(
    canonicalize_demography(
      src_data,
      data.frame(id = "1", age_min = 5, age_max = 10, count = 100),
      geo
    ),
    "'target' has type 'character', but the geography's target IDs have type 'numeric'"
  )
})

test_that("as_geography passes canonical geography through", {
  src <- points_sf("s1", x = 0, y = 0)
  tgt <- squares_sf("c1", cx = 0, cy = 0)

  geo <- as_geography(list(source = src, target = tgt), "geography")
  expect_identical(geo, canonicalize_geography(src, tgt))
  expect_identical(as_geography(geo, "geography"), geo)
})

test_that("canonicalize_geography warns about multi-part targets only", {
  src <- points_sf("s1", x = 0, y = 0)
  single_part <- multisquares_sf("c1", list(list(c(0, 0))))
  expect_no_warning(canonicalize_geography(src, single_part))

  w <- expect_warning(
    canonicalize_geography(src, multipart_targets()),
    paste0(
      "1 target feature\\(s\\) have more than one polygon part: 'c1'.*",
      "in proportion to area.*before canonicalization"
    )
  )
  expect_equal(w$fields$ids, "c1")
})

test_that("canonicalize_geography asks for multipoint sources to be split", {
  multi <- sf::st_sf(
    id = "m1",
    geometry = sf::st_sfc(
      sf::st_multipoint(rbind(c(0, 0), c(0.5, 0.5))),
      crs = 3857
    )
  )
  err <- expect_error(
    canonicalize_geography(multi, squares_sf("c1", cx = 0, cy = 0)),
    "contains multipoint geometries: 'm1'; split each into single points"
  )
  # one actionable failure, not a second generic geometry-type failure
  expect_equal(err$fields$count, 1)
})

test_that("canonicalize_demography checks age bands", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )
  src <- function(...) data.frame(id = "s1", count = 10, coverage = 0.9, ...)
  tgt <- function(...) data.frame(id = "c1", count = 100, ...)

  # require age_min and age_max in both tables
  expect_error(
    canonicalize_demography(
      src(age_group = 5),
      tgt(age_min = 5, age_max = 10),
      geo
    ),
    "expected column 'age_min' in 'source'"
  )
  expect_error(
    canonicalize_demography(
      src(age_min = 5, age_max = 10),
      tgt(age_max = 10),
      geo
    ),
    "expected column 'age_min' in 'target'"
  )

  # negative, reversed or non-numeric bands
  for (bad in list(
    list(age_min = -1, age_max = 4),
    list(age_min = 9, age_max = 5),
    list(age_min = 5, age_max = 5),
    list(age_min = "5", age_max = "9")
  )) {
    expect_error(
      canonicalize_demography(
        do.call(src, bad),
        tgt(age_min = 5, age_max = 10),
        geo
      ),
      "columns 'age_min' and 'age_max' in 'source' must be numeric"
    )
  }

  # one row per id and age band
  dup <- data.frame(
    id = "s1",
    age_min = c(5, 5),
    age_max = 10,
    count = 10,
    coverage = 0.9
  )
  expect_error(
    canonicalize_demography(dup, tgt(age_min = 5, age_max = 10), geo),
    "duplicate id/age band combinations found in 'source'"
  )
})

test_that("canonicalize_demography leaves the caller's tables unchanged", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )
  tgt <- data.table::data.table(
    id = "c1",
    age_min = 5,
    age_max = 10,
    population = 100
  )
  dem <- canonicalize_demography(
    data.frame(
      id = "s1",
      age_min = 5,
      age_max = 10,
      count = 10,
      coverage = 0.9
    ),
    tgt,
    geo
  )

  expect_named(tgt, c("id", "age_min", "age_max", "population"))
  expect_equal(dem$target$count, 100)
})

test_that("canonicalize_demography fills a missing age_max with age_min + 1", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )
  src <- data.frame(id = "s1", age_min = 5, count = 10, coverage = 0.9)
  tgt <- data.frame(id = "c1", age_min = 5, age_max = NA, count = 100)

  # a missing column and NA values (even all-NA logical) both fill, with a message
  msgs <- list()
  dem <- withCallingHandlers(
    canonicalize_demography(src, tgt, geo),
    message = function(m) {
      msgs[[length(msgs) + 1]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  expect_equal(dem$source$age_max, 6)
  expect_equal(dem$target$age_max, 6)
  expect_length(msgs, 2)
  expect_match(
    conditionMessage(msgs[[1]]),
    "1 row\\(s\\) in 'source' have no 'age_max'; using 'age_min' \\+ 1"
  )
  expect_equal(msgs[[2]]$fields$name, "target")
  expect_equal(msgs[[2]]$fields$count, 1)

  # only the missing values fill; others keep their value
  src2 <- data.frame(
    id = "s1",
    age_min = c(5, 6),
    age_max = c(NA, 9),
    count = c(10, 4),
    coverage = 0.9
  )
  tgt2 <- data.frame(
    id = "c1",
    age_min = c(5, 6),
    age_max = c(6, 9),
    count = c(100, 50)
  )
  expect_message(
    dem2 <- canonicalize_demography(src2, tgt2, geo),
    "1 row\\(s\\) in 'source' have no 'age_max'"
  )
  expect_equal(dem2$source$age_max, c(6, 9))

  # no message when nothing is filled, and no missing-value warning for it
  expect_no_message(
    canonicalize_demography(
      data.frame(
        id = "s1",
        age_min = 5,
        age_max = 6,
        count = 10,
        coverage = 0.9
      ),
      data.frame(id = "c1", age_min = 5, age_max = 6, count = 100),
      geo
    )
  )
  expect_no_warning(suppressMessages(canonicalize_demography(src, tgt, geo)))
})

test_that("canonicalize_demography errors on a missing age_min", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )
  tgt <- data.frame(id = "c1", age_min = 5, count = 100)
  expect_error(
    suppressMessages(canonicalize_demography(
      data.frame(id = "s1", age_min = NA_real_, count = 10, coverage = 0.9),
      tgt,
      geo
    )),
    "column 'age_min' in 'source' must not have missing values"
  )
})

# Two sources inside one target, with a second, distant target; bands given as
# data frames of age_min and age_max per location
band_geo <- function() {
  canonicalize_geography(
    points_sf(c("s1", "s2"), x = c(0, 0.5), y = c(0, 0)),
    squares_sf(c("c1", "c2"), cx = c(0, 10), cy = c(0, 0))
  )
}
band_src <- function(id, age_min, age_max) {
  data.frame(
    id = id,
    age_min = age_min,
    age_max = age_max,
    count = 1,
    coverage = 0.9
  )
}
band_tgt <- function(id, age_min, age_max) {
  data.frame(id = id, age_min = age_min, age_max = age_max, count = 100)
}
even_tgt <- band_tgt(c("c1", "c2"), 5, 10)

test_that("canonicalize_demography errors on overlapping or gapped bands", {
  geo <- band_geo()
  src <- band_src(c("s1", "s1", "s2", "s2"), c(0, 3, 0, 3), c(5, 8, 5, 8))
  expect_error(
    canonicalize_demography(src, even_tgt, geo),
    "age bands overlap within location\\(s\\) in 'source': 's1', 's2'"
  )

  # a band nested inside another still overlaps it
  nested <- band_src(
    c("s1", "s1", "s1", "s2", "s2", "s2"),
    c(0, 2, 3, 0, 2, 3),
    c(10, 3, 5, 10, 3, 5)
  )
  expect_error(
    canonicalize_demography(nested, even_tgt, geo),
    "age bands overlap"
  )

  gapped <- band_src(c("s1", "s1", "s2", "s2"), c(0, 6, 0, 6), c(5, 10, 5, 10))
  err <- expect_error(
    canonicalize_demography(gapped, even_tgt, geo),
    "age bands leave gaps within location\\(s\\) in 'source': 's1', 's2'"
  )
  expect_equal(err$fields$count, 1)
})

test_that("canonicalize_demography needs one age range and breakdown per table", {
  geo <- band_geo()
  tgt <- band_tgt(c("c1", "c2"), 5, 10)

  different_range <- band_src(c("s1", "s2"), 0, c(10, 12))
  expect_error(
    canonicalize_demography(different_range, tgt, geo),
    "locations in 'source' cover different age ranges: '\\[0, 10\\)', '\\[0, 12\\)'"
  )

  different_breakdown <- band_src(
    c("s1", "s1", "s2"),
    c(0, 5, 0),
    c(5, 10, 10)
  )
  expect_error(
    canonicalize_demography(different_breakdown, tgt, geo),
    "locations in 'source' use 2 different age band breakdowns"
  )

  # the target is checked the same way, and all failures come together
  bad_tgt <- band_tgt(c("c1", "c2", "c2"), c(5, 5, 7), c(10, 10, 12))
  err <- expect_error(
    canonicalize_demography(different_range, bad_tgt, geo),
    "found 5 problem"
  )
  expect_match(err$fields$failures[1], "cover different age ranges")
  expect_match(err$fields$failures[3], "age bands overlap within location")
})

test_that("canonicalize_demography needs the source to cover the target ages", {
  geo <- band_geo()
  src <- band_src(c("s1", "s2"), 5, 10)

  expect_error(
    canonicalize_demography(src, band_tgt(c("c1", "c2"), 0, 10), geo),
    "source age range \\[5, 10\\) must cover target age range \\[0, 10\\)"
  )
  expect_error(
    canonicalize_demography(src, band_tgt(c("c1", "c2"), 5, 11), geo),
    "must cover target age range \\[5, 11\\)"
  )
})

test_that("canonicalize_demography warns when source bands will be split", {
  geo <- band_geo()

  # identical bands: no warning
  expect_no_warning(
    canonicalize_demography(band_src(c("s1", "s2"), 5, 10), even_tgt, geo)
  )

  # a wider source band is split by the narrower target band
  expect_warning(
    dem <- canonicalize_demography(
      band_src(c("s1", "s2"), 0, 18),
      even_tgt,
      geo
    ),
    "no source age band equals target age band\\(s\\) '\\[5, 10\\)'"
  )
  expect_equal(dem$source$age_max, c(18, 18))

  # source and target may differ in breakdown; only unmatched target bands warn
  src <- band_src(c("s1", "s1", "s2", "s2"), c(0, 10, 0, 10), c(10, 12, 10, 12))
  tgt <- band_tgt(c("c1", "c1", "c2", "c2"), c(5, 10, 5, 10), c(10, 12, 10, 12))
  w <- expect_warning(
    canonicalize_demography(src, tgt, geo),
    "'\\[5, 10\\)'"
  )
  expect_equal(w$fields$groups, "[5, 10)")
})

test_that("canonicalize_demography drops source bands outside the target ages", {
  geo <- band_geo()
  src <- band_src(
    c("s1", "s1", "s1", "s2", "s2", "s2"),
    c(0, 5, 10, 0, 5, 10),
    c(5, 10, 18, 5, 10, 18)
  )

  # bands that end at, or start at, the target range edges are irrelevant
  msg <- expect_message(
    dem <- canonicalize_demography(src, even_tgt, geo),
    "dropping 4 source row\\(s\\) with age bands outside the target age range \\[5, 10\\)"
  )
  expect_equal(msg$fields$bands, c("[0, 5)", "[10, 18)"))
  expect_equal(dem$source$age_min, c(5, 5))
  expect_equal(dem$source$age_max, c(10, 10))
  expect_equal(dem$source$id, c("s1", "s2"))

  # a band that only partly overlaps the target range stays
  partial <- band_src(
    c("s1", "s1", "s2", "s2"),
    c(0, 8, 0, 8),
    c(8, 18, 8, 18)
  )
  expect_warning(
    dem2 <- canonicalize_demography(partial, even_tgt, geo),
    "no source age band equals"
  )
  expect_equal(nrow(dem2$source), 4)
})
