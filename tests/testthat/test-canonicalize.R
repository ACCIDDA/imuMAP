test_that("canonicalize_geography combines source and target by role", {
  src <- points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10), type = "pub")
  tgt <- squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))

  res <- canonicalize_geography(src, tgt)
  expect_s3_class(res, "imumap_spatial")
  expect_s3_class(res, "sf")
  expect_equal(res$role, c("source", "source", "target", "target"))
  expect_equal(res$id, c("s1", "s2", "c1", "c2"))
  expect_equal(res$type, c("pub", "pub", NA, NA))
})

test_that("canonicalize_geography reprojects source to match target CRS", {
  tgt <- squares_sf("c1", cx = 0, cy = 0, r = 1e5)
  src <- sf::st_transform(points_sf("s1", x = 0, y = 0), 4326)

  res <- canonicalize_geography(src, tgt)
  expect_equal(sf::st_crs(res), sf::st_crs(tgt))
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
  expect_s3_class(canonicalize_geography(src, touching), "imumap_spatial")

  overlapping <- squares_sf(c("c1", "c2"), cx = c(-0.5, 0.5), cy = c(0, 0))
  expect_error(
    canonicalize_geography(src, overlapping),
    "1 pair\\(s\\) of target polygons overlap: 'c1 & c2'"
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

test_that("canonicalize_demography combines source and target by role", {
  dem <- canonicalize_demography(
    data.frame(id = "s1", age_group = 5, population = 40, coverage = 0.9),
    data.frame(id = c("c1", "c2"), age_group = 5, population = c(100, 250))
  )

  expect_s3_class(dem, "imumap_demography")
  expect_s3_class(dem, "data.table")
  expect_equal(dem$role, c("source", "target", "target"))
  expect_equal(dem$age_group, c("5", "5", "5"))
  # A source 'population' column is renamed to 'count'
  expect_equal(dem$count, c(40, NA, NA))
  expect_equal(dem$population, c(NA, 100, 250))
})

test_that("canonicalize_demography rejects invalid columns or values", {
  tgt <- data.frame(id = "c1", age_group = 5, population = 100)

  expect_error(
    canonicalize_demography(
      data.frame(id = "s1", age_group = 5, count = 10),
      tgt
    ),
    "expected column 'coverage' in 'source_data'"
  )
  expect_error(
    canonicalize_demography(
      data.frame(id = "s1", age_group = 5, count = 10, coverage = 1.5),
      tgt
    ),
    "column 'coverage' in 'source_data' must be numeric and between 0 and 1"
  )
  expect_error(
    canonicalize_demography(
      data.frame(id = "s1", age_group = 5, count = 10, coverage = 0.9),
      data.frame(id = "c1", age_group = 5, population = -5)
    ),
    "target demographic population must be numeric and non-negative"
  )
  expect_error(
    canonicalize_demography(
      data.frame(id = "s1", age_group = 5, count = 500, coverage = 0.9),
      tgt
    ),
    "source counts exceed target population for age group\\(s\\): '5 \\(500 > 100\\)'"
  )
})

test_that("canonicalize_geodemo returns a geodemo for consistent inputs", {
  gd <- make_geodemo(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )

  expect_s3_class(gd, "imumap_geodemo")
  expect_s3_class(gd$geography, "imumap_spatial")
  expect_s3_class(gd$demography, "imumap_demography")
})

test_that("canonicalize_geodemo errors on wrong classes or mismatched IDs", {
  geo <- canonicalize_geography(
    points_sf(c("s1", "s2"), x = c(0, 0.5), y = c(0, 0.5)),
    squares_sf("c1", cx = 0, cy = 0)
  )
  dem <- canonicalize_demography(
    data.frame(id = "s1", age_group = 5, count = 10, coverage = 0.9),
    data.frame(id = "c1", age_group = 5, population = 100)
  )

  expect_error(
    canonicalize_geodemo(list(), dem),
    "argument `geography` must be an 'imumap_spatial' object"
  )
  expect_error(
    canonicalize_geodemo(geo, data.frame()),
    "argument `demography` must be an 'imumap_demography' object"
  )
  expect_error(
    canonicalize_geodemo(geo, dem),
    "source IDs differ between geography \\(2 IDs\\) and demography \\(1 IDs\\)"
  )
})
