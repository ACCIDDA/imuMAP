# One source on the shared edge of two targets, equidistant from both
# centroids, so a uniform kernel splits it by target population
edge_geography <- function() {
  list(
    source = points_sf("s1", x = 0, y = 0),
    target = squares_sf(c("c1", "c2"), cx = c(-1, 1), cy = c(0, 0))
  )
}

edge_demography <- function() {
  list(
    source = data.frame(
      id = "s1",
      age_min = 5,
      age_max = 6,
      population = 100,
      coverage = 0.9
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 6,
      population = c(100, 300)
    )
  )
}

uniform <- imumap_options(kernel_options = kernel_options("uniform"))

test_that("reproject allocates counts and coverage by target population", {
  res <- reproject(edge_geography(), edge_demography(), uniform)

  expect_s3_class(res, "data.table")
  expect_named(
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
  expect_equal(res$id, c("c1", "c2"))
  expect_equal(res$age_min, c(5, 5))
  expect_equal(res$age_max, c(6, 6))
  expect_equal(res$population, c(100, 300))
  expect_equal(res$allocated_population, c(25, 75))
  expect_equal(res$coverage, c(0.9, 0.9))
  # allocation conserves the source count
  expect_equal(sum(res$allocated_population), 100)
})

test_that("reproject accepts canonical inputs and gives the same result", {
  geo <- edge_geography()
  dem <- edge_demography()
  g <- canonicalize_geography(geo$source, geo$target)
  d <- canonicalize_demography(dem$source, dem$target, g)

  expect_identical(reproject(g, d, uniform), reproject(geo, dem, uniform))
})

test_that("reproject returns one row per target and source age band", {
  dem <- list(
    source = data.frame(
      id = "s1",
      age_min = c(5, 6),
      age_max = c(6, 7),
      population = c(100, 50),
      coverage = c(0.9, 0.5)
    ),
    target = data.frame(
      id = c("c1", "c2", "c1", "c2"),
      age_min = c(5, 5, 6, 6),
      age_max = c(6, 6, 7, 7),
      population = c(100, 300, 50, 50)
    )
  )
  res <- reproject(edge_geography(), dem, uniform)

  expect_equal(nrow(res), 4)
  expect_equal(res$age_min, c(5, 5, 6, 6))
  expect_equal(res[age_min == 6]$population, c(50, 50))
  expect_equal(sum(res[age_min == 5]$allocated_population), 100)
  expect_equal(sum(res[age_min == 6]$allocated_population), 50)
  expect_equal(res[age_min == 6]$coverage, c(0.5, 0.5))
})

test_that("reproject allocates on the target bands after aligning the source", {
  # Source bands [0, 8) and [8, 18) are split at the target band [5, 10) and
  # merged into it: counts 60 * 3/8 + 40 * 2/10, coverage weighted by count
  dem <- list(
    source = data.frame(
      id = "s1",
      age_min = c(0, 8),
      age_max = c(8, 18),
      population = c(60, 40),
      coverage = c(0.9, 0.5)
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 10,
      population = c(100, 300)
    )
  )
  res <- suppressWarnings(suppressMessages(
    reproject(edge_geography(), dem, uniform)
  ))

  expect_equal(nrow(res), 2)
  expect_equal(res$age_min, c(5, 5))
  expect_equal(res$age_max, c(10, 10))
  expect_equal(res$population, c(100, 300))
  expect_equal(sum(res$allocated_population), 30.5)
  expect_equal(res$coverage, rep((22.5 * 0.9 + 8 * 0.5) / 30.5, 2))
  expect_warning(
    suppressMessages(reproject(edge_geography(), dem, uniform)),
    "splitting source age band"
  )
})

test_that("reproject weights targets by their population in each age band", {
  # Target populations are 100 and 300 in band [5, 6), and 300 and 100 in
  # band [6, 7): the all-band totals are equal, but each band splits its
  # source count by its own populations
  dem <- list(
    source = data.frame(
      id = "s1",
      age_min = c(5, 6),
      age_max = c(6, 7),
      population = c(100, 100),
      coverage = 0.9
    ),
    target = data.frame(
      id = c("c1", "c2", "c1", "c2"),
      age_min = c(5, 5, 6, 6),
      age_max = c(6, 6, 7, 7),
      population = c(100, 300, 300, 100)
    )
  )
  res <- reproject(edge_geography(), dem, uniform)

  expect_equal(res[age_min == 5]$allocated_population, c(25, 75))
  expect_equal(res[age_min == 6]$allocated_population, c(75, 25))
})

test_that("reproject mixes coverage from several sources by count", {
  # Each source sits at its own target's centroid; the cutoff keeps every
  # source on its own target, except s3, which sits on c2
  geo <- list(
    source = points_sf(c("s1", "s2", "s3"), x = c(0, 0, 0), y = c(0, 10, 10)),
    target = squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  )
  dem <- list(
    source = data.frame(
      id = c("s1", "s2", "s3"),
      age_min = 5,
      age_max = 6,
      population = c(100, 100, 300),
      coverage = c(0.9, 0.8, 0.4)
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 6,
      population = 1000
    )
  )
  opts <- imumap_options(
    kernel_options = kernel_options("uniform"),
    max_distance = 1
  )
  res <- reproject(geo, dem, opts)

  expect_equal(res$allocated_population, c(100, 400))
  expect_equal(res$coverage, c(0.9, (0.8 * 100 + 0.4 * 300) / 400))
})

test_that("reproject gives NA coverage to targets no source reaches", {
  geo <- list(
    source = points_sf("s1", x = 0, y = 0),
    target = squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  )
  dem <- list(
    source = data.frame(
      id = "s1",
      age_min = 5,
      age_max = 6,
      population = 100,
      coverage = 0.9
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 6,
      population = 100
    )
  )
  opts <- imumap_options(
    kernel_options = kernel_options("uniform"),
    max_distance = 1
  )
  res <- reproject(geo, dem, opts)

  expect_equal(res$allocated_population, c(100, 0))
  expect_equal(res$coverage, c(0.9, NA))
})

test_that("reproject allocates tier by tier when options sets tiers", {
  geo <- list(
    source = points_sf(
      c("pub", "priv"),
      x = c(-1, 1),
      y = c(0, 0),
      school_type = c("Public", "Private")
    ),
    target = squares_sf(c("c1", "c2"), cx = c(-1, 1), cy = c(0, 0))
  )
  dem <- list(
    source = data.frame(
      id = c("pub", "priv"),
      age_min = 5,
      age_max = 6,
      population = c(100, 50),
      coverage = c(0.9, 0.6)
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 6,
      population = 200
    )
  )
  opts <- imumap_options(
    tiers = list(
      allocation_tier("public", source_filter = list(school_type = "Public")),
      allocation_tier("private", source_filter = list(school_type = "Private"))
    )
  )
  res <- reproject(geo, dem, opts)

  expect_named(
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
  expect_equal(sum(res$allocated_population), 150)
  expect_true(all(res$coverage >= 0.6 & res$coverage <= 0.9))
})

test_that("reproject rechecks an imumap_demography against the geography", {
  geo <- edge_geography()
  dem <- edge_demography()
  g <- canonicalize_geography(geo$source, geo$target)
  d <- canonicalize_demography(dem$source, dem$target, g)

  # extra target IDs are dropped with the canonicalize_demography() message
  g_small <- canonicalize_geography(geo$source, geo$target[1, ])
  expect_message(
    res <- reproject(g_small, d, uniform),
    "dropping rows for 1 ID\\(s\\) in 'target' that are not in the geography: 'c2'",
    class = "imumap_message"
  )
  expect_equal(res$id, "c1")
  expect_equal(res$allocated_population, 100)

  # geography IDs without demographic rows error
  d_small <- canonicalize_demography(
    dem$source,
    dem$target[1, ],
    canonicalize_geography(geo$source, geo$target[1, ])
  )
  expect_error(
    reproject(g, d_small, uniform),
    "'c2'",
    class = "imumap_error"
  )
})

test_that("reproject validates its arguments", {
  geo <- edge_geography()
  dem <- edge_demography()

  expect_error(
    reproject(geo$source, dem, uniform),
    "argument `geography` must be an 'imumap_geography' object",
    class = "imumap_error"
  )
  expect_error(
    reproject(geo, dem$source, uniform),
    "argument `demography` must be an 'imumap_demography' object",
    class = "imumap_error"
  )
  expect_error(
    reproject(geo, dem, list()),
    "argument `options` must be an 'imumap_options' object",
    class = "imumap_error"
  )
})

test_that("canonicalize_demography requires a population column", {
  dem <- edge_demography()
  names(dem$source)[names(dem$source) == "population"] <- "count"

  expect_error(
    canonicalize_demography(dem$source, dem$target, edge_geography()),
    "expected column 'population' in 'source'",
    class = "imumap_error"
  )
})

test_that("reproject keeps the target's ID type and other columns", {
  geo <- edge_geography()
  geo$target$id <- c(7L, 8L)
  dem <- edge_demography()
  dem$target$id <- c(8L, 7L)
  dem$target$label <- c("eight", "seven")

  res <- reproject(geo, dem, uniform)

  expect_identical(res$id, c(7L, 8L))
  expect_equal(res$label, c("seven", "eight"))
  expect_equal(res$population, c(300, 100))
})

test_that("reproject ignores an allocated_population column in the target", {
  dem <- edge_demography()
  dem$target$allocated_population <- 1

  expect_warning(
    res <- reproject(edge_geography(), dem, uniform),
    "column 'allocated_population' found in 'target'",
    class = "imumap_warning"
  )
  expect_equal(res$allocated_population, c(25, 75))
})

test_that("canonicalize_demography and reproject reject missing source coverage", {
  dem <- edge_demography()
  dem$source$coverage <- NA_real_

  expect_error(
    suppressWarnings(
      canonicalize_demography(dem$source, dem$target, edge_geography())
    ),
    "column 'coverage' in 'source' must not have missing values.*'s1'",
    class = "imumap_error"
  )
  expect_error(
    suppressWarnings(reproject(edge_geography(), dem, uniform)),
    "must not have missing values",
    class = "imumap_error"
  )
})
