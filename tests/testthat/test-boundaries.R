# one source at the center of one target square from -1 to 1 in x and y
one_geography <- function() {
  list(
    source = points_sf("s1", x = 0, y = 0),
    target = squares_sf("c1", cx = 0, cy = 0)
  )
}

one_demography <- function(source = 10) {
  list(
    source = data.frame(
      id = "s1",
      age_min = 5,
      population = source,
      coverage = 0.9
    ),
    target = data.frame(
      id = "c1",
      age_min = 5,
      age_max = 6,
      population = 100
    )
  )
}

# a rectangle from x0 to x1, covering the target's height
strip <- function(x0, x1, ...) {
  squares_sf("z", cx = (x0 + x1) / 2, cy = 0, r = (x1 - x0) / 2, ...)
}

run_within <- function(boundary, source = 10, ...) {
  suppressMessages(reproject(
    one_geography(),
    one_demography(source),
    allocation_rules(rule(kernel = uniform(boundary = boundary, ...)))
  ))
}

test_that("a boundary cuts a target and divides its population by area", {
  # the boundary covers the left quarter of the target: room for 25
  quarter <- strip(-2.5, -0.5)

  res <- run_within(quarter, source = 25)
  expect_equal(res$estimate$allocated_population, 25)
  expect_equal(res$estimate$population, 100)
  # measured to the piece's centroid, x = -0.75
  expect_equal(res$flows$distance, 0.75)

  expect_error(
    run_within(quarter, source = 26),
    "room 25",
    class = "imumap_oversubscription_error"
  )
})

test_that("fragments under min_area_share are ignored", {
  sliver <- strip(-3, -0.99)

  expect_error(
    run_within(sliver),
    "match no rule",
    class = "imumap_error"
  )
  expect_equal(
    run_within(sliver, source = 0.4, min_area_share = 0)$flows$distance,
    0.995
  )
  # nearly the whole target counts as all of it
  res <- run_within(strip(-0.999, 3), source = 100)
  expect_equal(res$flows$distance, 0)
})

test_that("a boundary may give each source its own polygons", {
  zones <- rbind(strip(-2.5, -0.5), strip(0.5, 2.5))
  zones$source.id <- "s1"
  res <- run_within(zones, source = 50)

  expect_equal(res$estimate$allocated_population, 50)
})

test_that("a covered source must have a polygon", {
  zones <- strip(-2, 0)
  zones$source.id <- "other"

  expect_warning(
    expect_error(
      run_within(zones),
      "rule 1 covers 1 source\\(s\\) that have no polygon.*'s1'",
      class = "imumap_error"
    ),
    "not sources: 'other'"
  )
})
