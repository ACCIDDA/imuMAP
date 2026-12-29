# s1 and s2 sit at the centroids of c1 and c2, 10 units apart
two_by_two <- function() {
  make_inputs(
    points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10)),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  )
}

test_that("calc_distance_matrix measures source points to target centroids", {
  dmat <- input_distances(two_by_two())

  expect_s3_class(dmat, "imumap_dist_matrix")
  expect_equal(dim(dmat), c(2, 2))
  expect_equal(dmat$matrix["s1", "c1"], 0)
  expect_equal(dmat$matrix["s1", "c2"], 10)
  expect_equal(dmat$matrix["s2", "c1"], 10)
  expect_equal(dmat$matrix["s2", "c2"], 0)
})

test_that("calc_distance_matrix applies max_distance cutoff", {
  dmat <- input_distances(two_by_two(), max_distance = 5)
  expect_equal(dmat$matrix["s1", "c1"], 0)
  expect_true(is.infinite(dmat$matrix["s1", "c2"]))
  expect_true(is.infinite(dmat$matrix["s2", "c1"]))
})

test_that("calc_distance_matrix applies an eligibility predicate", {
  # Custom eligibility: s1 only to c1, s2 only to c2
  elig_func <- function(s, k) {
    outer(s$id, k$id, function(sid, kid) {
      (sid == "s1" & kid == "c1") | (sid == "s2" & kid == "c2")
    })
  }

  dmat <- input_distances(two_by_two(), eligibility = elig_func)
  expect_equal(dmat$matrix["s1", "c1"], 0)
  expect_true(is.infinite(dmat$matrix["s1", "c2"]))
  expect_true(is.infinite(dmat$matrix["s2", "c1"]))
  expect_equal(dmat$matrix["s2", "c2"], 0)
})

test_that("print.imumap_dist_matrix outputs informative summary", {
  dmat <- input_distances(two_by_two())

  out <- capture.output(print(dmat))
  expect_true(any(grepl("<imumap_dist_matrix>", out)))
  expect_true(any(grepl("Sources: 2", out)))
  expect_true(any(grepl("Targets: 2", out)))
})

test_that("split_inputs pairs layers with aligned populations", {
  gd <- make_inputs(
    points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10), school_type = "pub"),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10), urban = TRUE),
    src_pop = c(10, 20),
    tgt_pop = c(100, 200)
  )
  parts <- split_inputs(gd$geography, gd$demography)

  expect_identical(parts$source, gd$geography$source)
  expect_identical(parts$target, gd$geography$target)
  expect_equal(parts$source_population, c(s1 = 10, s2 = 20))
  expect_equal(parts$target_population, c(c1 = 100, c2 = 200))
})

test_that("split_inputs sums populations over all age bands", {
  geo <- canonicalize_geography(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  )
  expect_warning(
    dem <- canonicalize_demography(
      source = data.frame(
        id = "s1",
        age_min = 5,
        age_max = 15,
        population = 10,
        coverage = 0.9
      ),
      target = data.frame(
        id = c("c1", "c1", "c2", "c2"),
        age_min = c(5, 10, 5, 10),
        age_max = c(10, 15, 10, 15),
        population = c(100, 5, 200, 7)
      ),
      geography = geo
    ),
    "splitting source age band\\(s\\)"
  )
  parts <- split_inputs(geo, dem)

  expect_equal(parts$source_population, c(s1 = 10))
  expect_equal(parts$target_population, c(c1 = 105, c2 = 207))
})

test_that("internal steps key numeric IDs by name, not position", {
  # Target IDs 20 and 10: positional lookup would swap or drop them
  gd <- make_inputs(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c(20, 10), cx = c(-1, 1), cy = c(0, 0)),
    tgt_pop = c(100, 300)
  )
  parts <- split_inputs(gd$geography, gd$demography)
  expect_equal(parts$target_population, c("20" = 100, "10" = 300))

  w <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(kernel_options = kernel_options("uniform"))
  )
  expect_equal(w$target_ids, c("20", "10"))
  expect_equal(as.numeric(w$weights["s1", "10"]), 0.75)
})

test_that("split_inputs allocates to each polygon part, dividing by area", {
  gd <- suppressWarnings(make_inputs(
    points_sf("s1", x = 0, y = 0),
    multipart_targets(),
    tgt_pop = c(100, 300)
  ))
  parts <- split_inputs(gd$geography, gd$demography)

  expect_equal(nrow(parts$target), 3)
  expect_equal(parts$part_unit, c("c1", "c1", "c2"))
  expect_equal(parts$target_units, c("c1", "c2"))
  # c1's population is divided between its parts by area (4 : 12)
  expect_equal(unname(parts$target_population), c(25, 75, 300))

  # distances are to each part's own centroid
  d <- calc_distance_matrix(parts$source, parts$target)$matrix
  expect_equal(unname(d[1, ]), c(1, sqrt(1 + 25), 1))
})

test_that("collapse_parts sums parts into features", {
  gd <- suppressWarnings(make_inputs(
    points_sf("s1", x = 0, y = 0),
    multipart_targets()
  ))
  parts <- split_inputs(gd$geography, gd$demography)

  m <- matrix(1:3, nrow = 1, dimnames = list("s1", NULL))
  expect_equal(
    collapse_parts(m, parts),
    matrix(
      c(3, 3),
      nrow = 1,
      dimnames = list("s1", c("c1", "c2"))
    )
  )
  expect_equal(collapse_parts(c(1, 2, 3), parts), c(c1 = 3, c2 = 3))
})
