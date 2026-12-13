# s1 and s2 sit at the centroids of c1 and c2, 10 units apart
two_by_two <- function() {
  make_geodemo(
    points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10)),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  )
}

test_that("calc_distance_matrix measures source points to target centroids", {
  dmat <- geodemo_distances(two_by_two())

  expect_s3_class(dmat, "imumap_dist_matrix")
  expect_equal(dim(dmat), c(2, 2))
  expect_equal(dmat$matrix["s1", "c1"], 0)
  expect_equal(dmat$matrix["s1", "c2"], 10)
  expect_equal(dmat$matrix["s2", "c1"], 10)
  expect_equal(dmat$matrix["s2", "c2"], 0)
})

test_that("calc_distance_matrix applies max_distance cutoff", {
  dmat <- geodemo_distances(two_by_two(), max_distance = 5)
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

  dmat <- geodemo_distances(two_by_two(), eligibility = elig_func)
  expect_equal(dmat$matrix["s1", "c1"], 0)
  expect_true(is.infinite(dmat$matrix["s1", "c2"]))
  expect_true(is.infinite(dmat$matrix["s2", "c1"]))
  expect_equal(dmat$matrix["s2", "c2"], 0)
})

test_that("print.imumap_dist_matrix outputs informative summary", {
  dmat <- geodemo_distances(two_by_two())

  out <- capture.output(print(dmat))
  expect_true(any(grepl("<imumap_dist_matrix>", out)))
  expect_true(any(grepl("Sources: 2", out)))
  expect_true(any(grepl("Targets: 2", out)))
})

test_that("split_geodemo separates roles and drops other-role columns", {
  gd <- make_geodemo(
    points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10), school_type = "pub"),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10), urban = TRUE),
    src_count = c(10, 20),
    tgt_pop = c(100, 200)
  )
  parts <- imuMAP:::split_geodemo(gd)

  expect_s3_class(parts$source, "sf")
  expect_false(inherits(parts$source, "imumap_spatial"))
  expect_equal(parts$source$id, c("s1", "s2"))
  expect_equal(parts$target$id, c("c1", "c2"))
  expect_true("school_type" %in% names(parts$source))
  expect_false("urban" %in% names(parts$source))
  expect_true("urban" %in% names(parts$target))
  expect_false("school_type" %in% names(parts$target))
  expect_false("role" %in% names(parts$target))

  expect_equal(parts$source_count, c(s1 = 10, s2 = 20))
  expect_equal(parts$target_population, c(c1 = 100, c2 = 200))
})

test_that("split_geodemo sums target population over source age groups only", {
  src <- points_sf("s1", x = 0, y = 0)
  tgt <- squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10))
  expect_warning(
    dem <- canonicalize_demography(
      data.frame(id = "s1", age_group = 5, count = 10, coverage = 0.9),
      data.frame(
        id = c("c1", "c1", "c2", "c2"),
        age_group = c(5, 10, 5, 10),
        population = c(100, 1, 200, 2)
      )
    ),
    "target age group\\(s\\) not present in source: '10'"
  )
  gd <- canonicalize_geodemo(canonicalize_geography(src, tgt), dem)
  parts <- imuMAP:::split_geodemo(gd)

  expect_equal(parts$target_population, c(c1 = 100, c2 = 200))
})
