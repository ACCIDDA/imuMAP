# One source on the shared edge of two targets, equidistant from both centroids
edge_source <- function(tgt_pop) {
  make_geodemo(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(-1, 1), cy = c(0, 0)),
    tgt_pop = tgt_pop
  )
}

test_that("calc_allocation_weights calculates normalized weights correctly", {
  w <- calc_allocation_weights(
    edge_source(tgt_pop = c(500, 500)),
    kernel_options = kernel_options("uniform")
  )

  expect_s3_class(w, "imumap_weights")
  expect_equal(as.numeric(Matrix::rowSums(w$weights)), 1)
  expect_equal(as.numeric(w$weights["s1", "c1"]), 0.5)
  expect_equal(as.numeric(w$weights["s1", "c2"]), 0.5)
})

test_that("calc_allocation_weights applies population weighting", {
  gd <- edge_source(tgt_pop = c(100, 300))

  w <- calc_allocation_weights(gd, kernel_options = kernel_options("uniform"))
  expect_equal(as.numeric(w$weights["s1", "c1"]), 0.25)
  expect_equal(as.numeric(w$weights["s1", "c2"]), 0.75)

  w_flat <- calc_allocation_weights(
    gd,
    kernel_options = kernel_options("uniform"),
    weight_by_population = FALSE
  )
  expect_equal(as.numeric(w_flat$weights["s1", "c1"]), 0.5)
  expect_equal(as.numeric(w_flat$weights["s1", "c2"]), 0.5)
})

test_that("calc_allocation_weights supports multiple kernel options", {
  # Both sources sit at c1's centroid; c2 is 3 units away
  gd <- make_geodemo(
    points_sf(c("pub_1", "priv_1"), x = c(0, 0), y = c(0, 0)),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 3))
  )
  k_opts <- list(
    pub = kernel_options("uniform"),
    priv = kernel_options("gravity", list(beta = 1))
  )

  w <- calc_allocation_weights(gd, kernel_options = k_opts)
  expect_equal(as.numeric(w$weights["pub_1", "c1"]), 0.5)
  expect_equal(as.numeric(w$weights["pub_1", "c2"]), 0.5)
  expect_gt(
    as.numeric(w$weights["priv_1", "c1"]),
    as.numeric(w$weights["priv_1", "c2"])
  )
})

test_that("calc_allocation_weights forwards max_distance and eligibility", {
  gd <- make_geodemo(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 3))
  )

  w_cut <- calc_allocation_weights(gd, max_distance = 1)
  expect_equal(as.numeric(w_cut$weights["s1", "c1"]), 1)
  expect_equal(as.numeric(w_cut$weights["s1", "c2"]), 0)

  only_c2 <- matrix(c(FALSE, TRUE), nrow = 1)
  w_elig <- calc_allocation_weights(gd, eligibility = only_c2)
  expect_equal(as.numeric(w_elig$weights["s1", "c1"]), 0)
  expect_equal(as.numeric(w_elig$weights["s1", "c2"]), 1)
})

test_that("calc_allocation_weights requires a canonicalized geodemo", {
  expect_error(
    calc_allocation_weights(list()),
    "argument `geodemo` must be an 'imumap_geodemo' object"
  )
})
