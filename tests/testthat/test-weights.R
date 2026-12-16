# One source on the shared edge of two targets, equidistant from both centroids
edge_source <- function(tgt_pop) {
  make_inputs(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(-1, 1), cy = c(0, 0)),
    tgt_pop = tgt_pop
  )
}

uniform <- imumap_options(kernel_options = kernel_options("uniform"))

test_that("calc_allocation_weights calculates normalized weights correctly", {
  gd <- edge_source(tgt_pop = c(500, 500))
  w <- calc_allocation_weights(gd$geography, gd$demography, uniform)

  expect_s3_class(w, "imumap_weights")
  expect_equal(as.numeric(Matrix::rowSums(w$weights)), 1)
  expect_equal(as.numeric(w$weights["s1", "c1"]), 0.5)
  expect_equal(as.numeric(w$weights["s1", "c2"]), 0.5)
})

test_that("calc_allocation_weights applies population weighting", {
  gd <- edge_source(tgt_pop = c(100, 300))
  w <- calc_allocation_weights(gd$geography, gd$demography, uniform)
  expect_equal(as.numeric(w$weights["s1", "c1"]), 0.25)
  expect_equal(as.numeric(w$weights["s1", "c2"]), 0.75)
})

test_that("calc_allocation_weights supports multiple kernel options", {
  # Both sources sit at c1's centroid; c2 is 3 units away
  gd <- make_inputs(
    points_sf(c("pub_1", "priv_1"), x = c(0, 0), y = c(0, 0)),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 3))
  )
  k_opts <- list(
    pub = kernel_options("uniform"),
    priv = kernel_options("gravity", list(beta = 1))
  )

  w <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(kernel_options = k_opts)
  )
  expect_equal(as.numeric(w$weights["pub_1", "c1"]), 0.5)
  expect_equal(as.numeric(w$weights["pub_1", "c2"]), 0.5)
  expect_gt(
    as.numeric(w$weights["priv_1", "c1"]),
    as.numeric(w$weights["priv_1", "c2"])
  )
})

test_that("calc_allocation_weights applies option max_distance and eligibility", {
  gd <- make_inputs(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 3))
  )

  w_cut <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(max_distance = 1)
  )
  expect_equal(as.numeric(w_cut$weights["s1", "c1"]), 1)
  expect_equal(as.numeric(w_cut$weights["s1", "c2"]), 0)

  only_c2 <- matrix(c(FALSE, TRUE), nrow = 1)
  w_elig <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(eligibility = only_c2)
  )
  expect_equal(as.numeric(w_elig$weights["s1", "c1"]), 0)
  expect_equal(as.numeric(w_elig$weights["s1", "c2"]), 1)

  w_dense <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(sparse = FALSE)
  )
  expect_true(is.matrix(w_dense$weights))
})

test_that("weights for a multi-part target sum the weights of its parts", {
  gravity <- imumap_options(
    kernel_options = kernel_options("gravity", list(beta = 1))
  )
  src <- points_sf("s1", x = 0, y = 0)

  multi <- suppressWarnings(make_inputs(
    src,
    multipart_targets(),
    tgt_pop = c(100, 300)
  ))
  w_multi <- calc_allocation_weights(multi$geography, multi$demography, gravity)

  # The same layout with each part as its own feature, sharing the
  # population by area (4 : 12)
  split <- make_inputs(
    src,
    rbind(
      squares_sf("c1a", cx = -1, cy = 0),
      squares_sf("c1b", cx = -1, cy = 5, r = sqrt(3)),
      squares_sf("c2", cx = 1, cy = 0)
    ),
    tgt_pop = c(25, 75, 300)
  )
  w_split <- calc_allocation_weights(split$geography, split$demography, gravity)

  expect_equal(w_multi$target_ids, c("c1", "c2"))
  expect_equal(as.numeric(Matrix::rowSums(w_multi$weights)), 1)
  expect_equal(
    as.numeric(w_multi$weights["s1", "c1"]),
    as.numeric(w_split$weights["s1", "c1a"] + w_split$weights["s1", "c1b"])
  )
  expect_equal(
    as.numeric(w_multi$weights["s1", "c2"]),
    as.numeric(w_split$weights["s1", "c2"])
  )
})

test_that("a logical eligibility matrix applies to every part of a feature", {
  gd <- suppressWarnings(make_inputs(
    points_sf("s1", x = 0, y = 0),
    multipart_targets()
  ))
  opts <- imumap_options(
    kernel_options = kernel_options("uniform"),
    eligibility = matrix(c(FALSE, TRUE), nrow = 1)
  )
  w <- calc_allocation_weights(gd$geography, gd$demography, opts)

  expect_equal(as.numeric(w$weights["s1", "c1"]), 0)
  expect_equal(as.numeric(w$weights["s1", "c2"]), 1)
})

test_that("calc_allocation_weights reuses distances across populations", {
  a <- edge_source(tgt_pop = c(100, 300))
  b <- edge_source(tgt_pop = c(300, 100))

  # distances come from the geometry alone, so one matrix serves both
  base <- split_geography(a$geography)
  dist <- calc_part_distances(base, uniform)
  wa <- calc_allocation_weights(
    a$geography,
    a$demography,
    uniform,
    set_populations(base, a$demography),
    dist
  )
  wb <- calc_allocation_weights(
    b$geography,
    b$demography,
    uniform,
    set_populations(base, b$demography),
    dist
  )

  expect_equal(
    wa$weights,
    calc_allocation_weights(a$geography, a$demography, uniform)$weights
  )
  expect_equal(
    wb$weights,
    calc_allocation_weights(b$geography, b$demography, uniform)$weights
  )
  expect_equal(unname(wa$weights[1, ]), c(0.25, 0.75))
  expect_equal(unname(wb$weights[1, ]), c(0.75, 0.25))
})
