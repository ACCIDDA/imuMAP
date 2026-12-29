test_that("calc_iterative_weights decrements residual capacity across tiers", {
  # Both schools sit on the shared edge of c1 and c2, equidistant from both
  gd <- make_inputs(
    points_sf(
      c("pub_1", "priv_1"),
      x = c(0, 0),
      y = c(0, 0),
      school_type = c("Public", "Private"),
      district = c("d1", "none")
    ),
    squares_sf(
      c("c1", "c2"),
      cx = c(-1, 1),
      cy = c(0, 0),
      district = c("d1", "d2")
    ),
    src_pop = c(80, 60),
    tgt_pop = c(100, 100)
  )

  # Public school restricted to its own district (only c1)
  r_pub <- eligibility_rule(
    source_filter = list(school_type = "Public"),
    match_cols = "district"
  )

  t1 <- allocation_tier(
    "public",
    source_filter = list(school_type = "Public"),
    kernel_options = kernel_options("uniform")
  )
  t2 <- allocation_tier(
    "private",
    source_filter = list(school_type = "Private"),
    kernel_options = kernel_options("uniform")
  )

  res <- calc_iterative_weights(
    gd$geography,
    gd$demography,
    imumap_options(tiers = list(t1, t2), eligibility = r_pub)
  )

  expect_s3_class(res, "imumap_iterative_weights")
  expect_s3_class(res, "imumap_weights")

  # Conservation of weights: every source row sums to 1
  expect_equal(as.numeric(Matrix::rowSums(res$weights)), c(1, 1))

  # Public school allocated exclusively to c1 (80 students)
  expect_equal(as.numeric(res$weights["pub_1", "c1"]), 1)
  expect_equal(as.numeric(res$weights["pub_1", "c2"]), 0)

  # Target 1 residual capacity after Tier 1: 100 - 80 = 20.
  # Target 2 residual capacity after Tier 1: 100 - 0 = 100.
  # In Tier 2, private school (uniform distance) allocates proportionally to (20, 100):
  # weight c1 = 20 / 120 = 1/6, weight c2 = 100 / 120 = 5/6.
  expect_equal(as.numeric(res$weights["priv_1", "c1"]), 20 / 120)
  expect_equal(as.numeric(res$weights["priv_1", "c2"]), 100 / 120)

  # Final residual capacity: c1 keeps 20 less 60 x 1/6, leaving 10;
  # c2 keeps 100 less 60 x 5/6, leaving 50.
  expect_equal(unname(res$residual_capacity["c1"]), 10)
  expect_equal(unname(res$residual_capacity["c2"]), 50)
})

test_that("calc_iterative_weights supports optimal transport solver", {
  skip_if_not_installed("transport")

  gd <- make_inputs(
    points_sf(
      c("s1", "s2"),
      x = c(0, 10),
      y = c(0, 0),
      type = c("pub", "priv")
    ),
    squares_sf(c("c1", "c2"), cx = c(0, 10), cy = c(0, 0)),
    src_pop = c(50, 40),
    tgt_pop = c(100, 100)
  )

  t1 <- allocation_tier(
    "pub",
    source_filter = list(type = "pub"),
    method = "transport"
  )
  t2 <- allocation_tier(
    "priv",
    source_filter = list(type = "priv"),
    method = "transport"
  )

  res <- calc_iterative_weights(
    gd$geography,
    gd$demography,
    imumap_options(tiers = list(t1, t2))
  )

  expect_s3_class(res, "imumap_iterative_weights")
  expect_equal(as.numeric(Matrix::rowSums(res$weights)), c(1, 1))

  # Transport should map s1 to nearest c1, and s2 to nearest c2
  expect_equal(as.numeric(res$weights["s1", "c1"]), 1)
  expect_equal(as.numeric(res$weights["s2", "c2"]), 1)
})

test_that("calc_iterative_weights works with downstream allocate()", {
  gd <- make_inputs(
    points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 0), type = c("a", "b")),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0.5, 3)),
    src_pop = c(100, 100),
    tgt_pop = c(200, 200)
  )

  t1 <- allocation_tier("t1", source_filter = list(type = "a"))
  t2 <- allocation_tier("t2", source_filter = list(type = "b"))

  w <- calc_iterative_weights(
    gd$geography,
    gd$demography,
    imumap_options(tiers = list(t1, t2))
  )

  cov_data <- data.frame(
    id = c("s1", "s2"),
    population = c(100, 100),
    coverage = c(0.8, 0.9)
  )

  res_alloc <- allocate(cov_data, w)
  expect_s3_class(res_alloc, "data.table")
  expect_equal(res_alloc$id, c("c1", "c2"))
  expect_equal(sum(res_alloc$allocated_population), 200)
  # vaccinated children are conserved: 0.8 * 100 + 0.9 * 100
  expect_equal(sum(res_alloc$allocated_population * res_alloc$coverage), 170)
})

test_that("print and summary methods for iterative weights produce formatted output", {
  gd <- make_inputs(
    points_sf("s1", x = 0, y = 0, type = "a"),
    squares_sf("c1", cx = 0, cy = 0),
    src_pop = 50,
    tgt_pop = 100
  )

  t1 <- allocation_tier("tier_one", source_filter = list(type = "a"))
  w <- calc_iterative_weights(
    gd$geography,
    gd$demography,
    imumap_options(tiers = list(t1))
  )

  out_print <- capture.output(print(w))
  expect_true(any(grepl("<imumap_iterative_weights>", out_print)))
  expect_true(any(grepl("Tiers:.*tier_one", out_print)))

  sum_obj <- summary(w)
  expect_s3_class(sum_obj, "summary_imumap_iterative_weights")
  out_sum <- capture.output(print(sum_obj))
  expect_true(any(grepl("imuMAP Multi-Tier Allocation Summary", out_sum)))
  expect_true(any(grepl("tier_one", out_sum)))
})

test_that("calc_iterative_weights reports per feature for multi-part targets", {
  gd <- suppressWarnings(make_inputs(
    points_sf("s1", x = 0, y = 0),
    multipart_targets(),
    src_pop = 10,
    tgt_pop = c(100, 300)
  ))
  opts <- imumap_options(
    tiers = list(allocation_tier(
      "all",
      kernel_options = kernel_options("uniform")
    ))
  )
  res <- calc_iterative_weights(gd$geography, gd$demography, opts)

  expect_equal(res$target_ids, c("c1", "c2"))
  expect_equal(dim(res$weights), c(1, 2))
  expect_equal(as.numeric(Matrix::rowSums(res$weights)), 1)
  expect_equal(res$diagnostics$target_id, c("c1", "c2"))
  expect_equal(res$diagnostics$initial_capacity, c(100, 300))
  expect_equal(names(res$residual_capacity), c("c1", "c2"))
  expect_equal(dim(res$tier_results$all$flow), c(1, 2))
})
