test_that("allocate calculates target counts and coverage rates accurately", {
  # Each source sits at its own target's centroid, 10 units apart
  gd <- make_inputs(
    points_sf(c("s1", "s2"), x = c(0, 0), y = c(0, 10)),
    squares_sf(c("c1", "c2"), cx = c(0, 0), cy = c(0, 10)),
    src_pop = 100,
    tgt_pop = 200
  )

  # Identity weights: the cutoff leaves each source only its own target
  w <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(kernel_options = kernel_options("uniform"), max_distance = 1)
  )

  cov_data <- data.frame(
    id = c("s1", "s2"),
    population = c(100, 100),
    coverage = c(0.9, 0.8)
  )

  res <- allocate(cov_data, w)
  expect_s3_class(res, "data.table")
  expect_named(res, c("id", "allocated_population", "coverage"))
  expect_equal(res$id, c("c1", "c2"))
  expect_equal(res$allocated_population, c(100, 100))
  expect_equal(res$coverage, c(0.9, 0.8))
})

test_that("allocate handles posterior draws correctly", {
  # One source on the shared edge of two equal-population targets
  gd <- make_inputs(
    points_sf("s1", x = 0, y = 0),
    squares_sf(c("c1", "c2"), cx = c(-1, 1), cy = c(0, 0))
  )
  w <- calc_allocation_weights(
    gd$geography,
    gd$demography,
    imumap_options(kernel_options = kernel_options("uniform"))
  )

  draws_df <- data.frame(
    id = c("s1", "s1", "s1"),
    draw = c(1, 2, 3),
    coverage = c(0.8, 0.85, 0.9)
  )

  res_draws <- allocate(draws_df, w, draws_col = "draw")
  expect_equal(nrow(res_draws), 6) # 2 targets * 3 draws
  expect_true(all(c("id", "draw", "value") %in% names(res_draws)))
  expect_equal(res_draws[draw == 1]$value, c(0.4, 0.4))
})

test_that("allocate validates weight object and column names", {
  expect_error(
    allocate(data.frame(id = "s1", coverage = 0.5), list()),
    "argument `weights` must be an 'imumap_weights' object"
  )

  gd <- make_inputs(
    points_sf("s1", x = 0, y = 0),
    squares_sf("c1", cx = 0, cy = 0)
  )
  w <- calc_allocation_weights(gd$geography, gd$demography, imumap_options())
  expect_error(
    allocate(data.frame(id = "s1", coverage = 0.5), w),
    "expected column 'population' in 'coverage_data'",
    class = "imumap_error"
  )
  expect_error(
    allocate(data.frame(id = "s1", population = 10), w),
    "expected column 'coverage' in 'coverage_data'",
    class = "imumap_error"
  )
})
