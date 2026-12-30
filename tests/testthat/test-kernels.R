test_that("kernels weigh distances", {
  d <- matrix(c(0, 2, 4, 8), 2)

  expect_equal(kernel_weight(gravity(), d), 1 / pmax(d, 1)^2)
  expect_equal(kernel_weight(uniform(), d), matrix(1, 2, 2))
  expect_equal(kernel_weight(exponential(0.5), d), exp(-0.5 * d))
  expect_output(print(exponential(0.5)), "exponential\\(decay_rate = 0.5\\)")
})

test_that("kernels check their arguments", {
  expect_error(gravity(beta = -1), "`beta` must be a positive number")
  expect_error(exponential("a"), "`decay_rate`")
  expect_error(uniform(max_distance = -1), "`max_distance`")
  expect_error(uniform(min_area_share = 0.9), "`min_area_share`")
  expect_error(uniform(boundary = 1), "`boundary` must be")
  expect_error(
    uniform(boundary = squares_sf(c("a", "b"), cx = c(0, 5), cy = c(0, 0))),
    "2 polygons and no 'source.id'",
    class = "imumap_error"
  )
})
