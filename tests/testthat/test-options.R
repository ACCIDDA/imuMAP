test_that("imumap_options collects validated allocation rules", {
  opts <- imumap_options()
  expect_s3_class(opts, "imumap_options")
  expect_s3_class(opts$kernel_options, "imumap_kernel_options")
  expect_null(opts$eligibility)
  expect_null(opts$tiers)
  expect_equal(opts$max_distance, Inf)
  expect_equal(opts$oversubscription, "clamp")
  expect_true(opts$sparse)

  tiered <- imumap_options(
    kernel_options = list(. = kernel_options("uniform")),
    eligibility = eligibility_rule(match_cols = "county"),
    tiers = list(allocation_tier("pub"), allocation_tier("priv")),
    max_distance = 100,
    oversubscription = "warn",
    sparse = FALSE
  )
  out <- capture.output(print(tiered))
  expect_true(any(grepl("<imumap_options>", out)))
  expect_true(any(grepl("pub -> priv", out)))
  expect_true(any(grepl("1 kernels by source ID", out)))

  out <- capture.output(print(opts))
  expect_true(any(grepl("single pass", out)))
  expect_true(any(grepl("Kernel: +gravity", out)))
})

test_that("imumap_options rejects invalid rules", {
  expect_error(
    imumap_options(kernel_options = "gravity"),
    "argument `kernel_options` must be an 'imumap_kernel_options' object"
  )
  expect_error(
    imumap_options(kernel_options = list(kernel_options("uniform"))),
    "argument `kernel_options` must be an 'imumap_kernel_options' object"
  )
  expect_error(
    imumap_options(eligibility = "county"),
    "argument `eligibility` must be an eligibility rule"
  )
  expect_error(
    imumap_options(tiers = allocation_tier("pub")),
    "argument `tiers` must be an 'imumap_allocation_tier' object"
  )
  expect_error(
    imumap_options(tiers = list(allocation_tier("pub"), "priv")),
    "argument `tiers\\[\\[2\\]\\]` must be an 'imumap_allocation_tier' object"
  )
  expect_error(
    imumap_options(max_distance = -1),
    "`max_distance` must be a single non-negative number"
  )
  expect_error(
    imumap_options(oversubscription = "drop"),
    "'arg' should be one of"
  )
  expect_error(
    imumap_options(sparse = NA),
    "`sparse` must be TRUE or FALSE"
  )
})
