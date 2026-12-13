test_that("eligibility_rule filters by source metadata and match_cols", {
  gd <- make_geodemo(
    points_sf(
      c("pub_d1", "pub_d2", "priv_all"),
      x = c(0, 0, 0),
      y = c(0, 10, 10),
      school_type = c("public", "public", "private"),
      district_id = c("d1", "d2", "d1")
    ),
    squares_sf(
      c("c_d1", "c_d2"),
      cx = c(0, 0),
      cy = c(0, 10),
      district_id = c("d1", "d2")
    )
  )

  # Public schools only reach their own district; private schools reach any
  # district within 5 units
  rule_pub <- eligibility_rule(
    source_filter = list(school_type = "public"),
    match_cols = "district_id"
  )
  rule_priv <- eligibility_rule(
    source_filter = list(school_type = "private"),
    max_distance = 5
  )

  dmat <- geodemo_distances(
    gd,
    eligibility = eligibility_rules(rule_pub, rule_priv)
  )

  # pub_d1 can only reach c_d1
  expect_equal(dmat$matrix["pub_d1", "c_d1"], 0)
  expect_true(is.infinite(dmat$matrix["pub_d1", "c_d2"]))

  # pub_d2 can only reach c_d2
  expect_true(is.infinite(dmat$matrix["pub_d2", "c_d1"]))
  expect_equal(dmat$matrix["pub_d2", "c_d2"], 0)

  # priv_all ignores districts but c_d1 is beyond its 5 unit cutoff
  expect_true(is.infinite(dmat$matrix["priv_all", "c_d1"]))
  expect_equal(dmat$matrix["priv_all", "c_d2"], 0)
})

test_that("eligibility_rule handles target_filter", {
  gd <- make_geodemo(
    points_sf("s1", x = 0, y = 0, grade = "elem"),
    squares_sf(
      c("c1", "c2"),
      cx = c(0, 0),
      cy = c(0, 3),
      urban = c(TRUE, FALSE)
    )
  )

  # Rule: only map to urban targets
  rule_urban <- eligibility_rule(target_filter = list(urban = TRUE))
  dmat <- geodemo_distances(gd, eligibility = rule_urban)

  expect_equal(dmat$matrix["s1", "c1"], 0)
  expect_true(is.infinite(dmat$matrix["s1", "c2"]))
})

test_that("eligibility_rule errors when match_cols not found in metadata", {
  gd <- make_geodemo(
    points_sf("s1", x = 0, y = 0, district_id = "d1"),
    squares_sf("c1", cx = 0, cy = 0)
  )

  expect_error(
    geodemo_distances(
      gd,
      eligibility = eligibility_rule(match_cols = "nonexistent_col")
    ),
    "expected match column 'nonexistent_col' in 'source'"
  )

  # A source-only column is not filled into the target layer
  expect_error(
    geodemo_distances(
      gd,
      eligibility = eligibility_rule(match_cols = "district_id")
    ),
    "expected match column 'district_id' in 'target'"
  )
})

test_that("print.imumap_eligibility_rule prints summary accurately", {
  r <- eligibility_rule(
    list(type = "public"),
    match_cols = "district_id",
    max_distance = 1000
  )
  out <- capture.output(print(r))
  expect_true(any(grepl("<imumap_eligibility_rule>", out)))
  expect_true(any(grepl("district_id", out)))
})
