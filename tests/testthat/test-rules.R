# two sources, each at one of two targets' centroids, 2 apart
pair_geography <- function() {
  list(
    source = points_sf(
      c("s1", "s2"),
      x = c(-1, 1),
      y = c(0, 0),
      kind = c("public", "private"),
      county = c("a", "b")
    ),
    target = squares_sf(
      c("c1", "c2"),
      cx = c(-1, 1),
      cy = c(0, 0),
      cnty = c("a", "b")
    )
  )
}

pair_demography <- function(source = c(40, 60), target = c(100, 100)) {
  list(
    source = data.frame(
      id = c("s1", "s2"),
      age_min = 5,
      age_max = 6,
      population = source,
      coverage = c(0.9, 0.5)
    ),
    target = data.frame(
      id = c("c1", "c2"),
      age_min = 5,
      age_max = 6,
      population = target
    )
  )
}

run <- function(..., geo = pair_geography(), dem = pair_demography()) {
  reproject(geo, dem, allocation_rules(...))
}

test_that("a filter may name one source and one target", {
  res <- run(
    rule(source.id == "s1" & target.id == "c2"),
    rule(source.id == "s2")
  )
  first <- res$flows[source_id == "s1"]

  expect_equal(first$target_id, "c2")
  expect_equal(first$rule, 1)
  expect_equal(first$allocated_population, 40)
  expect_equal(first$distance, 2)
})

test_that("a filter may compare source and target columns and use variables", {
  res <- run(rule(source.county == target.cnty, uniform()))
  expect_equal(res$estimate$allocated_population, c(40, 60))

  wanted <- "c1"
  res <- run(rule(target.id %in% wanted, uniform()))
  expect_equal(res$estimate$allocated_population, c(100, 0))
})

test_that("flows conserve each source's population and explain the targets", {
  res <- run(rule(kernel = uniform()))

  expect_s3_class(res, "imumap_allocation")
  expect_equal(
    res$flows[, sum(allocated_population), by = source_id]$V1,
    c(40, 60)
  )
  expect_equal(res$estimate$allocated_population, c(50, 50))
  expect_equal(res$estimate$coverage, rep((40 * 0.9 + 60 * 0.5) / 100, 2))
  expect_output(print(res), "<imumap_allocation>")
})

test_that("results do not depend on the order of locations", {
  geo <- pair_geography()
  dem <- pair_demography()
  flipped <- run(
    rule(),
    geo = list(source = geo$source[2:1, ], target = geo$target[2:1, ]),
    dem = list(source = dem$source[2:1, ], target = dem$target[2:1, ])
  )
  res <- run(rule())

  expect_equal(
    flipped$estimate[order(id)]$allocated_population,
    res$estimate[order(id)]$allocated_population
  )
})

test_that("earlier rules take room that later rules then lack", {
  # s2 fills 60 of c1, so s1 splits 40 by gravity's weight times what is left
  res <- run(
    rule(source.id == "s2" & target.id == "c1"),
    rule(source.id == "s1", uniform())
  )
  s1 <- res$flows[source_id == "s1"]

  expect_equal(s1$allocated_population, 40 * c(40, 100) / 140)
})

test_that("asking more of a target than its room is an error with the flows", {
  err <- expect_error(
    run(
      rule(source.id == "s1" & target.id == "c1"),
      rule(source.id == "s2" & target.id == "c1"),
      dem = pair_demography(target = c(70, 100))
    ),
    "rule 2 oversubscribes 1 target.*c1 \\(requested 60, room 30\\)",
    class = "imumap_oversubscription_error"
  )
  expect_equal(err$fields$flows$allocated_population, 40)
  expect_equal(err$fields$oversubscribed$target_id, "c1")
})

test_that("population left after all rules is an error with the flows", {
  err <- expect_error(
    run(
      rule(source.id == "s1" & target.id == "c1"),
      rule(source.id == "s2" & target.id == "c1"),
      dem = pair_demography(source = c(40, 30), target = c(40, 100))
    ),
    "left over after all rules: 's2 \\[5, 6\\): 30'",
    class = "imumap_unallocated_error"
  )
  expect_equal(err$fields$flows$source_id, "s1")
  expect_equal(err$fields$unallocated$population, 30)
})

test_that("a source that no rule covers is an error", {
  expect_error(
    run(rule(source.id == "s1")),
    "1 source location\\(s\\) match no rule in age band \\[5, 6\\): 's2'",
    class = "imumap_error"
  )
})

test_that("a rule that covers nothing is a warning", {
  expect_warning(
    run(rule(source.id == "nobody"), rule()),
    "rule\\(s\\) 1 match no source-target pairs",
    class = "imumap_warning"
  )
})

test_that("rules may filter on age, from one side only", {
  res <- run(rule(source.age_min < 10, uniform()), rule())
  expect_equal(unique(res$flows$rule), 1)

  expect_error(
    rule(source.age_min < 10 & target.age_max > 3),
    "not both",
    class = "imumap_error"
  )
})

test_that("filters must name columns that exist, with a prefix", {
  expect_error(
    run(rule(source.knd == "public")),
    "rule 1 uses unknown column\\(s\\): 'source.knd'",
    class = "imumap_error"
  )
  expect_error(
    run(rule(kind == "public")),
    "must prefix columns.*'kind'",
    class = "imumap_error"
  )
  expect_error(
    run(rule(target.id == nothing_here)),
    "unknown name\\(s\\): 'nothing_here'",
    class = "imumap_error"
  )
  expect_error(
    run(rule(source.id)),
    "must give TRUE or FALSE",
    class = "imumap_error"
  )
})

test_that("rule() and allocation_rules() check their arguments", {
  expect_length(allocation_rules(), 1)
  expect_output(print(allocation_rules()), "rule\\(TRUE, gravity")
  expect_output(print(rule(kernel = uniform(max_distance = 5))), "max_distance")
  expect_error(rule(uniform()), "pass it by name", class = "imumap_error")
  expect_error(rule(kernel = "gravity"), "must be made by")
  expect_error(allocation_rules(TRUE), "made by rule")
})
