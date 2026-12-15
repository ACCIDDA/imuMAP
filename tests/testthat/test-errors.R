test_that("fmt_msg formats placeholders as their spec asks", {
  many <- letters[1:8]

  # no spec: values joined with commas
  expect_equal(
    fmt_msg("n = {n}, x = {x}", n = 3, x = c("a", "b")),
    "n = 3, x = a, b"
  )

  # list: quoted, deduplicated, truncated after five
  expect_equal(fmt_msg("ids: {ids:list}", ids = "a"), "ids: 'a'")
  expect_equal(
    fmt_msg("ids: {ids:list}", ids = c(many, "a")),
    "ids: 'a', 'b', 'c', 'd', 'e' (and 3 more)"
  )

  # all: quoted and never truncated
  expect_equal(
    fmt_msg("cols: {cols:all}", cols = many),
    "cols: 'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'"
  )

  # bullets: one line per value
  expect_equal(fmt_msg("{x:bullets}", x = c("a", "b")), "* a\n* b")

  # unmatched placeholders and regex-looking values pass through
  expect_equal(fmt_msg("{missing} and {n}", n = "\\1"), "{missing} and \\1")
})

test_that("stop_fmt_if and warn_fmt_if keep raw values in `fields`", {
  err <- expect_error(
    stop_fmt_if(TRUE, "bad ids: {ids:list}", ids = c("a", "b")),
    "bad ids: 'a', 'b'",
    class = "imumap_error"
  )
  expect_equal(err$fields, list(ids = c("a", "b")))

  w <- expect_warning(
    warn_fmt_if(TRUE, "{n} problem(s)", n = 2),
    "2 problem\\(s\\)",
    class = "imumap_warning"
  )
  expect_equal(w$fields, list(n = 2))

  m <- expect_message(
    inform_fmt_if(TRUE, "dropped {ids:list}", ids = "z"),
    "dropped 'z'",
    class = "imumap_message"
  )
  expect_equal(m$fields, list(ids = "z"))

  expect_silent(stop_fmt_if(FALSE, "unused {x}", x = 1))
})

test_that("a single collected failure uses the same summary format", {
  err <- expect_error(
    canonicalize_geography(
      points_sf(c("s1", "s1"), x = c(0, 0.2), y = c(0, 0)),
      squares_sf("c1", cx = 0, cy = 0)
    ),
    "found 1 problem\\(s\\):\n\\* duplicate IDs found in 'source'"
  )
  expect_equal(err$fields$count, 1)
})

test_that("fmt_if helpers return the condition outcome invisibly", {
  expect_false(withVisible(stop_fmt_if(FALSE, "unused"))$visible)
  expect_false(stop_fmt_if(FALSE, "unused"))

  expect_false(inform_fmt_if(FALSE, "unused"))
  expect_true(suppressMessages(inform_fmt_if(TRUE, "shown")))
  expect_false(withVisible(inform_fmt_if(FALSE, "unused"))$visible)

  expect_false(warn_fmt_if(FALSE, "unused"))
  expect_true(suppressWarnings(warn_fmt_if(TRUE, "shown")))
  expect_false(withVisible(warn_fmt_if(FALSE, "unused"))$visible)
})
