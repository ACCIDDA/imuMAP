source(
  system.file("helpers", "help_links.R", package = "imuMAP", mustWork = TRUE),
  local = TRUE
)

test_that("add_help_links links exported and qualified function names", {
  expect_equal(
    add_help_links("Call `reproject()`."),
    "Call [`reproject()`](../html/reproject.html)."
  )
  expect_equal(
    add_help_links("`data.table::copy()` and `reproject()`"),
    paste(
      "[`data.table::copy()`](../../data.table/html/copy.html) and",
      "[`reproject()`](../html/reproject.html)"
    )
  )
})

test_that("add_help_links leaves other text unchanged", {
  same <- c(
    "`mean()` is not exported here",
    "[`reproject()`](https://example.org) is already linked",
    "`reproject(geography)` has arguments",
    "```r\n# `reproject()` in a code block\n```"
  )
  for (x in same) {
    expect_equal(add_help_links(x), x)
  }
})
