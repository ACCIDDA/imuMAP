source(
  system.file("helpers", "help_links.R", package = "imuMAP", mustWork = TRUE),
  local = TRUE
)

# `downlit` options are unset, and restored after each test
local_downlit_options <- function(env = parent.frame()) {
  withr::local_options(
    downlit.package = NULL,
    downlit.attached = NULL,
    downlit.topic_index = NULL,
    downlit.topic_path = NULL,
    .local_envir = env
  )
}

test_that("use_help_links points an installed package's topics at html/", {
  skip_if_not_installed("withr")
  local_downlit_options()
  withr::local_envvar(IN_PKGDOWN = "")
  use_help_links("stats")

  expect_equal(getOption("downlit.package"), "stats")
  expect_equal(getOption("downlit.topic_path"), "../html/")
  expect_equal(getOption("downlit.topic_index")[["median"]], "median")
})

test_that("use_help_links does nothing under pkgdown", {
  skip_if_not_installed("withr")
  local_downlit_options()
  withr::local_envvar(IN_PKGDOWN = "true")
  use_help_links("stats")

  expect_null(getOption("downlit.topic_path"))
})
