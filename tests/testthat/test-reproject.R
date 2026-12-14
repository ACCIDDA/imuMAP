test_that("reproject is not implemented yet", {
  expect_error(
    reproject(
      geography = list(
        source = points_sf("s1", x = 0, y = 0),
        target = squares_sf("c1", cx = 0, cy = 0)
      ),
      demography = list(
        source = data.frame(
          id = "s1",
          age_group = 5,
          count = 10,
          coverage = 0.9
        ),
        target = data.frame(id = "c1", age_group = 5, population = 100)
      )
    ),
    "`reproject\\(\\)` is not implemented yet",
    class = "imumap_error"
  )
})
