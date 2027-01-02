library(testthat)
library(gridmaker)

test_that("vector_grid_backend validation works in inspire_grid", {
  # Valid backends
  expect_no_error(
    inspire_grid(
      matrix(c(0, 0, 1000, 1000), 2, 2),
      cellsize_m = 1000,
      crs = 3035,
      vector_grid_backend = "cpp"
    )
  )

  # Invalid backend throws error via match.arg
  expect_error(
    inspire_grid(
      matrix(c(0, 0, 1000, 1000), 2, 2),
      cellsize_m = 1000,
      crs = 3035,
      vector_grid_backend = "invalid_backend"
    ),
    "should be one of .cpp., .sfheaders."
  )
})

test_that("vector_grid_backend honors options while validating", {
  # Set invalid option
  withr::with_options(list(gridmaker.vector_grid_backend = "typo"), {
    expect_error(
      inspire_grid(
        matrix(c(0, 0, 1000, 1000), 2, 2),
        cellsize_m = 1000,
        crs = 3035
      ),
      "should be one of .cpp., .sfheaders."
    )
  })

  # Set valid option
  withr::with_options(list(gridmaker.vector_grid_backend = "sfheaders"), {
    skip_if_not_installed("sfheaders")
    grid <- inspire_grid(
      matrix(c(0, 0, 1000, 1000), 2, 2, byrow = TRUE),
      cellsize_m = 1000,
      crs = 3035,
      quiet = TRUE
    )
    expect_identical(nrow(grid), 1L)
  })
})

test_that("vector_grid_backend validation works in inspire_grid_from_ids", {
  ids <- c("CRS3035RES1000mN3000000E4000000")
  
  expect_no_error(
    inspire_grid_from_ids(ids, vector_grid_backend = "cpp")
  )
  
  expect_error(
    inspire_grid_from_ids(ids, vector_grid_backend = "wrong"),
    "should be one of .cpp., .sfheaders."
  )
})
