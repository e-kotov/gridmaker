# A mistake in the arguments must never cost the user an existing output file.

no_epsg <- "+proj=laea +lat_0=48 +lon_0=9 +x_0=0 +y_0=0 +ellps=GRS80 +units=m"

expect_file_survives <- function(..., pattern) {
  path <- withr::local_tempfile(fileext = ".csv")
  writeBin(charToRaw("precious,data\n1,2\n"), path)
  before <- tools::md5sum(path)
  expect_error(
    inspire_grid(..., output_type = "dataframe", dsn = path, quiet = TRUE),
    pattern
  )
  expect_identical(tools::md5sum(path), before)
}

test_that("an existing file survives a CRS that cannot have long IDs", {
  box <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = 3000, ymax = 3000),
    crs = no_epsg
  )
  expect_file_survives(box, cellsize_m = 1000, parallel = FALSE, pattern = "EPSG")
})

test_that("an existing file survives a longitude/latitude CRS", {
  box <- sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1, ymax = 1), crs = 4326)
  expect_file_survives(box, cellsize_m = 1000, parallel = FALSE, pattern = "projected")
})

test_that("an existing file survives a CRS error with parallel workers", {
  skip_if_not_installed("mirai")
  skip_on_cran()
  mirai::daemons(2)
  withr::defer(mirai::daemons(0))
  box <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = 3000, ymax = 3000),
    crs = no_epsg
  )
  expect_file_survives(box, cellsize_m = 1000, parallel = TRUE, pattern = "EPSG")
})

test_that("an existing file survives IDs that have no short form", {
  ids <- c("CRS3035RES1000mN2684000E4334000", "CRS3035RES1000mN2684500E4334000")
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines("precious", path)
  expect_error(
    inspire_grid(
      ids,
      id_format = "short",
      output_type = "dataframe",
      dsn = path,
      quiet = TRUE
    ),
    "cannot be written as a short ID"
  )
  expect_identical(readLines(path), "precious")
})

test_that("a grid without IDs works in a CRS without an EPSG code", {
  box <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = 2000, ymax = 1000),
    crs = no_epsg
  )
  grid <- inspire_grid(box, cellsize_m = 1000, id_format = "short", quiet = TRUE)
  expect_identical(grid$GRD_ID, c("1kmN0E0", "1kmN0E1"))
})
