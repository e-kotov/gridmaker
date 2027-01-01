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

# --- Failures that only show up while writing ---

box_3035 <- sf::st_bbox(
  c(xmin = 4000000, ymin = 3000000, xmax = 4010000, ymax = 3010000),
  crs = 3035
)

# Runs `code(path)`, which has to fail, and checks the folder afterwards
expect_untouched <- function(ext, code, pattern = NULL) {
  folder <- withr::local_tempdir()
  path <- file.path(folder, paste0("grid", ext))
  writeLines("precious", path)
  before <- tools::md5sum(path)
  expect_error(suppressWarnings(code(path)), pattern)
  expect_identical(tools::md5sum(path), before)
  expect_identical(list.files(folder, all.files = TRUE, no.. = TRUE), basename(path))
}

test_that("an existing file survives arguments that fail while writing", {
  expect_untouched(".csv", function(path) {
    inspire_grid(
      box_3035, 1000,
      output_type = "dataframe", dsn = path, quote = "nonsense",
      parallel = FALSE, quiet = TRUE
    )
  })
  expect_untouched(".csv", function(path) {
    inspire_grid(
      "CRS3035RES1000mN3000000E4000000",
      output_type = "dataframe", dsn = path, quote = "nonsense", quiet = TRUE
    )
  })
  expect_untouched(".gpkg", function(path) {
    inspire_grid(
      box_3035, 1000,
      dsn = path, layer = character(0), parallel = FALSE, quiet = TRUE
    )
  })
  expect_untouched(".csv", pattern = "whole numbers", function(path) {
    far <- sf::st_bbox(c(xmin = 0, ymin = 1e16, xmax = 2000, ymax = 1e16 + 2000), crs = 3035)
    inspire_grid(
      far, 1000,
      output_type = "dataframe", dsn = path, parallel = FALSE, quiet = TRUE
    )
  })
})

test_that("an existing file survives a failure halfway", {
  withr::local_options(gridmaker.tile_multiplier = 3)
  real <- write_grid_chunk
  calls <- 0
  local_mocked_bindings(write_grid_chunk = function(...) {
    calls <<- calls + 1
    if (calls == 2) stop("disk failure")
    real(...)
  })
  ids <- inspire_grid(box_3035, 30, output_type = "dataframe", quiet = TRUE, id_format = "long")
  expect_gt(nrow(ids), 1e5)
  expect_untouched(".csv", pattern = "disk failure", function(path) {
    inspire_grid(ids$GRD_ID, output_type = "dataframe", dsn = path, quiet = TRUE)
  })
  expect_equal(calls, 2)
})

test_that("an existing raster survives a failure, in sequence and in parallel", {
  area <- sf::st_as_sf(sf::st_as_sfc(box_3035))
  write_raster <- function(...) {
    function(path) {
      inspire_grid(
        area, 1000,
        output_type = "spatraster", dsn = path, clip_to_input = TRUE,
        quiet = TRUE, ...
      )
    }
  }
  fail <- function(...) stop("mask failure")
  expect_untouched(".tif", write_raster(buffer_m = NA_real_, parallel = FALSE), "buffer_m")
  testthat::with_mocked_bindings(
    expect_untouched(".tif", write_raster(parallel = FALSE), "mask failure"),
    .apply_raster_mask = fail
  )
  skip_if_not_installed("mirai")
  skip_on_cran()
  mirai::daemons(2)
  withr::defer(mirai::daemons(0))
  expect_untouched(".tif", write_raster(buffer_m = NA_real_, parallel = TRUE), "buffer_m")
  testthat::with_mocked_bindings(
    expect_untouched(".tif", write_raster(parallel = TRUE), "mask failure"),
    .apply_raster_mask = fail
  )
})

test_that("a successful write replaces the whole file", {
  for (ext in c(".gpkg", ".shp", ".geojson")) {
    folder <- withr::local_tempdir()
    path <- file.path(folder, paste0("grid", ext))
    write <- function(size) {
      suppressWarnings(inspire_grid(
        box_3035, size,
        id_format = "short", dsn = path, parallel = FALSE, quiet = TRUE
      ))
    }
    write(1000)
    files <- list.files(folder, all.files = TRUE, no.. = TRUE)
    writeLines("old", paste0(path, ".aux.xml"))
    expect_identical(write(5000), path)
    expect_identical(nrow(sf::st_read(path, quiet = TRUE)), 4L, info = ext)
    expect_identical(sf::st_layers(path)$name, "grid", info = ext)
    expect_identical(list.files(folder, all.files = TRUE, no.. = TRUE), files)
  }
  path <- withr::local_tempfile(fileext = ".tif")
  for (size in c(1000, 5000)) {
    inspire_grid(
      box_3035, size,
      output_type = "spatraster", dsn = path, parallel = FALSE, quiet = TRUE
    )
  }
  expect_equal(as.vector(terra::values(terra::rast(path))), 1:4)
})

test_that("a grid without cells does not replace an existing file", {
  # Nothing of the input is left, so every cell is clipped away
  empty <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_multipoint(rbind(c(4000000, 3000000), c(4010000, 3010000))),
    crs = 3035
  ))
  testthat::local_mocked_bindings(
    .get_clipping_target = function(...) {
      sf::st_sfc(sf::st_point(c(0, 0)), crs = 3035)
    }
  )
  expect_untouched(".csv", pattern = "no cells", function(path) {
    inspire_grid(
      empty, 1000,
      output_type = "dataframe", dsn = path, clip_to_input = TRUE,
      parallel = FALSE, quiet = TRUE
    )
  })
})
