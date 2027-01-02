# A clipped grid has to contain the same cells however it is made.

# A thin diagonal band: it touches many cells without covering their centres
band <- sf::st_sf(
  geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(
      c(4000050, 3000050), c(4009950, 3008950), c(4009950, 3009150),
      c(4000050, 3000250), c(4000050, 3000050)
    ))),
    crs = 3035
  )
)

clipped <- function(type, ...) {
  inspire_grid(
    band,
    cellsize_m = 1000,
    clip_to_input = TRUE,
    output_type = type,
    id_format = "long",
    quiet = TRUE,
    ...
  )
}

# Worked out by GEOS from cells that are built here, not by the package
expected_ids <- local({
  xy <- expand.grid(x = 4000000 + 0:9 * 1000, y = 3000000 + 0:9 * 1000)
  cells <- sf::st_sfc(
    lapply(seq_len(nrow(xy)), function(i) {
      x <- xy$x[i]
      y <- xy$y[i]
      sf::st_polygon(list(cbind(
        c(x, x + 1000, x + 1000, x, x),
        c(y, y, y + 1000, y + 1000, y)
      )))
    }),
    crs = 3035
  )
  hit <- lengths(sf::st_intersects(cells, band)) > 0
  sprintf("CRS3035RES1000mN%.0fE%.0f", xy$y[hit], xy$x[hit])
})

test_that("clipping in memory keeps exactly the cells that touch the input", {
  expect_gt(length(expected_ids), 10)
  expect_lt(length(expected_ids), 100)
  for (type in c("sf_polygons", "sf_points", "dataframe")) {
    expect_identical(sort(clipped(type)$GRD_ID), sort(expected_ids), info = type)
  }
})

test_that("clipping while writing to disk keeps the same cells", {
  skip_if_not_installed("readr")
  for (type in c("sf_points", "sf_polygons", "dataframe")) {
    path <- withr::local_tempfile(
      fileext = if (type == "dataframe") ".csv" else ".gpkg"
    )
    clipped(type, dsn = path, parallel = FALSE)
    ids <- if (type == "dataframe") {
      utils::read.csv(path)$GRD_ID
    } else {
      sf::st_read(path, quiet = TRUE)$GRD_ID
    }
    expect_identical(sort(ids), sort(expected_ids), info = type)
  }
})

test_that("clipping with parallel workers keeps the same cells", {
  skip_if_not_installed("readr")
  skip_if_not_installed("mirai")
  skip_on_cran()
  mirai::daemons(2)
  withr::defer(mirai::daemons(0))
  for (type in c("sf_points", "sf_polygons", "dataframe")) {
    grid <- clipped(type, parallel = TRUE)
    expect_identical(sort(grid$GRD_ID), sort(expected_ids), info = type)
  }
  path <- withr::local_tempfile(fileext = ".csv")
  clipped("dataframe", dsn = path, parallel = TRUE)
  expect_identical(sort(utils::read.csv(path)$GRD_ID), sort(expected_ids))
})

test_that("clipping a grid without spatial input warns in every mode", {
  box <- sf::st_bbox(
    c(xmin = 4000000, ymin = 3000000, xmax = 4002000, ymax = 3002000),
    crs = 3035
  )
  expect_warning(
    grid <- inspire_grid(box, 1000, clip_to_input = TRUE, quiet = TRUE),
    "skipping clip"
  )
  expect_identical(nrow(grid), 4L)
})

test_that("rasters keep the same cells, whatever the CRS of the input", {
  # The input is longitude/latitude, the grid is not
  lonlat <- sf::st_transform(band, 4326)
  cells <- function(...) {
    inspire_grid(
      lonlat, 1000,
      crs = 3035, output_type = "spatraster", clip_to_input = TRUE,
      quiet = TRUE, ...
    )
  }
  kept <- function(raster) which(!is.na(terra::values(raster)[, 1]))
  memory <- kept(cells())
  expect_gt(length(memory), 5)
  path <- withr::local_tempfile(fileext = ".tif")
  expect_no_warning(cells(dsn = path, parallel = FALSE))
  expect_identical(kept(terra::rast(path)), memory)

  skip_if_not_installed("mirai")
  skip_on_cran()
  mirai::daemons(2)
  withr::defer(mirai::daemons(0))
  path <- withr::local_tempfile(fileext = ".tif")
  expect_no_warning(cells(dsn = path, parallel = TRUE))
  expect_identical(kept(terra::rast(path)), memory)
})
