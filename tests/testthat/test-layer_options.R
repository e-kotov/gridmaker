# Users can pass their own layer_options on to sf::st_write()

gpkg_info <- function(dsn) {
  con <- DBI::dbConnect(RSQLite::SQLite(), dsn)
  on.exit(DBI::dbDisconnect(con))
  list(
    geometry_column = DBI::dbGetQuery(
      con, "SELECT column_name FROM gpkg_geometry_columns"
    )[[1]],
    has_index = any(grepl("^rtree_", DBI::dbListTables(con)))
  )
}

test_that("layer_options reach the file and combine with build_spatial_index", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  bbox <- sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 3000, ymax = 3000), crs = 3035)
  writers <- list(
    extent = function(...) inspire_grid_from_extent(bbox, 1000, quiet = TRUE, ...),
    ids = function(...) inspire_grid_from_ids("CRS3035RES1000mN0E0", quiet = TRUE, ...)
  )

  for (writer in names(writers)) {
    for (build_index in c(TRUE, FALSE)) {
      dsn <- withr::local_tempfile(fileext = ".gpkg")
      writers[[writer]](
        dsn = dsn,
        build_spatial_index = build_index,
        layer_options = c("GEOMETRY_NAME=shape", "spatial_index=YES")
      )
      info <- gpkg_info(dsn)
      expect_identical(info$geometry_column, "shape", info = writer)
      expect_identical(info$has_index, build_index, info = writer)
    }
  }
})

test_that("layer_options work when writing in parallel", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  mirai::daemons(2)
  withr::defer(mirai::daemons(0))
  bbox <- sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 10000, ymax = 10000), crs = 3035)
  dsn <- withr::local_tempfile(fileext = ".gpkg")
  inspire_grid_from_extent(
    bbox, 1000,
    dsn = dsn, parallel = TRUE, quiet = TRUE, layer_options = "GEOMETRY_NAME=shape"
  )
  expect_identical(gpkg_info(dsn)$geometry_column, "shape")
  expect_equal(nrow(sf::st_read(dsn, quiet = TRUE)), 100)
})
