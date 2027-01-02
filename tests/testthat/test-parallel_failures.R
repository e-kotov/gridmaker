# A failed chunk must stop the call. It must never leave an incomplete file
# behind while reporting success.

grid_bbox <- sf::st_bbox(
  c(xmin = 0, ymin = 0, xmax = 10000, ymax = 10000),
  crs = 3035
)

local_daemons <- function(env = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("mirai")
  mirai::daemons(2)
  withr::defer(mirai::daemons(0), envir = env)
}

# Runs the call and also returns anything printed for the unhandled error
run <- function(...) {
  printed <- utils::capture.output(
    error <- tryCatch(
      {
        inspire_grid_from_extent(grid_bbox, 1000, parallel = TRUE, quiet = TRUE, ...)
        NULL
      },
      error = identity
    ),
    type = "message"
  )
  later::run_now()
  list(error = error, printed = printed)
}

test_that("a failed vector write stops with the original error", {
  local_daemons()
  dsn <- withr::local_tempfile(fileext = ".gpkg")
  real <- write_grid_chunk
  calls <- 0
  local_mocked_bindings(write_grid_chunk = function(...) {
    calls <<- calls + 1
    if (calls == 2) stop("injected write failure")
    real(...)
  })
  result <- run(dsn = dsn)
  expect_s3_class(result$error, "error")
  expect_match(conditionMessage(result$error), "injected write failure")
  expect_false(file.exists(dsn))
  expect_length(result$printed, 0)
})

test_that("nothing is written after the first failure", {
  local_daemons()
  withr::local_options(gridmaker.tile_multiplier = 3)
  calls <- 0
  local_mocked_bindings(write_grid_chunk = function(...) {
    calls <<- calls + 1
    stop("injected write failure")
  })
  result <- run(dsn = withr::local_tempfile(fileext = ".gpkg"))
  expect_match(conditionMessage(result$error), "injected write failure")
  expect_equal(calls, 1)
})

test_that("a failed worker stops a vector write", {
  local_daemons()
  # Workers use the function from their own copy of the package
  mirai::everywhere(
    utils::assignInNamespace(
      "inspire_grid_from_extent_internal",
      function(...) stop("injected worker failure"),
      "gridmaker"
    )
  )[]
  result <- run(dsn = withr::local_tempfile(fileext = ".gpkg"))
  expect_s3_class(result$error, "error")
  expect_match(conditionMessage(result$error), "injected worker failure")
  expect_length(result$printed, 0)
})

test_that("a failed worker stops an in-memory grid", {
  local_daemons()
  skip_if_not_installed("carrier")
  skip_if_not_installed("purrr")
  local_mocked_bindings(
    # This one is sent to the workers
    inspire_grid_from_extent_internal = function(...) stop("injected worker failure"),
    .estimate_grid_memory_gb = function(...) 0
  )
  result <- run()
  expect_s3_class(result$error, "error")
  expect_match(conditionMessage(result$error), "injected worker failure")
})

test_that("a failed raster write stops with the original error", {
  local_daemons()
  for (failing_call in 1:2) {
    real <- terra::writeValues
    calls <- 0
    local_mocked_bindings(
      writeValues = function(...) {
        calls <<- calls + 1
        if (calls == failing_call) stop("injected raster failure")
        real(...)
      },
      .package = "terra"
    )
    # terra crashes R when a file is finished after a write has failed
    finished <- FALSE
    local_mocked_bindings(
      writeStop = function(...) finished <<- TRUE,
      .package = "terra"
    )
    dsn <- withr::local_tempfile(fileext = ".tif")
    result <- run(dsn = dsn, output_type = "spatraster")
    expect_false(finished)
    expect_s3_class(result$error, "error")
    # Windows cannot delete the file, because terra still has it open
    if (.Platform$OS.type == "windows" && file.exists(dsn)) {
      expect_match(conditionMessage(result$error), "after R has quit")
    } else {
      expect_false(file.exists(dsn))
    }
    expect_match(conditionMessage(result$error), "injected raster failure")
    expect_length(result$printed, 0)
    local_mocked_bindings(writeValues = real, .package = "terra")
  }
})

test_that("a failed worker stops a raster write", {
  local_daemons()
  real_map <- mirai::mirai_map
  dsn <- withr::local_tempfile(fileext = ".tif")
  local_mocked_bindings(
    mirai_map = function(.x, .f, ...) {
      real_map(.x, function(...) stop("injected worker failure"), ...)
    },
    .package = "mirai"
  )
  result <- run(dsn = dsn, output_type = "spatraster")
  expect_match(conditionMessage(result$error), "injected worker failure")
  expect_false(file.exists(dsn))
})

test_that("parallel writes that succeed are complete", {
  local_daemons()
  gpkg <- withr::local_tempfile(fileext = ".gpkg")
  tif <- withr::local_tempfile(fileext = ".tif")
  expect_null(run(dsn = gpkg)$error)
  expect_null(run(dsn = tif, output_type = "spatraster")$error)
  expect_equal(nrow(sf::st_read(gpkg, quiet = TRUE)), 100)
  expect_equal(as.vector(terra::values(terra::rast(tif))), 1:100)
})

test_that("removing an incomplete file does not touch files with similar names", {
  skip_if_not_installed("readr")
  local_daemons()
  skip_on_os("windows") # "*" is not allowed in file names there
  folder <- withr::local_tempdir()
  other <- file.path(folder, c("wild-precious.csv", "wild-precious.tif"))
  file.create(other)
  real <- write_grid_chunk
  calls <- 0
  local_mocked_bindings(write_grid_chunk = function(...) {
    calls <<- calls + 1
    if (calls == 2) stop("injected write failure")
    real(...)
  })
  local_mocked_bindings(
    writeValues = function(...) stop("injected write failure"),
    .package = "terra"
  )
  for (type in c("dataframe", "spatraster")) {
    dsn <- file.path(folder, if (type == "dataframe") "wild*.csv" else "wild*.tif")
    result <- run(dsn = dsn, output_type = type)
    expect_match(conditionMessage(result$error), "injected write failure")
    expect_false(file.exists(dsn))
  }
  expect_true(all(file.exists(other)))
})

test_that("a failed Shapefile leaves nothing behind but what was there before", {
  local_daemons()
  real <- write_grid_chunk
  failing_call <- 2
  calls <- 0
  local_mocked_bindings(write_grid_chunk = function(...) {
    calls <<- calls + 1
    if (calls == failing_call) stop("injected write failure")
    suppressWarnings(real(...))
  })
  folder <- withr::local_tempdir()
  dsn <- file.path(folder, "grid.shp")
  result <- run(dsn = dsn, id_format = "short", layer_options = "SPATIAL_INDEX=YES")
  expect_match(conditionMessage(result$error), "injected write failure")
  expect_equal(calls, 2)
  expect_length(list.files(folder), 0)

  # A table of the same name that has nothing to do with the grid
  writeLines("precious", file.path(folder, "grid.dbf"))
  failing_call <- 3
  result <- run(dsn = dsn, id_format = "short")
  expect_match(conditionMessage(result$error), "injected write failure")
  expect_identical(list.files(folder), "grid.dbf")
  expect_identical(readLines(file.path(folder, "grid.dbf")), "precious")
})

test_that("a raster that GDAL could not complete is an error", {
  local_daemons()
  skip_on_os("windows") # an open file cannot be deleted there
  for (step in c("writeValues", "writeStop")) {
    real <- getExportedValue("terra", step)
    incomplete <- function(...) {
      out <- real(...)
      warning("TIFFAppendToStrip:Write error at scanline 7 (GDAL error 1)")
      out
    }
    dsn <- withr::local_tempfile(fileext = ".tif")
    do.call(
      testthat::with_mocked_bindings,
      c(
        list(quote(result <- run(dsn = dsn, output_type = "spatraster"))),
        stats::setNames(list(incomplete), step),
        list(.package = "terra")
      )
    )
    expect_match(conditionMessage(result$error), "Write error at scanline 7", info = step)
    expect_false(file.exists(dsn), info = step)
  }
})

test_that("a link that was there before is kept, even if its target is gone", {
  local_daemons()
  skip_on_os("windows")
  local_mocked_bindings(write_grid_chunk = function(...) stop("injected write failure"))
  folder <- withr::local_tempdir()
  file.symlink(file.path(folder, "gone"), file.path(folder, "grid.cpg"))
  result <- run(dsn = file.path(folder, "grid.shp"), id_format = "short")
  expect_match(conditionMessage(result$error), "injected write failure")
  expect_identical(list.files(folder), "grid.cpg")
})
