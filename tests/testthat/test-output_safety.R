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
  skip_if_not_installed("readr")
  box <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = 3000, ymax = 3000),
    crs = no_epsg
  )
  expect_file_survives(box, cellsize_m = 1000, parallel = FALSE, pattern = "EPSG")
})

test_that("an existing file survives a longitude/latitude CRS", {
  skip_if_not_installed("readr")
  box <- sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1, ymax = 1), crs = 4326)
  expect_file_survives(box, cellsize_m = 1000, parallel = FALSE, pattern = "projected")
})

test_that("an existing file survives a CRS error with parallel workers", {
  skip_if_not_installed("readr")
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
  skip_if_not_installed("readr")
  ids <- c("CRS3035RES1000mN2684000E4334000", "CRS3035RES1000mN2684500E4334000")
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines("precious", path)
  # The second ID does not fit the standard grid, which is a warning
  suppressWarnings(expect_error(
    inspire_grid(
      ids,
      id_format = "short",
      output_type = "dataframe",
      dsn = path,
      quiet = TRUE
    ),
    "cannot be written as a short ID"
  ))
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
  skip_if_not_installed("readr")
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
  skip_if_not_installed("readr")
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
  skip_if_not_installed("readr")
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

# --- Replacing the old files ---

small_grid <- function(path, size = 5000, ...) {
  suppressWarnings(inspire_grid(
    box_3035, size,
    id_format = "short", dsn = path, parallel = FALSE, quiet = TRUE, ...
  ))
}

test_that("files with similar names are not touched", {
  skip_on_os("windows") # "*" is not allowed in file names there
  folder <- withr::local_tempdir()
  others <- file.path(folder, c("comp-mine.gpkg", "comp-mine.gpkg.aux.xml"))
  file.create(others)
  path <- file.path(folder, "comp*.gpkg")
  small_grid(path, 1000)
  small_grid(path)
  expect_identical(nrow(sf::st_read(path, quiet = TRUE)), 4L)
  expect_setequal(
    list.files(folder, all.files = TRUE, no.. = TRUE),
    basename(c(others, path))
  )
})

test_that("a link is replaced, not the file it points to", {
  skip_on_os("windows")
  folder <- withr::local_tempdir()
  valuable <- file.path(folder, "valuable.gpkg")
  small_grid(valuable, 1000)
  before <- tools::md5sum(valuable)
  alias <- file.path(folder, "alias.gpkg")
  file.symlink(valuable, alias)
  small_grid(alias)
  expect_identical(tools::md5sum(valuable), before)
  expect_identical(nrow(sf::st_read(alias, quiet = TRUE)), 4L)
  expect_identical(Sys.readlink(alias), "")
})

test_that("a folder is never replaced", {
  skip_if_not_installed("readr")
  folder <- withr::local_tempdir()
  path <- file.path(folder, "dircase.csv")
  dir.create(path)
  writeLines("note", file.path(path, "note.txt"))
  expect_error(small_grid(path, output_type = "dataframe"), "is a folder")
  expect_identical(readLines(file.path(path, "note.txt")), "note")
})

test_that("files that belong together are replaced together or not at all", {
  for (failing in c("old", "new")) {
    folder <- withr::local_tempdir()
    path <- file.path(folder, "grid.shp")
    small_grid(path, 1000)
    before <- tools::md5sum(list.files(folder, full.names = TRUE))
    # One file cannot be moved, as if another program had it open
    blocked <- if (failing == "old") "old" else basename(folder)
    testthat::with_mocked_bindings(
      expect_error(small_grid(path), if (failing == "old") "unchanged" else "old files are in"),
      .rename_file = function(from, to) {
        stuck <- basename(from) == "grid.shx" && basename(dirname(to)) == blocked
        !stuck && file.rename(from, to)
      }
    )
    if (failing == "old") {
      expect_identical(tools::md5sum(list.files(folder, full.names = TRUE)), before)
      expect_identical(
        sort(list.files(folder, all.files = TRUE, no.. = TRUE)),
        sort(basename(names(before)))
      )
    } else {
      # Here the old file cannot be moved back either, so it has to be kept
      kept <- list.files(folder, "^grid", recursive = TRUE, all.files = TRUE, full.names = TRUE)
      expect_true(all(before %in% tools::md5sum(kept)))
    }
  }
})

test_that("a raster that GDAL could not complete is an error", {
  real <- terra::writeStop
  local_mocked_bindings(
    writeStop = function(...) {
      warning("TIFFAppendToStrip:Write error at scanline 7 (GDAL error 1)")
      real(...)
    },
    .package = "terra"
  )
  write_raster <- function(path) {
    inspire_grid(
      box_3035, 1000,
      output_type = "spatraster", dsn = path, parallel = FALSE, quiet = TRUE
    )
  }
  expect_untouched(".tif", write_raster, "could not be written completely")
  path <- withr::local_tempfile(fileext = ".tif")
  expect_error(write_raster(path), "could not be written completely")
  expect_false(file.exists(path))
  # The cause is reported, not what goes wrong because of it
  expect_error(
    gridmaker:::.stop_on_gdal_error({
      warning("disk full (GDAL error 3)")
      stop("cannot open the file")
    }),
    "disk full"
  )
})

test_that("a folder that is named like a companion file is not touched", {
  skip_if_not_installed("readr")
  cases <- list(
    c("collides.csv", "collides.csv-wal", "dataframe"),
    c("collides.tif", "collides.tif.aux.xml", "spatraster"),
    c("collides.shp", "collides.qix", "sf_polygons")
  )
  for (case in cases) {
    folder <- withr::local_tempdir()
    path <- file.path(folder, case[1])
    small_grid(path, 1000, output_type = case[3])
    dir.create(file.path(folder, case[2]))
    writeLines("keep", file.path(folder, case[2], "keep.txt"))
    small_grid(path, output_type = case[3])
    expect_identical(readLines(file.path(folder, case[2], "keep.txt")), "keep")
    expect_length(list.files(folder, "^[.]gridmaker", all.files = TRUE), 0)
  }
  # Here the new output needs the name itself
  folder <- withr::local_tempdir()
  path <- file.path(folder, "grid.shp")
  writeLines("old", path)
  dir.create(file.path(folder, "grid.dbf"))
  expect_error(small_grid(path), "in the way")
  expect_identical(readLines(path), "old")
  expect_setequal(list.files(folder, all.files = TRUE, no.. = TRUE), c("grid.shp", "grid.dbf"))
})

signal_interrupt <- function() {
  condition <- structure(
    class = c("interrupt", "condition"),
    list(message = "", call = NULL)
  )
  signalCondition(condition)
}

test_that("the old files come back after an error or an interrupt in between", {
  for (kind in c("error", "interrupt")) {
    for (stop_at in 1:6) {
      folder <- withr::local_tempdir()
      path <- file.path(folder, "grid.shp")
      small_grid(path, 1000)
      files <- list.files(folder, full.names = TRUE)
      before <- tools::md5sum(files)
      calls <- 0
      outcome <- testthat::with_mocked_bindings(
        tryCatch(
          {
            small_grid(path)
            "finished"
          },
          error = function(e) "stopped",
          interrupt = function(e) "stopped"
        ),
        .rename_file = function(from, to) {
          calls <<- calls + 1
          if (calls == stop_at) {
            if (kind == "error") stop("unexpected")
            signal_interrupt()
          }
          file.rename(from, to)
        }
      )
      expect_identical(outcome, "stopped", info = paste(kind, stop_at))
      expect_identical(
        tools::md5sum(list.files(folder, full.names = TRUE)), before,
        info = paste(kind, stop_at)
      )
      expect_length(list.files(folder, "^[.]gridmaker", all.files = TRUE), 0)
    }
  }
})

test_that("a name that differs only in case is the same file on some systems", {
  folder <- withr::local_tempdir()
  small_grid(file.path(folder, "grid.shp"), 1000)
  skip_if_not(file.exists(file.path(folder, "GRID.shp")), "case matters here")
  before <- tools::md5sum(list.files(folder, full.names = TRUE))
  calls <- 0
  testthat::with_mocked_bindings(
    expect_error(small_grid(file.path(folder, "GRID.shp")), "unchanged"),
    .rename_file = function(from, to) {
      calls <<- calls + 1
      # All old files are aside by now, and some new ones are in place
      calls != length(before) + 3 && file.rename(from, to)
    }
  )
  expect_setequal(
    unname(tools::md5sum(list.files(folder, full.names = TRUE))),
    unname(before)
  )
  small_grid(file.path(folder, "GRID.shp"))
  expect_identical(nrow(sf::st_read(file.path(folder, "GRID.shp"), quiet = TRUE)), 4L)
  expect_length(list.files(folder), length(before))
})

test_that("a file is only replaced if it belongs to the output format", {
  skip_if_not_installed("readr")
  folder <- withr::local_tempdir()
  for (name in c("grid.csv", "grid.gpkg")) {
    path <- file.path(folder, name)
    type <- if (name == "grid.csv") "dataframe" else "sf_polygons"
    small_grid(path, 1000, output_type = type)
    writeLines("other", paste0(path, "-wal"))
    small_grid(path, output_type = type)
  }
  # Only a database has such a file, and an old one would damage the new one
  expect_setequal(list.files(folder), c("grid.csv", "grid.csv-wal", "grid.gpkg"))
})

test_that("a link whose target is gone comes back after a failure", {
  skip_on_os("windows")
  folder <- withr::local_tempdir()
  path <- file.path(folder, "grid.shp")
  writeLines("old", path)
  # Where case does not matter, this is the same name as "grid.dbf"
  other_case <- file.exists(file.path(folder, "GRID.shp"))
  link <- file.path(folder, if (other_case) "Grid.DBF" else "grid.dbf")
  file.symlink("gone", link)
  testthat::with_mocked_bindings(
    expect_error(small_grid(path), "unchanged"),
    .rename_file = function(from, to) {
      # The new table is in place when this one fails
      blocked <- basename(dirname(from)) == "new" && basename(from) == "grid.shx"
      !blocked && file.rename(from, to)
    }
  )
  expect_identical(readLines(path), "old")
  expect_identical(Sys.readlink(link), "gone")
  expect_length(list.files(folder, all.files = TRUE, no.. = TRUE), 2)
})
