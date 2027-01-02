# Short IDs leave out the trailing zeros that the cell size has. Every function
# has to follow this rule, and must not return the ID of another place.

test_that("short IDs from coordinates follow the same rule as grids", {
  cases <- list(
    list(x = 10000, y = 5000, size = 5000, id = "5kmN5E10"),
    list(x = 6000, y = 3000, size = 1500, id = "1.5kmN30E60"),
    list(x = 4334250, y = 2684750, size = 250, id = "250mN268475E433425"),
    list(x = 4325000, y = 2675000, size = 25000, id = "25kmN2675E4325"),
    list(x = 4334000, y = 2684000, size = 1000, id = "1kmN2684E4334")
  )
  for (case in cases) {
    for (llc in c(TRUE, FALSE)) {
      point <- c(case$x, case$y) + if (llc) 0 else case$size / 2
      expect_identical(
        inspire_id_from_coords(
          matrix(point, 1),
          cellsize_m = case$size, short = TRUE, llc = llc
        ),
        case$id
      )
    }
    box <- sf::st_bbox(
      c(
        xmin = case$x, ymin = case$y,
        xmax = case$x + case$size, ymax = case$y + case$size
      ),
      crs = 3035
    )
    grid <- inspire_grid(box, case$size, id_format = "short", quiet = TRUE)
    expect_identical(grid$GRD_ID, case$id)
    back <- suppressWarnings(inspire_id_to_coords(case$id))
    expect_equal(c(back$x, back$y), c(case$x, case$y))
  }
})

test_that("direct short IDs equal converted long IDs, also off the usual grid", {
  point <- matrix(c(4401000, 3501000), 1)
  make <- function(short) {
    inspire_id_from_coords(point, cellsize_m = 5000, llc = TRUE, short = short)
  }
  expect_identical(make(short = TRUE), "5kmN3501E4401")
  expect_identical(inspire_id_format(make(short = FALSE)), make(short = TRUE))
  # Less than a metre off
  point <- matrix(c(4400999.75, 3500000.2), 1)
  expect_identical(make(short = TRUE), "5kmN3500E4401")
  expect_identical(inspire_id_format(make(short = FALSE)), make(short = TRUE))
})

test_that("inspire_id_from_coords rejects an impossible cell size", {
  for (size in list(0, -1000, 0.5, 1e-8, NA_real_, Inf, c(100, 200), "100")) {
    expect_error(inspire_id_from_coords(matrix(1, 1, 2), cellsize_m = size), "cellsize_m")
  }
})

test_that("a long ID without an exact short form is an error", {
  expect_error(
    inspire_id_format("CRS3035RES1000mN750E1750"),
    "cannot be written as a short ID"
  )
  expect_error(
    inspire_id_format("CRS3035RES100000mN26E43"),
    "cannot be written as a short ID"
  )
  # 250 m cells keep the last digits that matter
  expect_identical(inspire_id_format("CRS3035RES250mN750E1750"), "250mN75E175")
})

test_that("missing IDs stay missing", {
  expect_identical(
    inspire_id_format(c("1kmN1E2", NA)),
    c("CRS3035RES1000mN1000E2000", NA)
  )
  expect_identical(
    inspire_id_format(c(NA, "CRS3035RES1000mN1000E2000")),
    c(NA, "1kmN1E2")
  )
  expect_identical(inspire_id_format(NA_character_), NA_character_)
})

test_that("an argument is only checked when it is used", {
  expect_identical(
    inspire_id_format("CRS3035RES1000mN1000E2000", crs = NULL),
    "1kmN1E2"
  )
  expect_identical(
    inspire_id_format("1kmN1E2", axis_order = "unused"),
    "CRS3035RES1000mN1000E2000"
  )
  for (crs in list(NULL, NA, 3035.5, 0, -1, 1e10, "3035", c(3035, 25832))) {
    expect_error(inspire_id_format("1kmN1E2", crs = crs), "EPSG")
  }
})

test_that("numbers that R cannot hold exactly are rejected", {
  expect_identical(
    inspire_id_format("CRS3035RES1mN9007199254740992E0"),
    "1mN9007199254740992E0"
  )
  expect_identical(
    inspire_id_format("CRS3035RES1mN9007199254740993E0"),
    NA_character_
  )
  expect_identical(
    inspire_id_format("CRS3035RES1mN99999999999999999999999999E0"),
    NA_character_
  )
  for (bad in c(1e20, Inf, 0.5)) {
    expect_error(
      gridmaker:::generate_ids_rcpp(
        bad, 0, 1, 3035L, "1m", 1, axis_order = "NE", id_format = "both"
      ),
      "whole numbers"
    )
  }
})

test_that("cell sizes beyond the supported range have a clear error", {
  box <- matrix(c(0, 0, 1000, 1000), 2, byrow = TRUE)
  expect_error(inspire_grid(box, Inf, crs = 3035), "cellsize_m")
  expect_error(inspire_grid(box, 2147483648, crs = 3035), "too large")
})

test_that("arguments keep the positions they had before", {
  for (f in list(gridmaker::inspire_grid, gridmaker::inspire_grid_from_extent)) {
    old <- names(formals(f))
    dots <- match("...", old)
    expect_gt(match("vector_grid_backend", old), dots)
    expect_gt(match("build_spatial_index", old), dots)
  }
  expect_error(
    inspire_grid(
      matrix(c(0, 0, 1000, 1000), 2, byrow = TRUE), 1000,
      crs = 3035, build_spatial_index = NA
    ),
    "TRUE or FALSE"
  )
})

test_that("coordinates read from an ID are the lower-left corner", {
  corner <- data.frame(x = c(4334000, 4335000), y = 2684000)
  ids <- inspire_id_from_coords(corner, cellsize_m = 1000, llc = TRUE)
  expect_equal(inspire_id_to_coords(ids)[c("x", "y")], corner)
  expect_equal(
    unname(sf::st_coordinates(inspire_id_to_coords(ids, as_sf = TRUE))),
    unname(as.matrix(corner))
  )
})

test_that("plain geometries work like sf objects", {
  points <- sf::st_sfc(
    sf::st_point(c(4334500, 2684500)), sf::st_point(c(4335500, 2684500)),
    crs = 3035
  )
  expect_identical(
    inspire_id_from_coords(points, cellsize_m = 1000),
    c("CRS3035RES1000mN2684000E4334000", "CRS3035RES1000mN2684000E4335000")
  )
  expect_identical(
    inspire_id_from_coords(points, cellsize_m = 1000),
    inspire_id_from_coords(sf::st_sf(geometry = points), cellsize_m = 1000)
  )
  expect_error(inspire_id_from_coords(points[0], cellsize_m = 1000), "cannot be empty")
})
