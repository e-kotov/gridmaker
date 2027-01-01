# IDs that are incomplete or malformed must be rejected, never filled in with
# made-up values such as a coordinate of 0.

malformed_short <- c(
  "1km", "1kmN", "1kmE", "1kmN2684", "1kmN1E", "1kmNE", "1kmNE2", "1kmN1N2",
  "kmN1E2", "1.kmN1E2", "1e3mN1E2", "0x10mN1E2", "0mN1E1", "1.0005kmN1E2",
  "1kmN 1E2", "1kmN+1E2", "1kmN--1E2", "1kmN1E2 ", "1kmN1E2_extra",
  "1kmN99999999999999999999E1", "100mmN1E1", "100N1E1"
)
malformed_long <- c(
  "CRS", "CRS3035", "CRS3035RES1000", "CRS3035RES1000m", "CRS3035RES1000mN",
  "CRS3035RES1000mN1000", "CRS3035RES1000mN1000E", "CRS3035RES1000mNE2000",
  "CRSRES1000mN1000E2000", "CRS3035RESmN1000E2000", "CRS0RES1000mN1E2",
  "CRS3035RES0mN1000E2000", "CRS3035RES1000mmN1000E2000",
  "CRS3035RES1000mE2000N1000", "CRS3035RES1000mN1000E2000_extra",
  "CRS99999999999RES1000mN1000E2000"
)

test_that("inspire_id_to_coords rejects every malformed ID", {
  for (id in c(malformed_short, malformed_long)) {
    expect_error(
      inspire_id_to_coords(id, crs = 3035),
      "malformed format",
      info = id
    )
  }
})

test_that("inspire_id_format returns NA for every malformed ID", {
  for (id in c(malformed_short, malformed_long)) {
    expect_identical(inspire_id_format(id), NA_character_, info = id)
  }
})

test_that("one malformed ID does not affect its neighbours", {
  expect_identical(
    inspire_id_format(c("1kmN1E2", "1kmN1E", "1kmE2N1")),
    c("CRS3035RES1000mN1000E2000", NA, "CRS3035RES1000mN1000E2000")
  )
})

test_that("negative coordinates survive the round trip", {
  # Grids in CRSs such as EPSG:5070 have cells left of the origin
  long <- "CRS5070RES1000mN-3000E-4000"
  expect_identical(inspire_id_format(long), "1kmN-3E-4")
  expect_identical(inspire_id_format("1kmN-3E-4", crs = 5070), long)
  parsed <- inspire_id_to_coords(long)
  expect_equal(c(parsed$y, parsed$x), c(-3000, -4000))
})

test_that("converted short IDs use the same cell size label as new grids", {
  for (cellsize in c(1, 25, 100, 250, 1000, 1500, 2500, 12500, 100000)) {
    bbox <- sf::st_bbox(
      c(xmin = 0, ymin = 0, xmax = 3 * cellsize, ymax = 3 * cellsize),
      crs = 3035
    )
    for (axis_order in c("NE", "EN")) {
      grid <- inspire_grid_from_extent(
        bbox, cellsize,
        output_type = "dataframe", axis_order = axis_order, quiet = TRUE
      )
      expect_identical(
        inspire_id_format(grid$GRD_ID_LONG, axis_order = axis_order),
        grid$GRD_ID_SHORT
      )
      expect_identical(inspire_id_format(grid$GRD_ID_SHORT), grid$GRD_ID_LONG)
    }
  }
  expect_identical(inspire_id_format("CRS3035RES1500mN3000E6000"), "1.5kmN30E60")
})

test_that("inspire_id_format needs a CRS code to build long IDs", {
  expect_error(inspire_id_format("1kmN1E2", crs = NA_integer_), "EPSG code")
})

test_that("a CRS without an EPSG code is never labelled as EPSG:3035", {
  custom_crs <- sf::st_crs(
    "+proj=laea +lat_0=40 +lon_0=5 +x_0=0 +y_0=0 +ellps=GRS80 +units=m"
  )
  expect_true(is.na(custom_crs$epsg))
  bbox <- sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 2000, ymax = 2000), crs = custom_crs)

  for (output_type in c("sf_polygons", "sf_points", "dataframe", "spatraster")) {
    for (id_format in c("both", "long")) {
      expect_error(
        inspire_grid_from_extent(
          bbox, 1000,
          output_type = output_type, id_format = id_format, quiet = TRUE
        ),
        "Long IDs need a CRS with an EPSG code",
        info = paste(output_type, id_format)
      )
    }
  }

  grid <- inspire_grid_from_extent(bbox, 1000, id_format = "short", quiet = TRUE)
  expect_equal(sf::st_crs(grid), custom_crs)
  expect_setequal(grid$GRD_ID, c("1kmN0E0", "1kmN0E1", "1kmN1E0", "1kmN1E1"))
})
