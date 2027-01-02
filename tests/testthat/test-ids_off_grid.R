# The corners of the cells in the standard grid are multiples of the cell size.
# Other IDs are often a mistake, but can belong to a grid with another origin.

collect_warnings <- function(code) {
  messages <- character()
  value <- withCallingHandlers(code, warning = function(w) {
    messages <<- c(messages, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, messages = messages)
}

test_that("an ID that does not fit the standard grid gives one warning", {
  for (id in c(
    "5kmN1E2", "5kmE2N1", "CRS3035RES5000mN1000E2000", "5kmN5E12", "5kmN-1E10"
  )) {
    coords <- collect_warnings(inspire_id_to_coords(id, crs = 3035))
    expect_length(coords$messages, 1)
    expect_match(coords$messages, paste0("1 of 1 .*'", id, "'.*5000 m"))

    grid <- collect_warnings(inspire_grid(id, crs = 3035))
    expect_identical(grid$messages, coords$messages)
  }
})

test_that("the result of such an ID stays the same", {
  coords <- suppressWarnings(inspire_id_to_coords("5kmN1E2", crs = 3035))
  expect_equal(c(coords$y, coords$x, coords$cellsize), c(1000, 2000, 5000))
  grid <- suppressWarnings(inspire_grid("5kmN1E2", crs = 3035))
  expect_equal(
    as.numeric(sf::st_bbox(grid)),
    c(2000, 1000, 7000, 6000)
  )
})

test_that("the warning counts the IDs and names the first one", {
  ids <- c("5kmN5E10", "5kmN3E7", "5kmN10E10", "5kmN1E2")
  expect_warning(
    inspire_id_to_coords(ids, crs = 3035),
    "2 of 4 .*'5kmN3E7': a cell of 5000 m with its corner at N 3000, E 7000"
  )
})

test_that("writing a grid to disk gives the warning once", {
  file <- withr::local_tempfile(fileext = ".gpkg")
  written <- collect_warnings(
    inspire_grid(c("5kmN1E2", "5kmN5E10"), crs = 3035, dsn = file)
  )
  expect_length(grep("standard grid", written$messages), 1)
  expect_equal(nrow(sf::st_read(file, quiet = TRUE)), 2)
})

test_that("IDs made by the package for the standard grid give no warning", {
  for (size in c(1, 100, 250, 1000, 1500, 5000, 25000, 100000)) {
    # Negative coordinates, zero and positive ones
    box <- sf::st_bbox(
      c(xmin = -2, ymin = -1, xmax = 2, ymax = 2) * size,
      crs = 3035
    )
    grid <- inspire_grid(box, size, id_format = "both")
    for (ids in list(grid$GRD_ID_LONG, grid$GRD_ID_SHORT)) {
      expect_no_warning(coords <- inspire_id_to_coords(ids, crs = 3035))
      expect_equal(coords$x, grid$X_LLC)
      expect_no_warning(inspire_grid(ids, crs = 3035))
    }
    centroids <- data.frame(x = grid$X_LLC, y = grid$Y_LLC) + size / 2
    expect_no_warning(inspire_id_to_coords(
      inspire_id_from_coords(centroids, cellsize_m = size, short = TRUE),
      crs = 3035
    ))
  }
})

test_that("very large coordinates give no false warning", {
  expect_no_warning(inspire_id_to_coords("CRS3035RES1mN9007199254740992E0"))
  expect_no_warning(inspire_id_to_coords("CRS3035RES5mN9007199254740990E-5"))
  expect_warning(
    inspire_id_to_coords("CRS3035RES2mN9007199254740991E0"),
    "1 of 1 INSPIRE IDs"
  )
})

test_that("invalid input gives an error without this warning", {
  expect_no_warning(expect_error(
    inspire_id_to_coords(c("CRS3035RES5000mN1E2", "CRS3857RES5000mN1E2")),
    "more than one CRS"
  ))
})
