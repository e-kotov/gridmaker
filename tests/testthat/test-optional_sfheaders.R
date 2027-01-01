# sfheaders is an optional package. Only the legacy backend may need it.

without_sfheaders <- function(code) {
  real <- base::requireNamespace
  testthat::with_mocked_bindings(
    code,
    requireNamespace = function(package, ..., quietly = FALSE) {
      if (package == "sfheaders") FALSE else real(package, ..., quietly = quietly)
    },
    .package = "base"
  )
}

ids <- c("CRS3035RES1000mN1000E2000", "CRS3035RES1000mN2000E2000")
input <- sf::st_sf(
  geometry = sf::st_buffer(sf::st_sfc(sf::st_point(c(1500, 1500)), crs = 3035), 600)
)

test_that("the C++ backend works without sfheaders", {
  without_sfheaders({
    expect_equal(nrow(inspire_grid_from_ids(ids, vector_grid_backend = "cpp")), 2)
    for (output_type in c("sf_polygons", "sf_points", "dataframe")) {
      grid <- inspire_grid_from_extent(
        input, 1000,
        output_type = output_type, clip_to_input = TRUE,
        vector_grid_backend = "cpp", quiet = TRUE
      )
      expect_equal(nrow(grid), 5, info = output_type)
    }
  })
})

test_that("an explicit C++ choice wins over the option, also for sizing chunks", {
  withr::local_options(gridmaker.vector_grid_backend = "sfheaders")
  dsn <- withr::local_tempfile(fileext = ".gpkg")
  without_sfheaders({
    grid <- inspire_grid_from_extent(
      input, 1000, vector_grid_backend = "cpp", quiet = TRUE
    )
    inspire_grid_from_extent(
      input, 1000, vector_grid_backend = "cpp", quiet = TRUE, dsn = dsn
    )
  })
  expect_equal(nrow(grid), 9)
  expect_equal(nrow(sf::st_read(dsn, quiet = TRUE)), 9)
})

test_that("inspire_grid() passes an explicit backend on for IDs", {
  withr::local_options(gridmaker.vector_grid_backend = "sfheaders")
  without_sfheaders({
    expect_silent(grid <- inspire_grid(ids, vector_grid_backend = "cpp", quiet = TRUE))
    expect_error(inspire_grid(ids, quiet = TRUE), "sfheaders")
  })
  expect_equal(nrow(grid), 2)
})

test_that("the legacy backend asks for sfheaders when it is missing", {
  without_sfheaders({
    expect_error(
      inspire_grid_from_ids(ids, vector_grid_backend = "sfheaders"),
      "sfheaders"
    )
  })
})

test_that("both backends give the same result", {
  skip_if_not_installed("sfheaders")
  # The option sets the default only; an explicit choice must still be accepted
  withr::local_options(gridmaker.vector_grid_backend = "cpp")
  cpp <- inspire_grid_from_ids(ids, vector_grid_backend = "cpp")
  legacy <- inspire_grid_from_ids(ids, vector_grid_backend = "sfheaders")
  expect_equal(sf::st_drop_geometry(cpp), sf::st_drop_geometry(legacy))
  expect_equal(sf::st_crs(cpp), sf::st_crs(legacy))
  expect_equal(sf::st_as_text(cpp$geometry), sf::st_as_text(legacy$geometry))
  for (output_type in c("sf_points", "dataframe")) {
    clipped <- function(backend) {
      inspire_grid_from_extent(
        input, 1000,
        output_type = output_type, clip_to_input = TRUE,
        vector_grid_backend = backend, quiet = TRUE
      )
    }
    expect_equal(clipped("cpp"), clipped("sfheaders"), info = output_type)
  }
})
