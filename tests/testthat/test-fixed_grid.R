# The expected values are written out by hand, so that a mistake shared by both
# polygon backends cannot pass.

fixed <- function(...) {
  inspire_grid(
    sf::st_bbox(
      c(xmin = 4000000, ymin = 3000000, xmax = 4002000, ymax = 3002000),
      crs = 3035
    ),
    cellsize_m = 1000,
    id_format = "both",
    quiet = TRUE,
    ...
  )
}
x <- c(4000000, 4001000, 4000000, 4001000)
y <- c(3000000, 3000000, 3001000, 3001000)
long <- c(
  "CRS3035RES1000mN3000000E4000000", "CRS3035RES1000mN3000000E4001000",
  "CRS3035RES1000mN3001000E4000000", "CRS3035RES1000mN3001000E4001000"
)
short <- c("1kmN3000E4000", "1kmN3000E4001", "1kmN3001E4000", "1kmN3001E4001")

test_that("polygons have the expected order, columns and corners", {
  backends <- c("cpp", if (requireNamespace("sfheaders", quietly = TRUE)) "sfheaders")
  for (backend in backends) {
    grid <- fixed(vector_grid_backend = backend)
    expect_identical(
      names(grid),
      c("X_LLC", "Y_LLC", "GRD_ID_LONG", "GRD_ID_SHORT", "geometry"),
      info = backend
    )
    expect_identical(grid$GRD_ID_LONG, long, info = backend)
    expect_identical(grid$GRD_ID_SHORT, short, info = backend)
    expect_equal(grid$X_LLC, x, info = backend)
    expect_equal(grid$Y_LLC, y, info = backend)
    expect_identical(sf::st_crs(grid)$epsg, 3035L, info = backend)
    expect_equal(
      as.numeric(sf::st_bbox(grid)),
      c(4000000, 3000000, 4002000, 3002000),
      info = backend
    )
    for (i in 1:4) {
      # Anticlockwise from the lower left corner, closed
      ring <- cbind(
        x[i] + c(0, 1000, 1000, 0, 0),
        y[i] + c(0, 0, 1000, 1000, 0)
      )
      expect_equal(
        unclass(grid$geometry[[i]])[[1]],
        ring,
        ignore_attr = TRUE,
        info = paste(backend, i)
      )
    }
  }
})

test_that("the C++ geometry carries the attributes that sf expects", {
  made <- fixed()$geometry
  built <- sf::st_sfc(lapply(made, function(g) sf::st_polygon(unclass(g))), crs = 3035)
  expect_identical(class(made), class(built))
  expect_identical(class(made[[1]]), class(built[[1]]))
  expect_equal(attributes(made)[sort(names(attributes(made)))],
               attributes(built)[sort(names(attributes(built)))])
})

test_that("points are at the centre or the lower left corner", {
  centre <- sf::st_coordinates(fixed(output_type = "sf_points", point_type = "centroid"))
  expect_equal(unname(centre[, 1:2]), unname(cbind(x + 500, y + 500)))
  corner <- sf::st_coordinates(fixed(output_type = "sf_points", point_type = "llc"))
  expect_equal(unname(corner[, 1:2]), unname(cbind(x, y)))
})
