#' @rdname inspire_grid
#' @description
#' This function takes a vector of INSPIRE-compliant IDs and derives a
#' regular spatial grid from it. For generating a spatial grid from a spatial
#' extent, see \code{\link{inspire_grid_from_extent}}.
#'
#' @param ids A character vector of INSPIRE-compliant grid cell IDs
#'   (e.g., `"CRS3035RES100000mN2600000E4300000"`).
#' @param point_type A character string determining the location of the points
#'   when `output_type = "sf_points"`: `"centroid"` for the center of the cell,
#'   or `"llc"` for the lower-left corner. Default is `"llc"`.
#' @param output_type The class of the output object: `"sf_polygons"` (default) creates
#'   a spatial object with polygon geometries, `"sf_points"` creates an `sf`
#'   object with point geometries, `"dataframe"` creates a data frame with
#'   grid cell centroid coordinates (`X_centroid`, `Y_centroid`), and
#'   `"spatraster"` creates a `terra::SpatRaster` object with grid cell IDs
#'   stored as factor levels (Raster Attribute Table).
#'   **Note:** `"spatraster"` is only supported by `inspire_grid_from_extent()`,
#'   not by `inspire_grid_from_ids()`.
#' @inheritParams inspire_grid_params
#'
#' @section IDs that do not fit the standard grid:
#' The standard grid starts at the origin of the CRS, so the corners of its cells
#' are multiples of the cell size. `5kmN1E2` has its corner at N 1000, E 2000 and
#' is therefore not a cell of such a 5 km grid. `inspire_grid_from_ids()` warns
#' about these IDs, because they are often a mistake. The warning does not change
#' the result. Some of these IDs have no short form and need
#' `id_format = "long"`, see [inspire_id_format()]. A wrong ID that happens to be
#' another cell of the standard grid cannot be found.
#'
#' @return An `sf` object or `data.frame` representing the grid derived from
#'   the INSPIRE IDs. If \code{dsn} is specified, returns \code{invisible(dsn)}.
#'
#' @export
#'
#' @examples
#' library(sf)
#'
#' inspire <- c(
#'   "CRS3035RES100000mN2600000E4300000", "CRS3035RES100000mN2600000E4400000",
#'   "CRS3035RES100000mN2700000E4100000", "CRS3035RES100000mN2700000E4200000",
#'   "CRS3035RES100000mN2700000E4300000", "CRS3035RES100000mN2700000E4400000"
#' )
#'
#' grid <- inspire_grid_from_ids(inspire)
#' plot(grid$geometry)
#'
#' # Or using the S3 generic
#' grid <- inspire_grid(inspire)
#' plot(grid$geometry)
inspire_grid_from_ids <- function(
  ids,
  point_type = c("llc", "centroid"),
  output_type = c("sf_polygons", "sf_points", "dataframe"),
  include_llc = TRUE,
  id_format = c("both", "long", "short"),
  axis_order = c("NE", "EN"),
  quiet = getOption("gridmaker.quiet", FALSE),
  dsn = NULL,
  layer = NULL,
  ...,
  vector_grid_backend = getOption("gridmaker.vector_grid_backend", "cpp"),
  build_spatial_index = TRUE
) {
  .check_flag(build_spatial_index, "build_spatial_index")
  vector_grid_backend <- match.arg(vector_grid_backend, c("cpp", "sfheaders"))
  if (!is.logical(quiet) || length(quiet) != 1) {
    stop(
      "'quiet' must be a single logical value (TRUE or FALSE).",
      call. = FALSE
    )
  }

  # Capture dots and merge
  dots <- list(...)
  backend_args <- c(
    list(
      point_type = point_type,
      output_type = output_type,
      include_llc = include_llc,
      id_format = id_format,
      axis_order = axis_order,
      dsn = dsn,
      layer = layer,
      quiet = quiet,
      vector_grid_backend = vector_grid_backend,
      build_spatial_index = build_spatial_index
    ),
    dots
  )

  do.call(inspire_grid_from_ids_internal, c(list(ids = ids), backend_args))
}
