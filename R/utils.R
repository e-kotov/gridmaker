# Helper to provide a default value for NULL objects.
# From rlang::`%||%`
`%||%` <- function(a, b) if (!is.null(a)) a else b

regex_match <- function(text, pattern, i = NULL, ...) {
  match <- regmatches(text, regexec(pattern, text, ...))
  if (!is.null(i)) {
    match <- vapply(match, FUN.VALUE = character(1), function(x) {
      if (length(x) >= i) {
        x[[i]]
      } else {
        NA_character_
      }
    })
  }
  match
}

#' Get memory stats
#' @keywords internal
#' @return A `numeric` amount of available RAM in GB.
#' @noRd
.get_ram_gb <- function(type = NULL) {
  # Allow faking RAM for testing purposes
  fake_ram_gb <- getOption("gridmaker.fake_ram")
  if (!is.null(fake_ram_gb)) {
    if (is.null(type)) {
      return(list(total = 16, available = fake_ram_gb))
    }
    if (type == "avail") {
      return(fake_ram_gb)
    }
  }

  mem_info <- ps::ps_system_memory()

  # Convert all values to GB and round to 2 decimal places
  mem_info_gb <- lapply(mem_info, function(x) {
    if (is.numeric(x)) {
      return(round(x / 1024^3, 2))
    }
    return(x) # Keep non-numeric values as-is (like $percent)
  })

  # If type is specified, return just that value
  if (!is.null(type)) {
    if (!type %in% names(mem_info_gb)) {
      # Fallback for systems that may not have 'available'
      if (type == "avail" && "free" %in% names(mem_info_gb)) {
        return(mem_info_gb[["free"]])
      }
      return(NULL)
    }
    return(mem_info_gb[[type]])
  }

  # Otherwise return the whole list
  return(mem_info_gb)
}

#' Estimate the memory required to generate a grid in-memory.
#' @keywords internal
#' @return A `numeric` estimate of required memory in GB.
#' @noRd
.estimate_grid_memory_gb <- function(
  grid_extent,
  cellsize_m,
  crs,
  output_type,
  id_format,
  include_llc,
  point_type,
  vector_grid_backend = getOption("gridmaker.vector_grid_backend", "cpp")
) {
  grid_crs <- if (!is.null(crs)) sf::st_crs(crs) else sf::st_crs(grid_extent)
  if (is.na(grid_crs)) {
    return(0)
  }

  bbox <- .get_bbox_from_grid_extent(grid_extent, grid_crs)

  # --- 1. Calculate total number of cells ---
  xmin <- floor(as.numeric(bbox["xmin"]) / cellsize_m) * cellsize_m
  ymin <- floor(as.numeric(bbox["ymin"]) / cellsize_m) * cellsize_m
  xmax <- ceiling(as.numeric(bbox["xmax"]) / cellsize_m) * cellsize_m
  ymax <- ceiling(as.numeric(bbox["ymax"]) / cellsize_m) * cellsize_m

  if (anyNA(c(xmin, ymin, xmax, ymax))) {
    return(0)
  }

  if (xmax <= xmin) {
    xmax <- xmin + cellsize_m
  }
  if (ymax <= ymin) {
    ymax <- ymin + cellsize_m
  }

  num_cols <- (xmax - xmin) / cellsize_m
  num_rows <- (ymax - ymin) / cellsize_m
  total_cells <- num_cols * num_rows

  # Avoid estimation if grid is trivially small or enormous
  if (total_cells <= 1) {
    return(0)
  }
  if (!is.finite(total_cells)) {
    return(Inf)
  }

  # --- 2. Empirically determine memory per ADDITIONAL cell ---
  # To get an accurate per-cell cost, we measure the memory difference
  # between two small grids. This method calculates the slope of memory
  # growth, effectively removing the fixed overhead of the sf object structure
  # that skewed the previous one-cell estimation method.

  # Define the number of cells for our two sample points.
  n1 <- 10
  n2 <- 20

  # Create the first, smaller sample grid.
  sample_extent_1 <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = n1 * cellsize_m, ymax = cellsize_m),
    crs = grid_crs
  )
  
  # Construct args to avoid passing ignored point_type (which warns)
  args1 <- list(
    grid_extent = sample_extent_1,
    cellsize_m = cellsize_m,
    output_type = output_type,
    id_format = id_format,
    axis_order = "NE",
    include_llc = include_llc,
    vector_grid_backend = vector_grid_backend
  )
  if (output_type == "sf_points") {
    args1$point_type <- point_type
  }
  sample_grid_1 <- do.call(inspire_grid_from_extent_internal, args1)
  size1 <- as.numeric(utils::object.size(sample_grid_1))

  # Create the second, larger sample grid.
  sample_extent_2 <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = n2 * cellsize_m, ymax = cellsize_m),
    crs = grid_crs
  )
  
  args2 <- list(
    grid_extent = sample_extent_2,
    cellsize_m = cellsize_m,
    output_type = output_type,
    id_format = id_format,
    axis_order = "NE",
    include_llc = include_llc,
    vector_grid_backend = vector_grid_backend
  )
  if (output_type == "sf_points") {
    args2$point_type <- point_type
  }
  sample_grid_2 <- do.call(inspire_grid_from_extent_internal, args2)
  size2 <- as.numeric(utils::object.size(sample_grid_2))

  # Calculate the memory cost per additional cell (the slope).
  # Add a small epsilon to avoid division by zero if sizes are identical.
  size_per_additional_cell <- (size2 - size1) / (n2 - n1 + 1e-9)

  # --- 3. Calculate total estimated size in GB ---
  # Project the total memory using the accurate per-cell cost.
  # We add a safety factor because this estimates the final object size, and
  # peak memory allocation during the function run might be slightly higher.
  safety_factor <- 1.25
  total_memory_bytes <- (size_per_additional_cell * total_cells) * safety_factor
  estimated_gb <- total_memory_bytes / (1024^3)

  return(estimated_gb)
}

.get_bbox_from_grid_extent <- function(grid_extent, crs = NULL) {
  grid_crs <- if (!is.null(crs)) sf::st_crs(crs) else sf::st_crs(NA)
  if (inherits(grid_extent, c("sf", "sfc", "bbox"))) {
    input_crs <- sf::st_crs(grid_extent)
    if (is.na(grid_crs)) grid_crs <- input_crs
  }

  # A CRS is essential for calculations
  if (is.na(grid_crs)) {
    stop(
      "CRS is missing and cannot be derived from 'grid_extent'.",
      call. = FALSE
    )
  }

  if (inherits(grid_extent, c("sf", "sfc"))) {
    if (sf::st_crs(grid_extent) != grid_crs) {
      grid_extent <- sf::st_transform(grid_extent, grid_crs)
    }
    bbox <- sf::st_bbox(grid_extent)
  } else if (inherits(grid_extent, "bbox")) {
    bbox <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(grid_extent), grid_crs))
  } else if (is.matrix(grid_extent) && all(dim(grid_extent) == c(2, 2))) {
    bbox <- sf::st_bbox(
      c(
        xmin = grid_extent[1, 1],
        ymin = grid_extent[2, 1],
        xmax = grid_extent[1, 2],
        ymax = grid_extent[2, 2]
      ),
      crs = grid_crs
    )
  } else if (is.numeric(grid_extent) && length(grid_extent) == 4) {
    if (all(c("xmin", "ymin", "xmax", "ymax") %in% names(grid_extent))) {
      bbox <- sf::st_bbox(
        c(
          xmin = grid_extent["xmin"],
          ymin = grid_extent["ymin"],
          xmax = grid_extent["xmax"],
          ymax = grid_extent["ymax"]
        ),
        crs = grid_crs
      )
    } else {
      bbox <- sf::st_bbox(
        c(
          xmin = grid_extent[1],
          ymin = grid_extent[2],
          xmax = grid_extent[3],
          ymax = grid_extent[4]
        ),
        crs = grid_crs
      )
    }
  } else {
    stop("Invalid 'grid_extent' format.", call. = FALSE)
  }
  return(bbox)
}

#' Calculate the optimal number of rows per chunk based on memory constraints.
#' @keywords internal
#' @return A `numeric` value for the number of rows per chunk.
#' @noRd
.calculate_rows_per_chunk <- function(
  grid_extent,
  cellsize_m,
  crs,
  dot_args,
  max_memory_gb = NULL
) {
  # --- 1. Determine the memory limit ---
  # If user provides a limit, use it. Otherwise, use 50% of available RAM.
  limit_gb <- if (!is.null(max_memory_gb)) {
    max_memory_gb
  } else {
    available_gb <- .get_ram_gb("available")
    if (is.null(available_gb) || is.na(available_gb) || available_gb == 0) {
      # Fallback to a safe default of 1 GB if RAM can't be determined
      1
    } else {
      # Use 50% of available RAM as a safe default
      floor(available_gb * 0.5)
    }
  }
  limit_bytes <- limit_gb * (1024^3)

  # --- 2. Estimate memory usage per cell (Marginal Cost) ---
  # We use the same slope-based method as .estimate_grid_memory_gb
  # to avoid overestimating due to fixed sf overhead.

  grid_crs <- if (!is.null(crs)) sf::st_crs(crs) else sf::st_crs(grid_extent)

  # Define sample sizes
  n1 <- 10
  n2 <- 20

  # Create sample 1
  sample_extent_1 <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = n1 * cellsize_m, ymax = cellsize_m),
    crs = grid_crs
  )
  
  # Prepare safe arguments
  out_type <- dot_args$output_type %||% "sf_polygons"
  pt_type <- dot_args$point_type %||% "centroid"
  
  args1 <- list(
    grid_extent = sample_extent_1,
    cellsize_m = cellsize_m,
    output_type = out_type,
    id_format = dot_args$id_format %||% "both",
    axis_order = dot_args$axis_order %||% "NE",
    include_llc = dot_args$include_llc %||% TRUE,
    vector_grid_backend = dot_args$vector_grid_backend %||%
      getOption("gridmaker.vector_grid_backend", "cpp")
  )
  if (out_type == "sf_points") {
    args1$point_type <- pt_type
  }
  
  sample_grid_1 <- do.call(inspire_grid_from_extent_internal, args1)
  size1 <- as.numeric(utils::object.size(sample_grid_1))

  # Create sample 2
  sample_extent_2 <- sf::st_bbox(
    c(xmin = 0, ymin = 0, xmax = n2 * cellsize_m, ymax = cellsize_m),
    crs = grid_crs
  )
  
  args2 <- args1
  args2$grid_extent <- sample_extent_2
  
  sample_grid_2 <- do.call(inspire_grid_from_extent_internal, args2)
  size2 <- as.numeric(utils::object.size(sample_grid_2))

  # Calculate marginal bytes per cell
  bytes_per_cell <- (size2 - size1) / (n2 - n1 + 1e-9)

  # If the slope is non-positive (unlikely but possible with weird overheads),
  # fallback to average size of the larger sample
  if (bytes_per_cell <= 0) {
    bytes_per_cell <- size2 / n2
  }

  # --- 3. Calculate grid dimensions ---
  bbox <- .get_bbox_from_grid_extent(grid_extent, grid_crs)
  xmin <- floor(as.numeric(bbox["xmin"]) / cellsize_m) * cellsize_m
  xmax <- ceiling(as.numeric(bbox["xmax"]) / cellsize_m) * cellsize_m
  n_cols <- ceiling((xmax - xmin) / cellsize_m)

  if (n_cols == 0) {
    return(1) # Grid has no width
  }

  # --- 4. Determine rows per chunk ---
  # Calculate how many cells can fit in the memory limit
  # We add a safety buffer (e.g. 80% of limit) to account for overhead
  max_cells_in_memory <- floor((limit_bytes * 0.8) / bytes_per_cell)

  # Calculate how many rows that corresponds to
  rows_per_chunk <- floor(max_cells_in_memory / n_cols)

  # Check if user provided an explicit override via ... (dot_args)
  # Note: The calling functions pass '...' as 'dot_args'
  if (!is.null(dot_args$max_cells_per_chunk)) {
    user_rows <- floor(dot_args$max_cells_per_chunk / n_cols)
    if (user_rows > 0) {
      rows_per_chunk <- min(rows_per_chunk, user_rows)
    }
  }

  # Ensure at least one row is processed at a time
  if (rows_per_chunk == 0) {
    # If even one row is too big, we have to do 1 row.
    # But we should warn if it's extremely tight.
    rows_per_chunk <- 1
  }

  return(rows_per_chunk)
}

#' Map file extension to GDAL driver name
#' @keywords internal
#' @noRd
.ext_to_driver <- function(ext, type = c("raster", "vector")) {
  type <- match.arg(type)

  # Raster extension to driver mapping (documented formats only)
  # See inspire_grid_params.R for supported formats
  raster_map <- list(
    tif = "GTiff",
    tiff = "GTiff",
    nc = "netCDF",
    img = "HFA",
    kea = "KEA",
    hdf = "HDF5"
  )

  # Vector extension to driver mapping (documented formats only)
  vector_map <- list(
    gpkg = "GPKG",
    sqlite = "SQLite",
    shp = "ESRI Shapefile",
    geojson = "GeoJSON",
    json = "GeoJSON",
    fgb = "FlatGeobuf",
    geojsonl = "GeoJSONSeq",
    geojsonseq = "GeoJSONSeq",
    parquet = "Parquet",
    geoparquet = "Parquet"
  )

  map <- if (type == "raster") raster_map else vector_map
  driver <- map[[tolower(ext)]]
  return(driver)
}

#' Check if GDAL driver is available with write capability
#' @keywords internal
#' @noRd
.check_driver_available <- function(driver_name, type = c("raster", "vector")) {
  type <- match.arg(type)

  if (type == "raster") {
    # Check terra's GDAL drivers
    if (!requireNamespace("terra", quietly = TRUE)) {
      return(list(available = FALSE, reason = "terra_missing"))
    }
    drivers <- terra::gdal(drivers = TRUE)
    drv_row <- drivers[drivers$name == driver_name, ]
    if (nrow(drv_row) == 0) {
      return(list(available = FALSE, reason = "driver_missing"))
    }
    # Check write capability (terra uses 'can' column with "read/write" or just "read")
    can_write <- grepl("write", drv_row$can, ignore.case = TRUE)
    if (!can_write) {
      return(list(available = FALSE, reason = "no_write"))
    }
    return(list(available = TRUE, reason = NULL))
  } else {
    # Check sf's GDAL drivers
    if (!requireNamespace("sf", quietly = TRUE)) {
      return(list(available = FALSE, reason = "sf_missing"))
    }
    drivers <- sf::st_drivers()
    drv_row <- drivers[drivers$name == driver_name, ]
    if (nrow(drv_row) == 0) {
      return(list(available = FALSE, reason = "driver_missing"))
    }
    if (!drv_row$write) {
      return(list(available = FALSE, reason = "no_write"))
    }
    return(list(available = TRUE, reason = NULL))
  }
}

#' Validate if output_type and DSN extension are compatible
#' @keywords internal
#' @noRd
validate_disk_compatibility <- function(output_type, dsn) {
  if (is.null(dsn)) {
    return(TRUE)
  }

  ext <- tolower(tools::file_ext(dsn))
  is_text <- ext %in% c("csv", "tsv", "txt")
  is_spatial_vector <- output_type %in% c("sf_polygons", "sf_points")
  is_dataframe <- output_type == "dataframe"
  is_raster <- output_type == "spatraster"

  # Vector formats that support append (required for chunked disk writes)
  append_safe_vector_formats <- c(
    "gpkg",
    "sqlite",
    "shp",
    "geojson",
    "json",
    "fgb",
    "geojsonl",
    "geojsonseq",
    "parquet",
    "geoparquet"
  )

  # Formats explicitly confirmed to NOT support append
  no_append_formats <- c("kml", "gml")

  # --- 1. Handle raster outputs (spatraster) ---
  if (is_raster) {
    if (!nzchar(ext)) {
      stop(
        "Output type 'spatraster' requires a file extension to determine the format.\n  Please specify a raster format extension, e.g., 'output.tif', 'output.nc', or 'output.kea'.",
        call. = FALSE
      )
    }

    driver_name <- .ext_to_driver(ext, "raster")
    if (is.null(driver_name)) {
      stop(
        sprintf(
          "Unsupported raster format: '.%s'.\n  Supported extensions: .tif, .tiff, .nc, .img, .asc, .grd, .hdf, .hdf5, .kea",
          ext
        ),
        call. = FALSE
      )
    }

    check <- .check_driver_available(driver_name, "raster")
    if (!check$available) {
      .stop_driver_unavailable(ext, driver_name, check$reason, "terra")
    }
    return(TRUE)
  }

  # --- 2. Handle text outputs (csv, tsv, txt) ---
  if (is_text) {
    if (!requireNamespace("readr", quietly = TRUE)) {
      stop(
        "Package 'readr' is required to write to .csv/.tsv/.txt files. Please install it.",
        call. = FALSE
      )
    }
    return(TRUE)
  }

  # --- 3. Handle dataframe outputs ---
  if (is_dataframe) {
    stop(
      sprintf(
        "Output type 'dataframe' cannot be written to file extension '.%s'.\n  Please use '.csv', '.tsv', or '.txt' for dataframes, or change output_type to 'sf_polygons'/'sf_points'.",
        ext
      ),
      call. = FALSE
    )
  }

  # --- 4. Handle vector outputs (sf_polygons, sf_points) ---
  if (is_spatial_vector) {
    driver_name <- .ext_to_driver(ext, "vector")

    if (!is.null(driver_name)) {
      # Known format - check driver availability
      check <- .check_driver_available(driver_name, "vector")
      if (!check$available) {
        .stop_driver_unavailable(ext, driver_name, check$reason, "sf")
      }
    }

    # Validate append support
    if (ext %in% no_append_formats) {
      stop(
        sprintf(
          "Output type '%s' cannot be written to '.%s' format.\n  The '.%s' format does not support appending to existing files.\n  Supported vector formats: %s\n  Or generate the grid in memory (dsn = NULL) and save manually.",
          output_type,
          ext,
          ext,
          paste0(".", append_safe_vector_formats, collapse = ", ")
        ),
        call. = FALSE
      )
    } else if (!ext %in% append_safe_vector_formats && !is.null(driver_name)) {
      warning(
        sprintf(
          "Output type '%s' with '.%s' format has not been tested for append support.\n  Tested formats: %s\n  The operation may fail if this format does not support appending.",
          output_type,
          ext,
          paste0(".", append_safe_vector_formats, collapse = ", ")
        ),
        call. = FALSE,
        immediate. = TRUE
      )
    } else if (is.null(driver_name)) {
      warning(
        sprintf(
          "Unknown vector format '.%s'. The operation may fail.\n  Tested formats: %s",
          ext,
          paste0(".", append_safe_vector_formats, collapse = ", ")
        ),
        call. = FALSE,
        immediate. = TRUE
      )
    }
  }

  return(TRUE)
}

#' Stop with helpful error message for unavailable GDAL driver
#' @keywords internal
#' @noRd
.stop_driver_unavailable <- function(ext, driver_name, reason, pkg) {
  base_msg <- sprintf(
    "Cannot write to '.%s' format: GDAL driver '%s' is not available with write capability.",
    ext,
    driver_name
  )

  if (reason == "terra_missing") {
    stop(
      paste0(
        base_msg,
        "\n  The 'terra' package is required for raster output. Please install it:\n  install.packages('terra')"
      ),
      call. = FALSE
    )
  } else if (reason == "sf_missing") {
    stop(
      paste0(
        base_msg,
        "\n  The 'sf' package is required for vector output. Please install it:\n  install.packages('sf')"
      ),
      call. = FALSE
    )
  } else if (reason == "driver_missing") {
    stop(
      paste0(
        base_msg,
        sprintf(
          "\n  The '%s' driver is not included in your GDAL installation.\n  To use this format, reinstall '%s' with a GDAL version that includes the '%s' driver.\n  On some systems, you may need to install GDAL from source with appropriate build flags.",
          driver_name,
          pkg,
          driver_name
        )
      ),
      call. = FALSE
    )
  } else if (reason == "no_write") {
    stop(
      paste0(
        base_msg,
        sprintf(
          "\n  The '%s' driver is installed but does not have write capability.\n  This may require rebuilding '%s' with a different GDAL configuration.\n  Check 'terra::gdal(drivers = TRUE)' or 'sf::st_drivers()' for available drivers.",
          driver_name,
          pkg
        )
      ),
      call. = FALSE
    )
  } else {
    stop(base_msg, call. = FALSE)
  }
}

#' Count trailing zeros
#' @keywords internal
#' @noRd
.tz_count <- function(x) {
  n <- 0L
  x <- as.integer(x)
  while (!is.na(x) && x != 0L && x %% 10L == 0L) {
    n <- n + 1L
    x <- x %/% 10L
  }
  n
}

#' Internal helper to write a grid chunk to disk (sf or flat file)
#' @keywords internal
#' @noRd
write_grid_chunk <- function(
  chunk,
  dsn,
  layer,
  append,
  quiet,
  build_spatial_index = TRUE,
  layer_options = NULL,
  ...
) {
  ext <- tolower(tools::file_ext(dsn))

  # --- Text/Delimited Output (readr) ---
  if (ext %in% c("csv", "tsv", "txt")) {
    # Drop geometry if it exists (e.g. user asked for sf_polygons but wrote to .csv)
    if (inherits(chunk, "sf")) {
      chunk <- sf::st_drop_geometry(chunk)
    }

    # Determine delimiter
    delim <- if (ext == "csv") "," else "\t"

    # Prepare arguments for readr::write_delim
    # readr::write_delim does not accept '...', so we must filter args manually.
    # Allowed arguments based on readr 2.x
    dots <- list(...)
    readr_args <- c("na", "quote", "escape", "eol", "num_threads", "progress")
    valid_dots <- dots[names(dots) %in% readr_args]

    # Construct call
    call_args <- c(
      list(
        x = chunk,
        file = dsn,
        delim = delim,
        append = append,
        col_names = !append, # Write headers only if NOT appending
        progress = FALSE
      ),
      valid_dots
    )

    do.call(readr::write_delim, call_args)
  } else {
    # --- Spatial Output (sf) ---
    # Optional speedup: Disable spatial index on first write if requested
    # (replaces a SPATIAL_INDEX setting in the caller's own layer_options)
    if (ext == "gpkg" && !append && !isTRUE(build_spatial_index)) {
      is_index_option <- grepl("^SPATIAL_INDEX=", layer_options, ignore.case = TRUE)
      layer_options <- c(layer_options[!is_index_option], "SPATIAL_INDEX=NO")
      if (!quiet) {
        message("Note: Spatial index disabled for speed. Build manually if needed.")
      }
    }

    # Determine if we need to specify the Parquet driver explicitly
    # (GDAL doesn't auto-detect .parquet extension)
    is_parquet <- ext %in% c("parquet", "geoparquet")

    if (is_parquet) {
      sf::st_write(
        chunk,
        dsn = dsn,
        layer = layer,
        driver = "Parquet",
        append = append,
        quiet = TRUE,
        layer_options = layer_options,
        ...
      )
    } else {
      sf::st_write(
        chunk,
        dsn = dsn,
        layer = layer,
        append = append,
        quiet = TRUE,
        layer_options = layer_options,
        ...
      )
    }
  }
}

#' Stop unless a value is a single TRUE or FALSE
#' @keywords internal
#' @noRd
.check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop(sprintf("'%s' must be TRUE or FALSE.", name), call. = FALSE)
  }
  invisible(TRUE)
}

#' Is the optional sfheaders package installed?
#' @keywords internal
#' @noRd
.has_sfheaders <- function() {
  requireNamespace("sfheaders", quietly = TRUE)
}

#' Prepare the geometry that cells are clipped to
#'
#' Done once for the whole grid, so that every tile is clipped to the same
#' geometry.
#'
#' @param args The arguments for the grid: `clip_to_input`, `use_convex_hull`
#'   and `buffer_m` are used.
#' @return An `sf` or `sfc` object, or `NULL` when nothing is to be clipped.
#' @keywords internal
#' @noRd
.get_clipping_target <- function(grid_extent, grid_crs, args) {
  if (!isTRUE(args$clip_to_input)) {
    return(NULL)
  }
  if (!inherits(grid_extent, c("sf", "sfc"))) {
    warning(
      "Clipping requested but grid_extent is not a spatial object; skipping clip.",
      call. = FALSE
    )
    return(NULL)
  }
  buffer_m <- args$buffer_m %||% 0
  if (!is.numeric(buffer_m) || length(buffer_m) != 1 || !is.finite(buffer_m)) {
    stop("'buffer_m' must be a single number.", call. = FALSE)
  }
  target <- grid_extent
  if (any(!sf::st_is_valid(target), na.rm = TRUE)) {
    target <- sf::st_make_valid(target)
  }
  if (!is.na(sf::st_crs(target)) && sf::st_crs(target) != grid_crs) {
    target <- sf::st_transform(target, grid_crs)
  }
  if (isTRUE(args$use_convex_hull)) {
    target <- sf::st_convex_hull(sf::st_union(target))
  }
  if (buffer_m > 0) {
    target <- sf::st_buffer(target, dist = buffer_m)
  }
  target
}

#' Write an output file without risking an existing one
#'
#' When `dsn` exists, the new output is written to a temporary folder next to it
#' and takes its place only when it is complete. If anything fails, even if R
#' crashes while writing, the existing file is unchanged.
#'
#' @param dsn Path of the output file.
#' @param write A function that writes the output to the path it is given.
#' @return `dsn`, invisibly.
#' @keywords internal
#' @noRd
.write_safely <- function(dsn, quiet, write) {
  # Nothing to protect. This also covers GDAL paths that are not files.
  if (!file.exists(dsn)) {
    tryCatch(
      .stop_on_gdal_error(write(dsn)),
      gridmaker_incomplete = function(e) {
        unlink(path.expand(dsn), expand = FALSE)
        stop(conditionMessage(e), call. = FALSE)
      }
    )
    return(invisible(dsn))
  }
  if (dir.exists(dsn)) {
    stop(
      "'", dsn, "' is a folder. Delete it or choose another output path.",
      call. = FALSE
    )
  }
  if (!quiet) {
    message("Output file '", dsn, "' exists and will be overwritten.")
  }

  # The name itself is not resolved: if it is a link, the link is replaced and
  # the file it points to is left alone.
  home <- normalizePath(dirname(dsn))
  name <- basename(dsn)
  # In the same folder, so that moving the result is quick and cannot fail for
  # lack of space. The file name stays, because some formats store it.
  work <- tempfile(".gridmaker-", tmpdir = home)
  fresh <- file.path(work, "new")
  aside <- file.path(work, "old")
  if (!dir.create(fresh, recursive = TRUE, showWarnings = FALSE)) {
    stop(
      "Cannot create a temporary folder in '", home,
      "' to replace the existing file safely.",
      call. = FALSE
    )
  }
  dir.create(aside)
  made <- character(0)
  finished <- FALSE
  files_in <- function(folder) list.files(folder, all.files = TRUE, no.. = TRUE)
  # Stops at the first file that cannot be moved
  move <- function(names, from, to) {
    for (file in names) {
      ok <- tryCatch(
        .rename_file(file.path(from, file), file.path(to, file)),
        error = function(e) FALSE
      )
      if (!ok) {
        return(FALSE)
      }
    }
    TRUE
  }
  # Puts everything back as it was. Looks at the folders instead of keeping
  # track, so it also works after an interrupt.
  swapping <- FALSE
  restore <- function() {
    if (!swapping) {
      return(TRUE)
    }
    move(setdiff(made, files_in(fresh)), home, fresh) &&
      move(files_in(aside), aside, home)
  }
  on.exit(
    if (finished || restore()) {
      # `expand = FALSE` everywhere: a "*" in a name must not match other files
      unlink(work, recursive = TRUE, expand = FALSE)
    },
    add = TRUE
  )

  .stop_on_gdal_error(write(file.path(fresh, name)))

  made <- files_in(fresh)
  if (!name %in% made) {
    stop(
      "The grid has no cells, so nothing was written. ",
      "The existing file is unchanged: ", dsn,
      call. = FALSE
    )
  }
  in_the_way <- made[dir.exists(file.path(home, made))]
  if (length(in_the_way) > 0) {
    stop(
      "'", dsn, "' was not replaced, because this folder is in the way: ",
      file.path(home, in_the_way[1]),
      call. = FALSE
    )
  }

  # Move the old files aside, then the new ones in. Some formats have several
  # files that only fit each other, so it is all of them or none.
  # A link whose target is gone does not "exist", but is there as well.
  candidates <- union(made, .companion_files(name))
  there <- file.path(home, candidates)
  replaced <- candidates[
    (file.exists(there) | !Sys.readlink(there) %in% c("", NA)) &
      !dir.exists(there)
  ]
  swapping <- TRUE
  finished <- move(replaced, home, aside) && move(made, fresh, home)
  if (!finished) {
    if (!restore()) {
      stop(
        "'", dsn, "' could not be replaced. The old files are in: ", aside,
        call. = FALSE
      )
    }
    stop(
      "The existing file could not be replaced. Is it open in another ",
      "program? It is unchanged: ", dsn,
      call. = FALSE
    )
  }
  invisible(dsn)
}

#' @keywords internal
#' @noRd
.rename_file <- function(from, to) {
  suppressWarnings(file.rename(from, to))
}

#' Names of files that belong to an output file and do not fit a new one
#' @keywords internal
#' @noRd
.companion_files <- function(name) {
  ext <- tolower(tools::file_ext(name))
  files <- paste0(name, ".aux.xml")
  if (ext %in% c("gpkg", "sqlite")) {
    files <- c(files, paste0(name, c("-journal", "-wal", "-shm")))
  }
  if (ext == "shp") {
    files <- c(
      files,
      paste0(
        tools::file_path_sans_ext(name),
        c(".shx", ".dbf", ".prj", ".cpg", ".qpj", ".qix", ".sbn", ".sbx")
      )
    )
  }
  files
}

#' Turn errors that GDAL reports through terra into R errors
#'
#' terra only warns when a part of a raster cannot be written, for example on a
#' full disk. The file then lacks data although the call seems to succeed.
#' @keywords internal
#' @noRd
.stop_on_gdal_error <- function(code) {
  seen <- new.env(parent = emptyenv())
  check <- function() {
    if (!is.null(seen$first)) {
      stop(errorCondition(
        paste0("The output could not be written completely: ", seen$first),
        class = "gridmaker_incomplete"
      ))
    }
  }
  value <- tryCatch(
    withCallingHandlers(
      code,
      warning = function(w) {
        if (grepl("(GDAL error ", conditionMessage(w), fixed = TRUE)) {
          seen$first <- seen$first %||% conditionMessage(w)
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) {
      # What GDAL said first is the cause, a later error only follows from it
      check()
      stop(e)
    }
  )
  check()
  invisible(value)
}
