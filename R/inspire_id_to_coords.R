#' @rdname inspire_id_coords
#' @param inspire A vector of INSPIRE IDs. Can be either legacy or non-legacy.
#' @param as_sf Whether to return an object of class \code{sfc} or a dataframe.
#' @param crs An optional numeric EPSG code or `sf::st_crs` object. If provided,
#'   this CRS will be assigned to all parsed coordinates, overriding any CRS
#'   information found in long-form IDs. If `NULL` (the default), the CRS is
#'   inferred from long-form IDs. When only short-form IDs are present,
#'   the function will default to EPSG:3035 (with a warning) for both
#'   `sf` and `data.frame` outputs.
#' @export
inspire_id_to_coords <- function(inspire, as_sf = FALSE, crs = NULL) {
  # 1. Validate inputs (Basic checks only)
  if (!is.character(inspire)) stop("Input 'inspire' must be a character vector.", call. = FALSE)
  if (length(inspire) == 0) stop("Input 'inspire' cannot be an empty vector.", call. = FALSE)
  if (any(is.na(inspire))) stop("Input 'inspire' contains NA values.", call. = FALSE)
  if (any(nchar(trimws(inspire)) == 0L)) {
    stop("Input 'inspire' contains empty strings, which are not valid INSPIRE IDs.", call. = FALSE)
  }

  # 2. Parse all ID formats into a standardized data frame
  is_long <- startsWith(inspire, "CRS")
  if (any(is_long) && !all(is_long)) {
    warning(
      "Input 'inspire' contains a mix of long and short ID formats.",
      call. = FALSE
    )
  }
  parsed <- parse_inspire_ids_rcpp(inspire)

  # 3. Stop if any IDs were malformed (indicated by NA in any critical field)
  if (any(is.na(parsed$cellsize)) || any(is.na(parsed$x)) || any(is.na(parsed$y))) {
    stop(
      "One or more INSPIRE IDs had a malformed format and could not be parsed.",
      call. = FALSE
    )
  }

  # 4. Determine the final CRS based on user input and parsed data
  final_crs_obj <- determine_final_crs(parsed, user_crs = crs)

  # 5. Apply the final CRS to the data frame
  if (!is.null(final_crs_obj)) {
    final_epsg <- if (inherits(final_crs_obj, "crs")) {
      final_crs_obj$epsg
    } else {
      final_crs_obj
    }
    parsed$crs[is.na(parsed$crs)] <- final_epsg
  }

  # 6. Warn about IDs that are probably wrong
  warn_ids_off_grid(inspire, parsed)

  # 7. Convert to sf object if requested
  if (as_sf) {
    parsed <- sf::st_as_sf(parsed, coords = c("x", "y"), crs = final_crs_obj)
  }

  return(parsed)
}


# --- Helper Functions (Internal, not exported) ---

#' Warn about IDs whose corner is not a multiple of the cell size
#'
#' Such an ID can be correct for a grid with another origin, so the result
#' stays the same.
#' @noRd
warn_ids_off_grid <- function(ids, parsed) {
  # R warns about accuracy for very large coordinates, but these whole numbers
  # are exact
  off_grid <- suppressWarnings(which(
    parsed$x %% parsed$cellsize != 0 | parsed$y %% parsed$cellsize != 0
  ))
  if (length(off_grid) == 0) {
    return(invisible())
  }
  first <- off_grid[1]
  warning(
    sprintf(
      paste0(
        "%d of %d INSPIRE IDs do not fit the standard grid, where the corners ",
        "of the cells are multiples of the cell size. The first one is '%s': ",
        "a cell of %.0f m with its corner at N %.0f, E %.0f.\n",
        "  Short IDs saved from `inspire_id_from_coords()` in an older version ",
        "can be wrong. Create them again from the coordinates.\n",
        "  If your grid has another origin, you can ignore this warning."
      ),
      length(off_grid), length(ids), ids[first],
      parsed$cellsize[first], parsed$y[first], parsed$x[first]
    ),
    call. = FALSE
  )
}


#' Determine the final CRS based on user input and parsed data
#' @noRd
determine_final_crs <- function(parsed_df, user_crs) {
  if (!is.null(user_crs)) {
    return(user_crs)
  }

  unique_parsed_crs <- unique(parsed_df$crs)
  crs_valid <- unique_parsed_crs[!is.na(unique_parsed_crs)]

  if (length(crs_valid) > 1) {
    stop(
      sprintf(
        "INSPIRE identifiers contain more than one CRS (%s). Specify the 'crs' argument to override.",
        paste(paste0("EPSG:", crs_valid), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (length(crs_valid) == 1) {
    return(crs_valid[1])
  }

  # If we are here, no valid CRS was parsed. Check if any short IDs existed.
  if (any(is.na(parsed_df$crs))) {
    warning(
      "CRS not specified for short-form IDs. Defaulting to EPSG:3035.",
      call. = FALSE
    )
    return(3035)
  }

  return(NULL) # No CRS needed or found
}


m_to_res <- function(m) {
  if (m >= 1000) {
    sprintf("%skm", m / 1000)
  } else {
    sprintf("%sm", m)
  }
}
