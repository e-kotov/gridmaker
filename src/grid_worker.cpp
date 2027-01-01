#include <Rcpp.h>
#include <climits>
#include <cmath>
#include <cstdio>
#include <string>

using namespace Rcpp;

// Largest whole number a double holds exactly (2^53)
const double MAX_EXACT = 9007199254740992.0;

// Vectors longer than this cannot be the rows of a data frame
static int checked_length(R_xlen_t n) {
  if (n > INT_MAX)
    stop("Too many cells: at most %d are supported in one call.", INT_MAX);
  return (int)n;
}

// Lets the user stop a long loop
static void check_interrupt(int i) {
  if (i % 65536 == 0)
    checkUserInterrupt();
}

// A whole number that can be converted to an integer type without loss
static long long checked_integer(double value, const char *what) {
  if (!(std::fabs(value) <= MAX_EXACT) || value != std::floor(value))
    stop("%s must be whole numbers no larger than 2^53 to build IDs.", what);
  return (long long)value;
}

// Helper to update C++ string buffer via snprintf
// But direct character writing is often faster if structure is known.
// We stick to snprintf for safety and clarity relative to R's sprintf.

//' Generate Grid Polygons and IDs (C++ Kernel)
//'
//' Creates the geometry (sfc compatible list of matrices) and
//' INSPIRE IDs in a single pass for maximum efficiency.
//'
//' @param x_llc Numeric vector of X coordinates (bottom-left)
//' @param y_llc Numeric vector of Y coordinates (bottom-left)
//' @param cellsize Grid resolution in meters
//' @param epsg EPSG code (e.g. 3035)
//' @param size_lbl Label for short ID (e.g. "1km" or "100m")
//' @param divider Divisor for short ID coordinates
//' @param axis_order "NE" or "EN"
//' @param id_format "both", "long", "short", "none"
//' @param generate_ids Logical. If FALSE, only geometry is generated.
//'
//' @return List containing geometry and IDs
//' @keywords internal
// [[Rcpp::export(rng = false)]]
List grid_worker_rcpp(NumericVector x_llc, NumericVector y_llc, double cellsize,
                      int epsg, std::string size_lbl, double divider,
                      std::string axis_order, std::string id_format,
                      bool generate_ids = true) {
  int n = checked_length(x_llc.size());

  // Validation
  if (y_llc.size() != x_llc.size()) {
    stop("x_llc and y_llc must be the same length.");
  }
  if (is_true(any(is_na(x_llc))) || is_true(any(is_na(y_llc)))) {
    stop("Coordinates cannot contain NA values.");
  }
  if (NumericVector::is_na(cellsize) || cellsize <= 0) {
    stop("cellsize must be a positive number.");
  }

  // Logic identifying if we need EPSG for validation only
  bool do_long = generate_ids && (id_format == "both" || id_format == "long");
  if (do_long && IntegerVector::is_na(epsg)) {
    stop("epsg must be a valid integer code when generating long-format IDs.");
  }

  // Allocate Outputs
  List geometries(n);
  CharacterVector ids_long;
  CharacterVector ids_short;

  if (generate_ids) {
    ids_long = CharacterVector(n);
    ids_short = CharacterVector(n);
  }

  // Template Polygon (5 points)
  NumericMatrix template_mat(5, 2);
  template_mat(0, 0) = 0;
  template_mat(0, 1) = 0;
  template_mat(1, 0) = cellsize;
  template_mat(1, 1) = 0;
  template_mat(2, 0) = cellsize;
  template_mat(2, 1) = cellsize;
  template_mat(3, 0) = 0;
  template_mat(3, 1) = cellsize;
  template_mat(4, 0) = 0;
  template_mat(4, 1) = 0;

  // Format optimization
  bool do_short = generate_ids && (id_format == "both" || id_format == "short");
  bool is_ne = (axis_order == "NE");

  // Buffer for sprintf
  char buffer[128];

  // Pre-calculate fixed parts if helpful, but snprintf is fast enough.
  long long cs_int =
      (do_long || do_short) ? checked_integer(cellsize, "Cell sizes") : 0;

  // Reusable attribute for sfg (can't share attributes across objects safely in
  // R?) R uses independent attributes for each S3 object usually.
  CharacterVector sfg_class = CharacterVector::create("XY", "POLYGON", "sfg");

  for (int i = 0; i < n; i++) {
    check_interrupt(i);
    double x = x_llc[i];
    double y = y_llc[i];

    // --- 1. Geometry ---
    // Deep copy template
    NumericMatrix poly = clone(template_mat);

    // Shift
    for (int r = 0; r < 5; r++) {
      poly(r, 0) += x;
      poly(r, 1) += y;
    }

    // Wrap as sfg
    List sfg = List::create(poly);
    sfg.attr("class") = sfg_class;
    geometries[i] = sfg;

    // --- 2. ID Generation ---
    if (do_long) {
      long long x_int = checked_integer(x, "Coordinates");
      long long y_int = checked_integer(y, "Coordinates");
      snprintf(buffer, sizeof(buffer), "CRS%dRES%lldmN%lldE%lld", epsg, cs_int,
               y_int, x_int);
      ids_long[i] = buffer;
    }

    if (do_short) {
      long long y_scaled = checked_integer(y / divider, "Coordinates");
      long long x_scaled = checked_integer(x / divider, "Coordinates");

      if (is_ne) {
        snprintf(buffer, sizeof(buffer), "%sN%lldE%lld", size_lbl.c_str(),
                 y_scaled, x_scaled);
      } else {
        snprintf(buffer, sizeof(buffer), "%sE%lldN%lld", size_lbl.c_str(),
                 x_scaled, y_scaled);
      }
      ids_short[i] = buffer;
    }
  }

  return List::create(_["geometry"] = geometries, _["id_long"] = ids_long,
                      _["id_short"] = ids_short);
}

//' Generate INSPIRE IDs Only (C++ Kernel)
//'
//' Efficiently generates INSPIRE IDs for a set of coordinates.
//'
//' @param x_llc Numeric vector of X coordinates (bottom-left)
//' @param y_llc Numeric vector of Y coordinates (bottom-left)
//' @param cellsize Grid resolution in meters
//' @param epsg EPSG code
//' @param size_lbl Label for short ID
//' @param divider Divisor for short ID coordinates
//' @param axis_order "NE" or "EN"
//' @param id_format "both", "long", "short"
//'
//' @return List containing IDs
//' @keywords internal
// [[Rcpp::export(rng = false)]]
List generate_ids_rcpp(NumericVector x_llc, NumericVector y_llc,
                       double cellsize, int epsg, std::string size_lbl,
                       double divider, std::string axis_order,
                       std::string id_format) {
  int n = checked_length(x_llc.size());

  // Validation
  if (y_llc.size() != x_llc.size()) {
    stop("x_llc and y_llc must be the same length.");
  }
  if (is_true(any(is_na(x_llc))) || is_true(any(is_na(y_llc)))) {
    stop("Coordinates cannot contain NA values.");
  }
  if (NumericVector::is_na(cellsize) || cellsize <= 0) {
    stop("cellsize must be a positive number.");
  }

  bool do_long = (id_format == "both" || id_format == "long");
  if (do_long && IntegerVector::is_na(epsg)) {
    stop("epsg must be a valid integer code when generating long-format IDs.");
  }

  CharacterVector ids_long(n);
  CharacterVector ids_short(n);

  bool do_short = (id_format == "both" || id_format == "short");
  bool is_ne = (axis_order == "NE");

  char buffer[128];
  long long cs_int = checked_integer(cellsize, "Cell sizes");

  for (int i = 0; i < n; i++) {
    check_interrupt(i);
    double x = x_llc[i];
    double y = y_llc[i];

    if (do_long) {
      long long x_int = checked_integer(x, "Coordinates");
      long long y_int = checked_integer(y, "Coordinates");
      snprintf(buffer, sizeof(buffer), "CRS%dRES%lldmN%lldE%lld", epsg, cs_int,
               y_int, x_int);
      ids_long[i] = buffer;
    }

    if (do_short) {
      long long y_scaled = checked_integer(y / divider, "Coordinates");
      long long x_scaled = checked_integer(x / divider, "Coordinates");

      if (is_ne) {
        snprintf(buffer, sizeof(buffer), "%sN%lldE%lld", size_lbl.c_str(),
                 y_scaled, x_scaled);
      } else {
        snprintf(buffer, sizeof(buffer), "%sE%lldN%lld", size_lbl.c_str(),
                 x_scaled, y_scaled);
      }
      ids_short[i] = buffer;
    }
  }

  return List::create(_["id_long"] = ids_long, _["id_short"] = ids_short);
}

// Helper: Count trailing zeros (integer based)
// Note: This duplicates the logic of .tz_count() in R/utils.R, but is kept
// separate for performance. Calling R functions from within this C++ parser
// would add significant overhead during vectorized ID parsing.
int count_trailing_zeros_cpp(double x) {
  long long val = (long long)x;
  int n = 0;
  if (val == 0)
    return 0;
  while (val % 10 == 0) {
    n++;
    val /= 10;
  }
  return n;
}

// --- Strict ID reader ---------------------------------------------------
// Shared by the parser and the converter, so both accept the same IDs.
// Every function checks a character before moving past it, so an incomplete ID
// can never make the reader run past the end of the string.

struct InspireId {
  int crs; // NA_INTEGER for short IDs
  double cellsize;
  double x;
  double y;
};

// Reads one or more digits. Fails if there are none, or too many to be exact.
static bool read_digits(const char *&p, double &out) {
  if (*p < '0' || *p > '9')
    return false;
  // Counted in whole numbers, so that the limit is checked before rounding
  const unsigned long long limit = (unsigned long long)MAX_EXACT;
  unsigned long long value = 0;
  while (*p >= '0' && *p <= '9') {
    value = value * 10 + (unsigned long long)(*p - '0');
    if (value > limit)
      return false;
    p++;
  }
  out = (double)value;
  return true;
}

// Reads a coordinate. Cells left of or below the origin have a minus sign.
static bool read_coord(const char *&p, double &out) {
  bool negative = (*p == '-');
  if (negative)
    p++;
  if (!read_digits(p, out))
    return false;
  if (negative)
    out = -out;
  return true;
}

// Moves past `text` if the string continues with it
static bool read_text(const char *&p, const char *text) {
  const char *q = p;
  while (*text != '\0') {
    if (*q != *text)
      return false;
    q++;
    text++;
  }
  p = q;
  return true;
}

// CRS{epsg}RES{cellsize}mN{y}E{x}, e.g. CRS3035RES1000mN3000000E4000000
static bool read_long_id(const char *p, InspireId &id) {
  double crs;
  if (!read_text(p, "CRS") || !read_digits(p, crs) || !read_text(p, "RES") ||
      !read_digits(p, id.cellsize) || !read_text(p, "mN") ||
      !read_coord(p, id.y) || !read_text(p, "E") || !read_coord(p, id.x) ||
      *p != '\0')
    return false;
  if (crs < 1 || crs > INT_MAX || id.cellsize < 1 || id.cellsize > INT_MAX)
    return false;
  id.crs = (int)crs;
  return true;
}

// {cellsize}{m|km}N{y}E{x} or {cellsize}{m|km}E{x}N{y}, e.g. 1kmN3000E4000
static bool read_short_id(const char *p, InspireId &id) {
  // Cell size: digits with an optional decimal part, e.g. 1.5km
  double cellsize;
  if (!read_digits(p, cellsize))
    return false;
  if (*p == '.') {
    p++;
    if (*p < '0' || *p > '9')
      return false;
    double scale = 0.1;
    while (*p >= '0' && *p <= '9') {
      cellsize += (*p - '0') * scale;
      scale /= 10.0;
      p++;
    }
  }
  if (read_text(p, "km"))
    cellsize *= 1000.0;
  else if (!read_text(p, "m"))
    return false;

  // Cell sizes are whole metres
  double rounded = std::round(cellsize);
  if (std::fabs(cellsize - rounded) > 1e-6 || rounded < 1 || rounded > INT_MAX)
    return false;
  id.cellsize = rounded;

  if (read_text(p, "N")) {
    if (!read_coord(p, id.y) || !read_text(p, "E") || !read_coord(p, id.x))
      return false;
  } else if (read_text(p, "E")) {
    if (!read_coord(p, id.x) || !read_text(p, "N") || !read_coord(p, id.y))
      return false;
  } else {
    return false;
  }
  if (*p != '\0')
    return false;

  // Short IDs drop the trailing zeros of the cell size from the coordinates
  double multiplier = std::pow(10.0, count_trailing_zeros_cpp(id.cellsize));
  double largest = std::floor(MAX_EXACT / multiplier);
  if (std::fabs(id.x) > largest || std::fabs(id.y) > largest)
    return false;
  id.x *= multiplier;
  id.y *= multiplier;

  id.crs = NA_INTEGER;
  return true;
}

//' Parse INSPIRE IDs to Coordinates (C++ Kernel)
//'
//' @param inspire Character vector of IDs
//' @return DataFrame with columns: crs, cellsize, x, y
//' @keywords internal
// [[Rcpp::export(rng = false)]]
DataFrame parse_inspire_ids_rcpp(CharacterVector inspire) {
  int n = checked_length(inspire.size());

  // Columns
  IntegerVector crs(n, NA_INTEGER);
  NumericVector cellsize(n, NA_REAL);
  NumericVector x(n, NA_REAL);
  NumericVector y(n, NA_REAL);

  for (int i = 0; i < n; i++) {
    check_interrupt(i);
    SEXP s_sexp = STRING_ELT(inspire, i);
    if (s_sexp == NA_STRING)
      continue;

    // Use low-level const char* to avoid std::string allocation and Rcpp
    // overhead
    const char *s = CHAR(s_sexp);

    const char *start = s;
    InspireId id;
    bool ok =
        read_text(start, "CRS") ? read_long_id(s, id) : read_short_id(s, id);
    if (!ok)
      continue; // All fields stay NA

    crs[i] = id.crs;
    cellsize[i] = id.cellsize;
    x[i] = id.x;
    y[i] = id.y;
  }

  // improved return construction
  List ret = List::create(Named("crs") = crs, Named("cellsize") = cellsize,
                          Named("y") = y, Named("x") = x);
  ret.attr("class") = "data.frame";
  ret.attr("row.names") = IntegerVector::create(NA_INTEGER, -n);

  return ret;
}

//' Convert INSPIRE IDs between long and short formats (C++ Kernel)
//'
//' @param ids Character vector of IDs to convert.
//' @param crs Integer EPSG code (used when converting short to long).
//' @param axis_order String "NE" or "EN" (used when converting long to short).
//' @return Character vector of converted IDs.
//' @keywords internal
// [[Rcpp::export(rng = false)]]
CharacterVector convert_inspire_ids_rcpp(CharacterVector ids, int crs,
                                         std::string axis_order) {
  int n = checked_length(ids.size());
  CharacterVector out(n);
  char buffer[128];
  bool is_ne = (axis_order == "NE");

  for (int i = 0; i < n; i++) {
    check_interrupt(i);
    if (CharacterVector::is_na(ids[i])) {
      out[i] = NA_STRING;
      continue;
    }

    // Use low-level const char* for speed
    const char *s = CHAR(STRING_ELT(ids, i));
    const char *start = s;
    InspireId id;

    if (read_text(start, "CRS")) {
      // --- LONG TO SHORT ---
      if (!read_long_id(s, id)) {
        out[i] = NA_STRING;
        continue;
      }

      double divisor = std::pow(10.0, count_trailing_zeros_cpp(id.cellsize));
      if (std::fmod(id.y, divisor) != 0 || std::fmod(id.x, divisor) != 0) {
        stop("The ID '%s' cannot be written as a short ID without losing its "
             "location: for this cell size, short IDs only hold coordinates "
             "that are multiples of %.0f.",
             s, divisor);
      }
      long long y_short = (long long)(id.y / divisor);
      long long x_short = (long long)(id.x / divisor);

      // Same label as in grid generation: 100 -> 100m, 1000 -> 1km,
      // 1500 -> 1.5km
      bool is_km = id.cellsize >= 1000;
      double size = is_km ? id.cellsize / 1000.0 : id.cellsize;
      const char *unit = is_km ? "km" : "m";

      if (is_ne) {
        snprintf(buffer, sizeof(buffer), "%.15g%sN%lldE%lld", size, unit,
                 y_short, x_short);
      } else {
        snprintf(buffer, sizeof(buffer), "%.15g%sE%lldN%lld", size, unit,
                 x_short, y_short);
      }
      out[i] = buffer;

    } else {
      // --- SHORT TO LONG ---
      if (!read_short_id(s, id)) {
        out[i] = NA_STRING;
        continue;
      }
      if (crs == NA_INTEGER) {
        stop("crs must be a valid EPSG code when converting short IDs to long "
             "IDs.");
      }

      snprintf(buffer, sizeof(buffer), "CRS%dRES%lldmN%lldE%lld", crs,
               (long long)id.cellsize, (long long)id.y, (long long)id.x);
      out[i] = buffer;
    }
  }
  return out;
}
