# Generate Grid Polygons and IDs (C++ Kernel)

Creates the geometry (sfc compatible list of matrices) and INSPIRE IDs
in a single pass for maximum efficiency.

## Usage

``` r
grid_worker_rcpp(
  x_llc,
  y_llc,
  cellsize,
  epsg,
  size_lbl,
  divider,
  axis_order,
  id_format,
  generate_ids = TRUE
)
```

## Arguments

- x_llc:

  Numeric vector of X coordinates (bottom-left)

- y_llc:

  Numeric vector of Y coordinates (bottom-left)

- cellsize:

  Grid resolution in meters

- epsg:

  EPSG code (e.g. 3035)

- size_lbl:

  Label for short ID (e.g. "1km" or "100m")

- divider:

  Divisor for short ID coordinates

- axis_order:

  "NE" or "EN"

- id_format:

  "both", "long", "short", "none"

- generate_ids:

  Logical. If FALSE, only geometry is generated.

## Value

List containing geometry and IDs
