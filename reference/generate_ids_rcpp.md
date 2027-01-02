# Generate INSPIRE IDs Only (C++ Kernel)

Efficiently generates INSPIRE IDs for a set of coordinates.

## Usage

``` r
generate_ids_rcpp(
  x_llc,
  y_llc,
  cellsize,
  epsg,
  size_lbl,
  divider,
  axis_order,
  id_format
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

  EPSG code

- size_lbl:

  Label for short ID

- divider:

  Divisor for short ID coordinates

- axis_order:

  "NE" or "EN"

- id_format:

  "both", "long", "short"

## Value

List containing IDs
