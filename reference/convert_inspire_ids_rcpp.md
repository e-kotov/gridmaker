# Convert INSPIRE IDs between long and short formats (C++ Kernel)

Convert INSPIRE IDs between long and short formats (C++ Kernel)

## Usage

``` r
convert_inspire_ids_rcpp(ids, crs, axis_order)
```

## Arguments

- ids:

  Character vector of IDs to convert.

- crs:

  Integer EPSG code (used when converting short to long).

- axis_order:

  String "NE" or "EN" (used when converting long to short).

## Value

Character vector of converted IDs.
