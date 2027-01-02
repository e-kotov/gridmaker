# Changelog

## gridmaker 0.1.0

- Initial version with basic grid generation functionality.
- **Faster vector grids:** `sf_polygons` and INSPIRE IDs are now created
  in C++. Installing from source therefore needs a compiler. `sfheaders`
  is optional and only needed for the old polygon code,
  `vector_grid_backend = "sfheaders"`.
- **Short IDs from
  [`inspire_id_from_coords()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_coords.md)
  have changed** for cell sizes that are not a power of ten, such as 250
  m, 5 km or 25 km. They now follow the same rule as
  [`inspire_grid()`](http://www.ekotov.pro/gridmaker/reference/inspire_grid.md):
  the 5 km cell at N 5000, E 10000 is `5kmN5E10`, not `5kmN1E2`. Before,
  reading such an ID back gave the wrong place. Short IDs saved from the
  old version have to be created again from the coordinates.
- [`inspire_id_to_coords()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_coords.md)
  and
  [`inspire_grid_from_ids()`](http://www.ekotov.pro/gridmaker/reference/inspire_grid.md)
  warn about IDs that do not fit the standard grid, such as `5kmN1E2`:
  the corners of 5 km cells are multiples of 5000 m. This finds many of
  the wrong short IDs saved from the old version, but not those that
  happen to be another cell of the grid. The results stay the same.
- [`inspire_id_from_coords()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_coords.md)
  now also accepts plain `sfc` geometries, as its help says. The help of
  [`inspire_id_to_coords()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_coords.md)
  now says correctly that it returns lower-left corners.
- [`inspire_id_format()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_format.md)
  and
  [`inspire_id_to_coords()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_coords.md)
  accept only complete, well-formed IDs, including negative coordinates.
  Malformed and missing IDs give `NA` in
  [`inspire_id_format()`](http://www.ekotov.pro/gridmaker/reference/inspire_id_format.md).
  A long ID that has no exact short form is an error.
- Long IDs need a CRS with an EPSG code. Grids in other projected CRSs
  can use `id_format = "short"` or `"none"`.
- Clipped grids are the same in memory, on disk and in parallel. Rasters
  on disk now also transform the input to the CRS of the grid before
  clipping. Before, `sf_points` were clipped by point instead of by cell
  when written to disk or created in parallel, and clipped data frames
  failed there.
- A raster that could not be written completely is now an error. Before,
  GDAL’s messages were only shown as warnings.
- New argument `build_spatial_index` to skip the spatial index of
  GeoPackage files.
- An existing output file is replaced only when the new one is complete.
  If anything goes wrong, it stays as it was. An existing folder is
  never replaced. While writing, the disk needs room for both files. A
  grid without cells no longer deletes the existing file but gives an
  error.
- **Performance optimizations based on multi-resolution benchmarks
  (50m-1000m cell sizes):**
  - Refined adaptive worker scaling: \<50k cells use max 4 workers,
    \<500k cells use max 8 workers, \<2M cells use max 16 workers. This
    minimizes parallelization overhead which can reduce performance by
    up to 50% on small grids.
  - Benchmarks show 8 workers provide optimal performance for most grid
    sizes (50m-500m cells).
  - Default `tile_multiplier` set to 1, as benchmarks show `tile_mult=2`
    consistently reduces performance (e.g., 50m cells: 1.97x speedup
    with mult=1 vs 1.47x with mult=2).
  - Added user-facing warnings when \>32 workers are configured
    (performance typically decreases due to overhead) or when
    `tile_multiplier > 1` is set.
- **Bug fix:** writing a grid to disk in parallel now stops with an
  error when a chunk cannot be created or written. Before, the error was
  only printed and the function returned as if it had succeeded, which
  could leave an incomplete file. An incomplete file is now removed; on
  Windows, a raster can only be deleted after R has quit.
