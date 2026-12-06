# jdv (development version)

# jdv 0.1.1

- `jdv_view()` now supports objects from the arrow and polars packages without
  requiring nanoarrow. This includes Arrow tables, record batches, and record
  batch readers (#2), Polars data frames and series (#3), and Arrow datasets,
  Arrow-backed dplyr queries, and Polars lazy frames (#4).

# jdv 0.1.0

- Initial release.
