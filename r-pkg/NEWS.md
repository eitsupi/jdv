# jdv (development version)

- Arrow Table, RecordBatch, and RecordBatchReader objects open in the sequential
  viewer without the nanoarrow package. RecordBatch objects previously opened in
  the tree view.

- Polars DataFrames open in the sequential viewer without the nanoarrow package.
  Polars Series also open there as one-column tables; they previously opened in
  the tree view.

- Arrow Datasets, Arrow dplyr queries, and Polars LazyFrames open in the
  sequential viewer. Their query starts running when the view is opened, and
  rows are read as the viewer loads more pages.

# jdv 0.1.0

- Initial release.
