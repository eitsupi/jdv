# jdv (development version)

- New `jdv_rpc_response()` lets an embedding host, such as a Jupyter kernel
  extension, receive binary responses. It returns the JSON response header and
  the raw Arrow IPC body of a `stream/next` page, which `jdv_rpc()` cannot
  return.
- `jdv_connection()` now reports the `session` id of the current session, as
  sent in its `hello`. A host can use it to tell whether the session it started
  is still the current one.

# jdv 0.1.1

- `jdv_view()` now supports objects from the arrow and polars packages without
  requiring nanoarrow. This includes Arrow tables, record batches, and record
  batch readers (#2), Polars data frames and series (#3), and Arrow datasets,
  Arrow-backed dplyr queries, and Polars lazy frames (#4).

# jdv 0.1.0

- Initial release.
