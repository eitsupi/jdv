# jdv (development version)

- Listing a data frame with malformed row names no longer triggers undefined
  behavior in R, which sanitizers reported.
- `jdv_binding()` is faster when called for many variables. It no longer
  compares R versions on each call, which could evaluate active bindings such
  as `Ops.R_system_version` in the global environment (#36).
- When listing Arrow and Polars objects, jdv now checks for more method names in
  the global environment. For example, if `$.Table` is bound there, Arrow Tables
  are listed without a size and the binding is not evaluated.

# jdv 0.1.2

## New features

- `jdv_view()` and `jdv_register()` gain a `display` argument with four options:
  `"auto"` (the default), `"tree"`, `"object"`, and `"print"`. Hosts and the
  built-in viewer can also select the display mode (#23).
- In supported hosts, functions, symbols, calls, formulas, and classless
  external pointers, weak references, and byte code now open as object views.
  These snapshots show code, a primitive's name, or the type without
  evaluating the value or calling its methods (#19).
- Hosts can declare which views they support via `jdv_connect(host = ...)`,
  the new `jdv_session_start()`, or the viewer discovery file (#18).
- New `jdv_rpc_response()` lets embedded hosts receive both the JSON header
  and the binary Arrow IPC body of a `stream/next` response (#9).
- `jdv_connection()` now reports the current session ID in `session` (#9).

## Resource tree

- You can now browse nested values, including data frame columns, list
  elements, environment bindings, and S4 slots. Opening a child creates a
  snapshot that doesn't follow later assignments to the variable (#11).
- The tree now shows available dimensions or lengths for Arrow and Polars
  objects without scanning datasets, running queries, or expanding object
  internals. It calls no method for an object that only shares a class name,
  or when the global environment binds a method of the same name (#12, #33).
- Function summaries now show arguments and defaults when available (#27).
- Hosts can request checked listings to detect stale selections before
  opening an item or fetching another page (#10).
- Hosts can pass `track: false` to `resources/open` to open the current value
  without following later assignments to the variable (#26).
- Watching the global environment is now faster because the tree reuses
  descriptions of many unchanged variables (#15, #31).

## Bug fixes and other changes

- `stream/next` now returns the page even when warnings are too long for
  the response header. A short note replaces the warnings (#9).
- The bundled nanoarrow C library has been updated to 0.10.0 (#8).

# jdv 0.1.1

- `jdv_view()` now supports objects from the arrow and polars packages without
  requiring nanoarrow. This includes Arrow tables, record batches, and record
  batch readers (#2), Polars data frames and series (#3), and Arrow datasets,
  Arrow-backed dplyr queries, and Polars lazy frames (#4).

# jdv 0.1.0

- Initial release.
