# jdv (development version)

- New `jdv_rpc_response()` lets an embedding host, such as a Jupyter kernel
  extension, receive binary responses. It returns the JSON response header and
  the raw Arrow IPC body of a `stream/next` page, which `jdv_rpc()` cannot
  return.
- `jdv_connection()` now reports the `session` id of the current session, as
  sent in its `hello`. A host can use it to tell whether the session it started
  is still the current one.
- A `stream/next` page is no longer lost when the warnings raised while reading
  it do not fit in the response header. The warnings are replaced by a short
  note, and the page is returned. This also applies to the built-in viewer.
- The resource tree can now check that a selection still matches the listing
  it came from. A host that asks for a checked listing receives a token with
  each page and passes it back to continue the listing or open an item; an
  observed change makes the request fail as stale instead of opening a
  different object. A host that controls evaluation can also expire all
  checked listings after each evaluation. Hosts that do not ask for checked
  listings receive the same responses as before.
- Watching the global environment for the resource tree is much cheaper. After
  each top-level command R used to describe every variable again, which took
  about a second with 10,000 variables; it now reuses the description of a
  variable whose type, length and read state (and, for a plain data frame, its
  row and column counts) are unchanged, and describes again only the others,
  such as objects with a class. What is reported as a change is unchanged.
- The resource tree now lists what is inside a variable: the elements of lists
  (including the columns of data frames), pairlists, and expressions, the
  bindings of environments, and the slots of S4 objects, down to 32 levels.
  Nothing is evaluated and no method of the listed classes is called. Each
  entry also carries the stored `length` and `dim` when they are cheap to read.
  A node below a variable opens as its own view, titled like `x$a` or
  `x[[2]]`, which does not follow the variable.
- The resource tree lists Arrow tables and record batches and Polars data
  frames as tables with their rows and columns from `dim()`, and Polars series
  with their length. Arrow datasets and queries show their column count from
  `names()` without running a scan or the query, and Arrow readers show their
  columns from `dim()`. Polars lazy frames are listed as tables by class
  alone, without resolving their schema. None of these is expanded into its
  internals.

# jdv 0.1.1

- `jdv_view()` now supports objects from the arrow and polars packages without
  requiring nanoarrow. This includes Arrow tables, record batches, and record
  batch readers (#2), Polars data frames and series (#3), and Arrow datasets,
  Arrow-backed dplyr queries, and Polars lazy frames (#4).

# jdv 0.1.0

- Initial release.
