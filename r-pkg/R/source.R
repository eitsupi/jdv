#' @noRd
jdv_source <- function(x, ...) {
  dispatch <- x
  # A classed matrix or data.frame without the base class is dispatched through
  # a placeholder carrying the class vector plus the base class. The placeholder
  # is an integer vector because R rejects some classes on a list (for example
  # "factor").
  if (is.matrix(x) && !inherits(x, "matrix")) {
    dispatch <- structure(integer(), class = c(class(x), "matrix"))
  } else if (is.data.frame(x) && !inherits(x, "data.frame")) {
    dispatch <- structure(integer(), class = c(class(x), "data.frame"))
  }
  UseMethod("jdv_source", dispatch)
}

# Keep the original object intact. The grid adapter gives registration a stable
# source boundary without changing column extraction or subsetting behavior.
.jdv_grid_source <- function(x) {
  structure(list(kind = "grid", data = x), class = "jdv_grid_source")
}

#' @exportS3Method jdv_source data.frame
jdv_source.data.frame <- function(x, ...) {
  .jdv_grid_source(x)
}

#' @exportS3Method jdv_source matrix
jdv_source.matrix <- function(x, ...) {
  .jdv_grid_source(x)
}

.jdv_stream_source <- function(x) {
  structure(
    list(kind = "grid", access = "sequential", data = x),
    class = "jdv_sequential_source"
  )
}

#' @exportS3Method jdv_source Table
jdv_source.Table <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source RecordBatch
jdv_source.RecordBatch <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source RecordBatchReader
jdv_source.RecordBatchReader <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source nanoarrow_array_stream
jdv_source.nanoarrow_array_stream <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source polars_data_frame
jdv_source.polars_data_frame <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source Dataset
jdv_source.Dataset <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source arrow_dplyr_query
jdv_source.arrow_dplyr_query <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source polars_lazy_frame
jdv_source.polars_lazy_frame <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source polars_series
jdv_source.polars_series <- function(x, ...) {
  .jdv_stream_source(x)
}

#' @exportS3Method jdv_source default
jdv_source.default <- function(x, ...) {
  structure(list(kind = "tree", data = x), class = "jdv_tree_source")
}

# Sizes of tabular objects for listings such as the resource tree.
#
# An object reaches the user in two ways, at two different costs.
#
# - Opening: jdv_source() decides how an object opens once the user chose
#   it, and the view it opens may compute whatever it needs. A sequential
#   grid of an Arrow or Polars object, for example, starts the stream and
#   takes its columns from the schema of that stream, which can run a query.
# - Listing: the resource tree describes every binding without the user
#   choosing any, after every top-level command while a host is subscribed
#   to changes. A listing may therefore only read what an object already
#   stores. A size that would have to be computed is left out, even when
#   computing it is usually fast or the package caches it afterwards,
#   because the first computation would fall on a command that never asked
#   for it.
#
# The two share the set of classes, which a test keeps equal to the
# jdv_source() methods, and how they are classified (a table, a value), but
# not how their size is obtained: the listing reads stored metadata and the
# view reads the stream it opened. A listing can therefore show no columns
# where the opened view shows some, and a known row count where a sequential
# grid reports `nrow: null`; neither means the object changed.
#
# .jdv_source_listing_shape() gives that listing description. For base R
# objects it reads stored attributes without dispatching on the class. For
# the classes of other packages it calls their public dim(), names() or
# length() methods, only when the package is already loaded and only where
# the method returns metadata that the object stored when it was created.
# Before calling one, .jdv_source_foreign() requires the first class to be
# one of the package's own classes and, where the package gives its objects
# a common base class, that base class too, so a subclass defined elsewhere
# or an unrelated class of the same name is not mistaken for one. Looking up
# the method can itself run code: S3 dispatch reads the global environment
# first, and an active binding there named like a candidate method is
# evaluated by the lookup. So the call is skipped, and the size left out,
# when the global environment binds `<generic>.<class>` for any class of the
# object or `default`, or when that cannot be checked. The same goes for the
# generics that the package's method uses in turn to read the fields of the
# object, such as `$`. Past the global environment, dispatch skips the attached
# environments and goes to the registered methods. The methods are still
# dispatched as usual, so this does not prove where a method comes from:
# methods registered in place of the package's, an object that imitates the
# class attribute exactly, and the methods that the package's method calls in
# turn on objects of other classes (such as names.Schema() from
# names.Dataset()) can still run other code.

# The tabular classes of other packages that jdv_source() opens as grids.
# `classes` are the classes with a jdv_source() method and `also` are the
# package's own subclasses of them. `requires`, if given, is a class that the
# package's objects of these classes always inherit. `generic` is the generic
# that `stored_dim` or `stored_length` calls on the object, and any the
# package's method calls beyond .jdv_source_field_generics, whose candidate
# methods are checked first; an entry that calls a method must name it, since
# an entry without one is not checked. `stored_dim` returns rows and columns,
# where the rows may be NA when the object does not store them, and
# `stored_length` returns the length of a column-like object. Each comment
# says why the value is stored rather than computed. An entry with neither
# is described by class alone.
.jdv_source_foreign_tables <- list(
  list(
    package = "arrow",
    classes = c("Table", "RecordBatch"),
    kind = "table",
    requires = "ArrowObject",
    generic = "dim",
    # A Table or RecordBatch is materialized: dim() returns the row and
    # column counts held by the C++ object.
    stored_dim = function(x) dim(x)
  ),
  list(
    package = "arrow",
    classes = "RecordBatchReader",
    also = "RecordBatchStreamReader",
    kind = "table",
    requires = "ArrowObject",
    generic = "dim",
    # A reader holds its schema from when it was created, and dim() returns
    # NA rows and the length of that schema without reading a batch.
    stored_dim = function(x) dim(x)
  ),
  list(
    package = "arrow",
    classes = "Dataset",
    also = c("FileSystemDataset", "InMemoryDataset", "UnionDataset"),
    kind = "table",
    requires = "ArrowObject",
    generic = "names",
    # A dataset already holds the schema that open_dataset() discovered or
    # was given, and names() returns names(x$schema), so counting the columns
    # reads only what was stored when the object was made.
    #
    # TODO: Use dim() once it no longer runs a scan to count the rows of a
    # dataset (https://github.com/apache/arrow/issues/55969). Until then the
    # rows are unknown.
    stored_dim = function(x) c(NA, length(names(x)))
  ),
  list(
    package = "arrow",
    # A query is an S3 list, not an R6 object, so it has no base class to
    # require.
    classes = "arrow_dplyr_query",
    kind = "table",
    generic = "names",
    # Each dplyr verb records the result columns of a query in
    # `selected_columns`, and names() returns names(x$selected_columns), so
    # counting the columns reads only what was stored when the query was
    # made.
    #
    # TODO: Use dim() once it no longer runs the query to count its rows
    # (https://github.com/apache/arrow/issues/55969). Until then the rows are
    # unknown.
    stored_dim = function(x) c(NA, length(names(x)))
  ),
  list(
    package = "nanoarrow",
    classes = "nanoarrow_array_stream",
    # Reading the schema of a stream may wait on its producer.
    kind = "table"
  ),
  list(
    package = "polars",
    classes = "polars_data_frame",
    kind = "table",
    requires = "polars_object",
    # `$` on a Polars object calls names() on its table of methods, which has
    # the class `polars_object` too.
    generic = c("dim", "names"),
    # A DataFrame is materialized: dim() returns its stored height and width.
    stored_dim = function(x) dim(x)
  ),
  list(
    package = "polars",
    # Unlike those Arrow objects, a LazyFrame may resolve its schema only when
    # it is first asked for, with collect_schema(), which dim() calls. For a
    # scan, that can infer the schema of a CSV file from its rows or wait on
    # remote storage; in a local test with infer_schema_length = NULL on a
    # two-million-row CSV it took 0.7 seconds, and a second call on the same
    # frame took none. However the result is cached, a first call would fall
    # on the listing after the command that made the frame, whether or not
    # the user ever opens it. So a lazy frame is described by class alone,
    # without even its columns; its columns appear once it is opened.
    classes = "polars_lazy_frame",
    kind = "table"
  ),
  list(
    package = "polars",
    classes = "polars_series",
    kind = "value",
    requires = "polars_object",
    generic = c("length", "names"),
    # A Series is materialized: length() returns its stored length.
    stored_length = function(x) length(x)
  )
)

# The entry of .jdv_source_foreign_tables for `info`, or NULL. Recognizing an
# object calls nothing. An entry whose methods are called matches only the
# package's own classes as the first class, and only when the object also
# inherits the entry's base class, so a subclass defined elsewhere cannot put
# its own method in their place and an unrelated class of the same name is
# not taken for one; an entry described by class alone also matches
# subclasses. A package that is not loaded is never loaded for this.
.jdv_source_foreign <- function(info) {
  for (entry in .jdv_source_foreign_tables) {
    calls <- !is.null(entry$stored_dim) || !is.null(entry$stored_length)
    matched <- if (calls) {
      length(info$class) &&
        info$class[[1L]] %in% c(entry$classes, entry$also) &&
        (is.null(entry$requires) || entry$requires %in% info$class)
    } else {
      any(entry$classes %in% info$class)
    }
    if (matched && isNamespaceLoaded(entry$package)) {
      return(entry)
    }
  }
  NULL
}

# The generics that the methods of these packages use to read the fields of an
# object, checked for every entry that calls a method.
.jdv_source_field_generics <- c("$", "[[")

# Whether looking up a method of any of `generics` for an object of `classes`
# could evaluate a binding in the global environment, which S3 dispatch reads
# before the package's registered methods: TRUE when the global environment
# binds `<generic>.<class>` for any of the classes or `default`, or when that
# cannot be checked, for example for a name too long to be a variable name.
# exists() does not evaluate the binding it finds. Dispatch skips the
# attached environments after the global environment, and the S3 registry is
# not checked.
.jdv_source_method_bound <- function(generics, classes) {
  tryCatch(
    {
      candidates <- outer(generics, c(classes, "default"), paste, sep = ".")
      any(vapply(
        candidates,
        exists,
        logical(1L),
        envir = globalenv(),
        inherits = FALSE
      ))
    },
    error = function(error) TRUE
  )
}

# Plain non-negative whole numbers as doubles, or NULL. With
# `unknown_first`, the first value may be NA, for rows that are not known.
.jdv_source_counts <- function(values, n, unknown_first = FALSE) {
  if (
    !typeof(values) %in% c("integer", "double") ||
      is.object(values) ||
      length(values) != n
  ) {
    return(NULL)
  }
  values <- as.double(values)
  known <- if (unknown_first && is.na(values[[1L]])) values[-1L] else values
  if (
    anyNA(known) ||
      any(!is.finite(known)) ||
      any(known < 0) ||
      any(known != floor(known)) ||
      any(known > 2^53 - 1)
  ) {
    return(NULL)
  }
  values
}

# The stored dimensions of a base R value, or NULL: the rows and columns of a
# data frame from its row names and stored length, and otherwise a plain
# `dim` attribute. dim() and nrow() are not called, since a class can
# override them, and an ALTREP, classed or very long `dim` is left out rather
# than read.
.jdv_source_stored_dim <- function(x, info = .jdv_tree_info(x)) {
  if ("data.frame" %in% info$class && identical(info$type, "list")) {
    # Type 1 is the stored count, negative for automatic row names. Type 2
    # takes abs() of it in C, which is undefined for the malformed c(NA, NA).
    rows <- tryCatch(.row_names_info(x, 1L), error = function(error) NA)
    if (length(rows) == 1L && !is.na(rows)) {
      return(as.double(c(abs(rows), info$length)))
    }
    return(NULL)
  }
  if (isTRUE(info$is_array)) {
    dims <- attr(x, "dim", exact = TRUE)
    if (is.integer(dims) && !is.object(dims)) {
      dims_info <- .jdv_tree_info(dims)
      if (!isTRUE(dims_info$altrep) && dims_info$length <= 32) {
        return(.jdv_source_counts(dims, length(dims)))
      }
    }
  }
  NULL
}

# The listing description of `x`, from stored metadata only: NULL for an
# object that is not tabular, or a list with `kind` ("table" or "value"),
# `dim` (rows and columns, the rows possibly NA, or NULL when not stored),
# `length` (or NULL), and `foreign` (TRUE for an object of another package,
# whose internals are not useful to list).
.jdv_source_listing_shape <- function(x, info = .jdv_tree_info(x)) {
  if (!identical(info$type, "s4")) {
    if ("data.frame" %in% info$class && identical(info$type, "list")) {
      return(list(
        kind = "table",
        dim = .jdv_source_stored_dim(x, info),
        length = NULL,
        foreign = FALSE
      ))
    }
    if (isTRUE(info$is_matrix) && info$type %in% .jdv_tree_atomic_types) {
      return(list(
        kind = "table",
        dim = .jdv_source_stored_dim(x, info),
        length = NULL,
        foreign = FALSE
      ))
    }
  }
  entry <- .jdv_source_foreign(info)
  if (is.null(entry)) {
    return(NULL)
  }
  # The object is still listed as a table of its package, without a size,
  # when its method cannot be looked up safely.
  if (
    !is.null(entry$generic) &&
      .jdv_source_method_bound(
        c(entry$generic, .jdv_source_field_generics),
        info$class
      )
  ) {
    return(list(kind = entry$kind, dim = NULL, length = NULL, foreign = TRUE))
  }
  dims <- if (!is.null(entry$stored_dim)) {
    tryCatch(
      .jdv_source_counts(entry$stored_dim(x), 2L, unknown_first = TRUE),
      error = function(error) NULL
    )
  }
  size <- if (!is.null(entry$stored_length)) {
    tryCatch(
      .jdv_source_counts(entry$stored_length(x), 1L),
      error = function(error) NULL
    )
  }
  list(kind = entry$kind, dim = dims, length = size, foreign = TRUE)
}
