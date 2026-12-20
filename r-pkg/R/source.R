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

# Cheap shapes of tabular objects, shared by the views and the resource tree.
#
# jdv_source() decides how an object opens once the user chose it, and the
# grid it opens may then read the whole object. A listing such as the resource
# tree describes every object without the user choosing any, so it must not
# run a query or read data. .jdv_source_shape() is that description: it reads
# stored attributes of base R objects without dispatching, and for the
# classes of other packages that jdv opens as grids it calls those packages'
# public dim(), names() or length() methods, only when the package is already
# loaded. Those methods read metadata or resolve a schema, which for a lazy
# Polars frame over files may read file metadata. They are dispatched as
# usual, so the first-class check below keeps out subclasses defined
# elsewhere but cannot prove where a method comes from.

# The tabular classes of other packages that jdv_source() opens as grids.
# `classes` are the classes with a jdv_source() method and `also` are the
# package's own subclasses of them. `shape` returns rows and columns, where
# the rows may be NA when they are unknown without running the object, and
# `length` returns the length of a column-like object. Both use only the
# package's public dim(), names() and length() methods. An entry with
# neither is described by class alone.
.jdv_source_foreign_tables <- list(
  list(
    package = "arrow",
    classes = c("Table", "RecordBatch"),
    kind = "table",
    shape = function(x) dim(x)
  ),
  list(
    package = "arrow",
    # A reader reports NA rows and its schema's columns without reading.
    classes = "RecordBatchReader",
    also = "RecordBatchStreamReader",
    kind = "table",
    shape = function(x) dim(x)
  ),
  list(
    package = "arrow",
    classes = c("Dataset", "arrow_dplyr_query"),
    also = c("FileSystemDataset", "InMemoryDataset", "UnionDataset"),
    kind = "table",
    # TODO: Use dim() once it no longer runs a scan or a query to count the
    # rows of a dataset or a query (https://github.com/apache/arrow/issues/55969).
    # Until then the columns are counted from names(), which reads the schema,
    # and the rows are unknown.
    shape = function(x) c(NA, length(names(x)))
  ),
  list(
    package = "nanoarrow",
    classes = "nanoarrow_array_stream",
    kind = "table"
  ),
  list(
    package = "polars",
    classes = c("polars_data_frame", "polars_lazy_frame"),
    kind = "table",
    # A lazy frame reports NA rows. It resolves its schema, which does not run
    # the query but may read the metadata of the files it scans.
    shape = function(x) dim(x)
  ),
  list(
    package = "polars",
    classes = "polars_series",
    kind = "value",
    length = function(x) length(x)
  )
)

# The entry of .jdv_source_foreign_tables for `info`, or NULL. Recognizing an
# object calls nothing. An entry whose methods are called matches only the
# package's own classes as the first class, so a subclass defined elsewhere
# cannot put its own method in their place; an entry described by class
# alone also matches subclasses. A package that is not loaded is never
# loaded for this.
.jdv_source_foreign <- function(info) {
  for (entry in .jdv_source_foreign_tables) {
    calls <- !is.null(entry$shape) || !is.null(entry$length)
    matched <- if (calls) {
      length(info$class) && info$class[[1L]] %in% c(entry$classes, entry$also)
    } else {
      any(entry$classes %in% info$class)
    }
    if (matched && isNamespaceLoaded(entry$package)) {
      return(entry)
    }
  }
  NULL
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
    rows <- tryCatch(.row_names_info(x, 2L), error = function(error) NA)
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

# The cheap description of `x`: NULL for an object that is not tabular, or a
# list with `kind` ("table" or "value"), `dim` (rows and columns, or NULL when
# unknown), `length` (or NULL), and `foreign` (TRUE for an object of another
# package, whose internals are not useful to list).
.jdv_source_shape <- function(x, info = .jdv_tree_info(x)) {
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
  dims <- if (!is.null(entry$shape)) {
    tryCatch(
      .jdv_source_counts(entry$shape(x), 2L, unknown_first = TRUE),
      error = function(error) NULL
    )
  }
  size <- if (!is.null(entry$length)) {
    tryCatch(
      .jdv_source_counts(entry$length(x), 1L),
      error = function(error) NULL
    )
  }
  list(kind = entry$kind, dim = dims, length = size, foreign = TRUE)
}
