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
# tree describes every object without the user choosing any, so it may only
# use what can be read in constant time without running a query or a method
# that a class can override. .jdv_source_shape() is that description: it
# reads stored attributes of base R objects, and for the classes of other
# packages that jdv opens as grids it uses those packages' own accessors, only
# when the package is already loaded. It never loads a package and never
# dispatches on the class, so a user-defined method cannot run.

# The tabular classes of other packages that jdv_source() opens as grids. An
# entry with `shape` returns rows and columns from metadata; one with `length`
# returns the length of a column-like object; one with neither is lazy (a
# query, a dataset or a stream), whose row count is unknown until it runs.
.jdv_source_foreign_tables <- list(
  list(
    package = "arrow",
    classes = c("Table", "RecordBatch"),
    kind = "table",
    shape = function(x) c(x$num_rows, x$num_columns)
  ),
  list(
    package = "arrow",
    classes = c("Dataset", "arrow_dplyr_query", "RecordBatchReader"),
    kind = "table"
  ),
  list(
    package = "nanoarrow",
    classes = "nanoarrow_array_stream",
    kind = "table"
  ),
  list(
    package = "polars",
    classes = "polars_data_frame",
    kind = "table",
    shape = function(x) c(x$height, x$width)
  ),
  list(package = "polars", classes = "polars_lazy_frame", kind = "table"),
  list(
    package = "polars",
    classes = "polars_series",
    kind = "value",
    length = function(x) x$len()
  )
)

# Plain non-negative whole numbers, or NULL.
.jdv_source_counts <- function(values, n) {
  if (
    !typeof(values) %in% c("integer", "double") ||
      is.object(values) ||
      length(values) != n ||
      anyNA(values) ||
      any(!is.finite(values)) ||
      any(values < 0) ||
      any(values != floor(values)) ||
      any(values > 2^53 - 1)
  ) {
    return(NULL)
  }
  as.double(values)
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
  for (entry in .jdv_source_foreign_tables) {
    # An entry whose accessor is called matches only the package's own class,
    # not a subclass, which could override the accessor. A lazy entry calls
    # nothing, so it also matches subclasses such as FileSystemDataset.
    calls <- !is.null(entry$shape) || !is.null(entry$length)
    matched <- if (calls) {
      length(info$class) && info$class[[1L]] %in% entry$classes
    } else {
      any(entry$classes %in% info$class)
    }
    if (!matched || !isNamespaceLoaded(entry$package)) {
      next
    }
    dims <- if (!is.null(entry$shape)) {
      tryCatch(
        .jdv_source_counts(entry$shape(x), 2L),
        error = function(error) NULL
      )
    }
    size <- if (!is.null(entry$length)) {
      tryCatch(
        .jdv_source_counts(entry$length(x), 1L),
        error = function(error) NULL
      )
    }
    return(list(kind = entry$kind, dim = dims, length = size, foreign = TRUE))
  }
  NULL
}
