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
