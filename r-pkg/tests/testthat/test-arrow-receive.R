fetch_arrow_page <- function(view, max_rows = 2) {
  response <- .jdv_rpc_internal(
    .jdv_json_encode(list(
      id = "receive",
      method = "stream/next",
      params = list(view = view$id, generation = 1, max_rows = max_rows)
    )),
    allow_binary = TRUE
  )
  expect_s3_class(response, "jdv_binary_packet")
  list(
    result = .jdv_json_parse(response$header)$result,
    data = as.data.frame(arrow::read_ipc_stream(response$payload))
  )
}

test_that("arrow producers are read to the end without nanoarrow", {
  skip_if_not_installed("arrow")
  local_mocked_bindings(
    .jdv_is_installed = function(package) package != "nanoarrow",
    .package = "jdv"
  )
  table <- arrow::arrow_table(id = 1:3, label = c("a", "b", "c"))
  objects <- list(
    table = table,
    record_batch = arrow::record_batch(id = 1:3, label = c("a", "b", "c")),
    reader = arrow::as_record_batch_reader(table)
  )
  for (name in names(objects)) {
    expect_identical(jdv_source(objects[[name]])$access, "sequential")
    view <- register_view(objects[[name]])
    # The reader made from a table is referenced only by the exported stream.
    gc()
    pages <- list()
    repeat {
      page <- fetch_arrow_page(view)
      pages[[length(pages) + 1L]] <- page$data
      if (page$result$done || length(pages) > 3L) break
    }
    expect_identical(nrow(pages[[1L]]), 2L, label = name)
    rows <- do.call(rbind, pages)
    expect_identical(rows$id, 1:3, label = name)
    expect_identical(rows$label, c("a", "b", "c"), label = name)
    expect_true(page$result$done, label = name)
    .jdv_close_internal(view$id)
  }
  expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
})

read_arrow_view <- function(view) {
  pages <- list()
  repeat {
    page <- fetch_arrow_page(view)
    pages[[length(pages) + 1L]] <- page$data
    if (page$result$done || length(pages) > 3L) break
  }
  expect_true(page$result$done)
  do.call(rbind, pages)
}

test_that(
  "Polars data frames and series are read to the end without nanoarrow",
  {
    skip_if_not_installed("polars")
    skip_if_not_installed("arrow")
    local_mocked_bindings(
      .jdv_is_installed = function(package) {
        package != "nanoarrow" && requireNamespace(package, quietly = TRUE)
      },
      .package = "jdv"
    )
    objects <- list(
      frame = polars::pl$DataFrame(id = 1:3, label = c("a", "b", "c")),
      series = polars::as_polars_series(c("a", "b", "c"), "label")
    )
    expected <- list(
      frame = list(id = 1:3, label = c("a", "b", "c")),
      series = list(label = c("a", "b", "c"))
    )
    for (name in names(objects)) {
      expect_identical(jdv_source(objects[[name]])$access, "sequential")
      view <- register_view(objects[[name]])
      # The struct Series made for export is referenced only by the stream.
      gc()
      rows <- read_arrow_view(view)
      expect_identical(as.list(rows), expected[[name]], label = name)
      .jdv_close_internal(view$id)
    }
    expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
  }
)

test_that("an unavailable producer package is reported as unsupported", {
  local_mocked_bindings(
    .jdv_is_installed = function(package) FALSE,
    .package = "jdv"
  )
  arrow_object <- structure(list(), class = c("Table", "ArrowTabular"))
  expect_snapshot(error = TRUE, .jdv_sequential_acquire(arrow_object))
  stream_object <- structure(list(), class = "nanoarrow_array_stream")
  expect_snapshot(error = TRUE, .jdv_sequential_acquire(stream_object))
  polars_object <- structure(list(), class = "polars_data_frame")
  expect_snapshot(error = TRUE, .jdv_sequential_acquire(polars_object))
})

test_that("Arrow datasets and dplyr queries run when they are registered", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("dplyr")
  local_mocked_bindings(
    .jdv_is_installed = function(package) {
      package != "nanoarrow" && requireNamespace(package, quietly = TRUE)
    },
    .package = "jdv"
  )
  path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(data.frame(id = 1:3), path)
  dataset <- arrow::open_dataset(path)
  objects <- list(dataset = dataset, query = dplyr::filter(dataset, id > 1L))
  expected <- list(dataset = 1:3, query = 2:3)
  for (name in names(objects)) {
    expect_identical(jdv_source(objects[[name]])$access, "sequential")
    view <- register_view(objects[[name]])
    expect_identical(read_arrow_view(view)$id, expected[[name]], label = name)
    .jdv_close_internal(view$id)
  }
  expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
})

test_that("Polars LazyFrames run when they are registered", {
  skip_if_not_installed("polars")
  skip_if_not_installed("arrow")
  lazy_frame <- polars::pl$LazyFrame(id = 1:3)$filter(polars::pl$col("id") > 1L)
  # The lazy frame exporter was added in polars 2.0.0.
  skip_if(
    is.null(.jdv_polars_exporter(lazy_frame)),
    "polars cannot export lazy frames"
  )
  local_mocked_bindings(
    .jdv_is_installed = function(package) {
      package != "nanoarrow" && requireNamespace(package, quietly = TRUE)
    },
    .package = "jdv"
  )
  expect_identical(jdv_source(lazy_frame)$access, "sequential")
  view <- register_view(lazy_frame)
  expect_identical(read_arrow_view(view)$id, 2:3)
  .jdv_close_internal(view$id)

  # Classification does not run the query, which would fail to read the file;
  # registration runs it, and the failed export leaves no stream behind.
  missing <- polars::pl$scan_parquet(file.path(tempdir(), "missing.parquet"))
  expect_identical(jdv_source(missing)$access, "sequential")
  expect_snapshot(
    error = TRUE,
    register_view(missing),
    # The message comes from the operating system through polars.
    transform = function(lines) {
      lines <- sub("Error.*:$", "Error:", lines)
      sub("! .*", "! <polars error>", lines)
    }
  )
  expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
})

test_that("Polars without the internal exporter is unsupported", {
  skip_if_not_installed("polars")
  local_mocked_bindings(
    .jdv_polars_exporter = function(x) NULL,
    .package = "jdv"
  )
  frame <- structure(list(), class = "polars_data_frame")
  expect_snapshot(
    error = TRUE,
    .jdv_sequential_acquire(frame),
    transform = function(lines) {
      gsub("polars [0-9.]+", "polars <version>", lines)
    }
  )
})

test_that("stream receivers own and release what the producer wrote", {
  with_arrow_owner(function(owner) {
    init <- owner$symbols$owner_init
    write <- function(receiver) {
      .Call(init, receiver, c(0L, 3L), 0L, NULL)
      invisible(NULL)
    }

    token <- .jdv_stream_receive(write)
    expect_identical(.jdv_stream_info(token)$kind, "stream")
    expect_identical(owner$counts()[[4L]], 1L)
    expect_true(.jdv_stream_close(token))
    expect_identical(owner$counts()[[4L]], 0L)

    expect_snapshot(error = TRUE, {
      .jdv_stream_receive(function(receiver) {
        write(receiver)
        stop("producer failed after export")
      })
    })
    expect_identical(owner$counts()[[4L]], 0L)

    expect_snapshot(error = TRUE, .jdv_stream_receive(function(receiver) NULL))

    # A receiver kept by a failing producer no longer points to jdv memory,
    # and the stream written before the failure is released.
    kept <- NULL
    expect_snapshot(error = TRUE, {
      .jdv_stream_receive(function(receiver) {
        kept <<- receiver
        write(receiver)
        stop("producer failed after keeping the receiver")
      })
    })
    expect_identical(owner$counts()[[4L]], 0L)
    expect_snapshot(error = TRUE, .Call(init, kept, 0L, 0L, NULL))

    # A cleanup requested during export is deferred, and the new stream is
    # released instead of being registered.
    expect_snapshot(error = TRUE, {
      .jdv_stream_receive(function(receiver) {
        write(receiver)
        .jdv_stream_cleanup()
      })
    })
    expect_identical(owner$counts()[[4L]], 0L)

    expect_identical(owner$counts()[[4L]], 0L)
    expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
  })
})
