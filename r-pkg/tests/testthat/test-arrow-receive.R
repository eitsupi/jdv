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
  as.data.frame(arrow::read_ipc_stream(response$payload))
}

test_that("arrow producers export into jdv without the nanoarrow adapter", {
  skip_if_not_installed("arrow")
  table <- arrow::arrow_table(id = 1:3, label = c("a", "b", "c"))
  objects <- list(
    table = table,
    record_batch = arrow::record_batch(id = 1:3, label = c("a", "b", "c")),
    reader = arrow::as_record_batch_reader(table)
  )
  local_mocked_bindings(
    .jdv_stream_move = function(stream) stop("nanoarrow route was used"),
    .package = "jdv"
  )
  for (name in names(objects)) {
    object <- objects[[name]]
    expect_identical(jdv_source(object)$access, "sequential", label = name)
    view <- register_view(object)
    page <- fetch_arrow_page(view)
    expect_identical(page$id, 1:2, label = name)
    expect_identical(page$label, c("a", "b"), label = name)
    .jdv_close_internal(view$id)
  }
  expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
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

    # A receiver kept by the producer no longer points to jdv memory.
    kept <- NULL
    token <- .jdv_stream_receive(function(receiver) {
      kept <<- receiver
      write(receiver)
    })
    expect_snapshot(error = TRUE, .Call(init, kept, 0L, 0L, NULL))
    .jdv_stream_close(token)

    expect_identical(owner$counts()[[4L]], 0L)
    expect_equal(unname(.jdv_stream_status()), c(0L, 0L, 0L, 0L))
  })
})
