test_that(
  "the embedding response API preserves JSON and notification behavior",
  {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    expect_null(jdv_rpc_response('{"method":"wake"}'))
    expect_error(jdv_rpc_response(NULL), class = "jdv_error_invalid_argument")

    view <- jdv_register(data.frame(value = 1:3), mode = "paged")
    request <- sprintf(
      '{"id":"rows","method":"grid/rows","params":{"view":"%s","generation":1,"offset":0,"limit":2}}',
      view$id
    )
    expect_identical(
      jdv_rpc_response(request),
      list(header = jdv_rpc(request), body = NULL)
    )
    expect_identical(
      jdv_rpc_response("{"),
      list(header = jdv_rpc("{"), body = NULL)
    )
    events <- jdv_notifications()
    expect_length(events, 2L)
    expect_match(events[[1L]], '"protocol":1', fixed = TRUE)
    expect_match(events[[2L]], '"method":"view/open"', fixed = TRUE)
  }
)

test_that("only binary-enabled embedding requests advance an Arrow stream", {
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("jsonlite")
  jdv_disconnect()
  on.exit(jdv_disconnect(), add = TRUE)

  stream <- nanoarrow::as_nanoarrow_array_stream(data.frame(value = 11:13))
  view <- jdv_register(stream)
  request <- sprintf(
    '{"id":"next","method":"stream/next","params":{"view":"%s","generation":1,"max_rows":2}}',
    view$id
  )
  expect_identical(
    jsonlite::fromJSON(jdv_rpc(request))$error$code,
    "unsupported"
  )
  invalid_id <- jdv_rpc_response(sub('"next"', '7', request, fixed = TRUE))
  expect_identical(
    jsonlite::fromJSON(invalid_id$header)$error$code,
    "invalid_request"
  )
  expect_null(invalid_id$body)
  page <- jdv_rpc_response(request)
  result <- jsonlite::fromJSON(page$header)$result
  expect_type(page$body, "raw")
  expect_gt(length(page$body), 0L)
  expect_equal(result$transfer$byte_length, length(page$body))
  expect_identical(result$transfer$encoding, "arrow-ipc")
  expect_equal(result$first_row, 0)
  expect_equal(result$rows_fetched, 2)
  next_page <- jdv_rpc_response(request)
  expect_equal(jsonlite::fromJSON(next_page$header)$result$first_row, 2)
})

test_that("the embedding response API refuses a transport-owned session", {
  jdv_disconnect()
  on.exit(jdv_disconnect(), add = TRUE)
  local_mocked_bindings(.jdv_session_owner = function() "transport")
  expect_error(
    jdv_rpc_response('{"id":"x","method":"wake"}'),
    class = "jdv_error_in_use"
  )
})

test_that("an embedding host can tell its session from a later one", {
  skip_if_not_installed("jsonlite")
  jdv_disconnect()
  on.exit(jdv_disconnect(), add = TRUE)
  expect_null(jdv_connection()$session)

  jdv_register(data.frame(value = 1))
  hello <- jsonlite::fromJSON(jdv_notifications()[[1L]])
  first <- jdv_connection()$session
  expect_identical(first, hello$params$session)

  jdv_disconnect()
  expect_null(jdv_connection()$session)
  jdv_register(data.frame(value = 2))
  second <- jdv_connection()$session
  expect_type(second, "character")
  expect_false(identical(first, second))
})

test_that("session ids are not reused after jdv is loaded again", {
  jdv_disconnect()
  on.exit(jdv_disconnect(), add = TRUE)
  jdv_register(data.frame(value = 1))
  first <- jdv_connection()$session
  jdv_disconnect()

  # What loading the namespace again does to the session state.
  counter <- .jdv_state$session_counter
  prefix <- .jdv_state$session_prefix
  on.exit(
    {
      .jdv_state$session_counter <- counter
      .jdv_state$session_prefix <- prefix
    },
    add = TRUE
  )
  Sys.sleep(0.01)
  .jdv_state$session_counter <- 0L
  .jdv_state$session_prefix <- .jdv_session_prefix()

  jdv_register(data.frame(value = 2))
  expect_false(identical(jdv_connection()$session, first))
  expect_match(jdv_connection()$session, "^[A-Za-z0-9._:-]{1,128}$")
})
