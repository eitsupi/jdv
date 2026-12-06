test_that(
  "Arrow source adapters preserve objects and select sequential registration",
  {
    skip_if_not_installed("arrow")
    skip_if_not_installed("nanoarrow")
    table <- arrow::arrow_table(x = 1:3)
    objects <- list(
      table,
      arrow::as_record_batch_reader(table),
      nanoarrow::as_nanoarrow_array_stream(data.frame(x = 1:3))
    )
    seen <- list()
    local_mocked_bindings(
      .jdv_sequential_register = function(
        x,
        title = NULL,
        reason,
        title_slot = TRUE
      ) {
        seen[[length(seen) + 1L]] <<- x
        list(
          id = "sequential-adapter",
          generation = 1,
          open = '{"method":"view/open","params":{"view":"sequential-adapter"}}'
        )
      },
      .package = "jdv"
    )
    for (object in objects) {
      source <- jdv_source(object)
      expect_identical(source$kind, "grid")
      expect_identical(source$access, "sequential")
      expect_identical(source$data, object)
      expect_identical(register_view(object)$id, "sequential-adapter")
    }
    expect_identical(seen, objects)
  }
)

test_that("registration calls get_schema without fetching even one batch", {
  with_arrow_owner(function(owner) {
    calls <- 0L
    source <- owner$stream(
      hook = function(event) if (event == "next") calls <<- calls + 1L
    )
    view <- register_view(source)
    expect_identical(calls, 0L)
    expect_identical(owner$counts()[[3L]], 0L)
    expect_identical(.jdv_json_parse(view$open)$params$access, "sequential")
    .jdv_close_internal(view$id)
    expect_identical(calls, 0L)
    expect_equal(owner$counts(), c(1, 1, 0, 0))
  })
})
