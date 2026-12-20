test_that("base tables report their stored shape", {
  expect_identical(.jdv_source_shape(mtcars)$dim, c(32, 11))
  expect_identical(.jdv_source_shape(mtcars)$kind, "table")
  expect_false(.jdv_source_shape(mtcars)$foreign)
  expect_identical(.jdv_source_shape(matrix(1:6, 2))$dim, c(2, 3))
  expect_null(.jdv_source_shape(list(1, 2)))
  expect_null(.jdv_source_shape(1:3))
  expect_null(.jdv_source_shape(new.env()))
})

test_that("a classed or ALTREP dim is not read", {
  m <- matrix(1:6, 2)
  attr(m, "dim") <- structure(c(2L, 3L), class = "jdvshape_dim")
  expect_null(.jdv_source_stored_dim(m))
  big <- array(0, rep(1L, 33))
  expect_null(.jdv_source_stored_dim(big))
})

test_that("Arrow tables report rows and columns without being read", {
  skip_if_not_installed("arrow")
  table <- arrow::arrow_table(x = 1:3, y = letters[1:3])
  shape <- .jdv_source_shape(table)
  expect_identical(shape$kind, "table")
  expect_identical(shape$dim, c(3, 2))
  expect_true(shape$foreign)
  batch <- arrow::record_batch(x = 1:4)
  expect_identical(.jdv_source_shape(batch)$dim, c(4, 1))
  reader <- arrow::as_record_batch_reader(table)
  expect_identical(.jdv_source_shape(reader)$dim, c(NA, 2))
  expect_identical(.jdv_source_shape(reader)$kind, "table")
})

test_that("Polars frames report their shape and lazy frames do not run", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3, y = 4:6)
  expect_identical(.jdv_source_shape(df)$dim, c(3, 2))
  series <- df$get_column("x")
  expect_identical(.jdv_source_shape(series)$length, 3)
  expect_identical(.jdv_source_shape(series)$kind, "value")
  lazy <- df$lazy()
  expect_identical(.jdv_source_shape(lazy)$dim, c(NA, 2))
})

test_that("a subclass of a known table class is not given a shape", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3)
  class(df) <- c("jdvshape_frame", class(df))
  expect_null(.jdv_source_shape(df))
})

test_that("the tables of other packages are exactly the grid sources", {
  # The listing and the views must agree on which classes are tables.
  methods <- getNamespaceInfo(asNamespace("jdv"), "S3methods")
  grid <- setdiff(
    methods[methods[, 1] == "jdv_source", 2],
    c("data.frame", "matrix", "default")
  )
  # Only jdv's own methods, not ones that other tests register at run time.
  ns <- asNamespace("jdv")
  grid <- grid[
    vapply(
      grid,
      function(class) {
        exists(paste0("jdv_source.", class), envir = ns, inherits = FALSE)
      },
      logical(1L)
    )
  ]
  listed <- unlist(lapply(.jdv_source_foreign_tables, `[[`, "classes"))
  # `also` lists only the packages' own subclasses of these.
  expect_setequal(listed, grid)
})

test_that("Arrow datasets count columns only, without scanning", {
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  arrow::write_dataset(data.frame(x = 1:3), dir)
  dataset <- arrow::open_dataset(dir)
  expect_identical(class(dataset)[[1L]], "FileSystemDataset")
  shape <- .jdv_source_shape(dataset)
  expect_identical(shape$kind, "table")
  expect_identical(shape$dim, c(NA, 1))
  expect_true(shape$foreign)
})

test_that("Arrow queries count columns without running", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("dplyr")
  table <- arrow::arrow_table(x = 1:3, y = 4:6)
  query <- dplyr::filter(table, x > 1)
  ran <- FALSE
  for (name in c("collect.arrow_dplyr_query", "dim.arrow_dplyr_query")) {
    suppressMessages(trace(
      name,
      quote(ran <<- TRUE),
      where = asNamespace("arrow"),
      print = FALSE
    ))
  }
  withr::defer(suppressMessages({
    untrace("collect.arrow_dplyr_query", where = asNamespace("arrow"))
    untrace("dim.arrow_dplyr_query", where = asNamespace("arrow"))
  }))
  expect_identical(.jdv_source_shape(query)$dim, c(NA, 2))
  expect_false(ran)
})

test_that("unknown rows are null in dim and ? in the summary", {
  skip_if_not_installed("polars")
  lazy <- polars::pl$DataFrame(x = 1:3)$lazy()
  expect_match(
    .jdv_resource_summary(lazy, .jdv_tree_info(lazy)),
    "[? \u00d7 1]",
    fixed = TRUE
  )
  expect_identical(
    .jdv_json_encode(.jdv_json_values(as.list(c(NA, 1)))),
    "[null,1]"
  )
})
