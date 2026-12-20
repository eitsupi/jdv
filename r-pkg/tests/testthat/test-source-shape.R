test_that("base tables report their stored shape", {
  expect_identical(.jdv_source_listing_shape(mtcars)$dim, c(32, 11))
  expect_identical(.jdv_source_listing_shape(mtcars)$kind, "table")
  expect_false(.jdv_source_listing_shape(mtcars)$foreign)
  expect_identical(.jdv_source_listing_shape(matrix(1:6, 2))$dim, c(2, 3))
  expect_null(.jdv_source_listing_shape(list(1, 2)))
  expect_null(.jdv_source_listing_shape(1:3))
  expect_null(.jdv_source_listing_shape(new.env()))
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
  shape <- .jdv_source_listing_shape(table)
  expect_identical(shape$kind, "table")
  expect_identical(shape$dim, c(3, 2))
  expect_true(shape$foreign)
  batch <- arrow::record_batch(x = 1:4)
  expect_identical(.jdv_source_listing_shape(batch)$dim, c(4, 1))
  reader <- arrow::as_record_batch_reader(table)
  expect_identical(.jdv_source_listing_shape(reader)$dim, c(NA, 2))
  expect_identical(.jdv_source_listing_shape(reader)$kind, "table")
})

test_that("Polars frames report their shape and lazy frames do not run", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3, y = 4:6)
  expect_identical(.jdv_source_listing_shape(df)$dim, c(3, 2))
  series <- df$get_column("x")
  expect_identical(.jdv_source_listing_shape(series)$length, 3)
  expect_identical(.jdv_source_listing_shape(series)$kind, "value")
  lazy <- df$lazy()
  shape <- .jdv_source_listing_shape(lazy)
  expect_identical(shape$kind, "table")
  expect_null(shape$dim)
})

test_that("a subclass of a known table class is not given a shape", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3)
  class(df) <- c("jdvshape_frame", class(df))
  expect_null(.jdv_source_listing_shape(df))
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
  shape <- .jdv_source_listing_shape(dataset)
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
  expect_identical(.jdv_source_listing_shape(query)$dim, c(NA, 2))
  expect_false(ran)
})

test_that("unknown rows are null in dim and ? in the summary", {
  skip_if_not_installed("arrow")
  reader <- arrow::as_record_batch_reader(arrow::arrow_table(x = 1:3))
  expect_match(
    .jdv_resource_summary(reader, .jdv_tree_info(reader)),
    "[? \u00d7 1]",
    fixed = TRUE
  )
  expect_identical(
    .jdv_json_encode(.jdv_json_values(as.list(c(NA, 1)))),
    "[null,1]"
  )
})

# Count calls of functions in a package namespace while `code` runs. A
# condition raised inside a traced function is caught by the shape reader, so
# the count lives outside it.
shape_count_calls <- function(package, names) {
  counter <- new.env()
  counter$n <- 0L
  for (name in names) {
    suppressMessages(trace(
      name,
      bquote(assign(
        "n",
        get("n", envir = .(counter)) + 1L,
        envir = .(counter)
      )),
      where = asNamespace(package),
      print = FALSE
    ))
  }
  withr::defer(
    suppressMessages(
      for (name in names) {
        untrace(name, where = asNamespace(package))
      }
    ),
    envir = parent.frame()
  )
  counter
}

test_that("listing a CSV dataset never counts its rows", {
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  utils::write.csv(
    data.frame(x = 1:50, y = letters[(0:49 %% 26) + 1]),
    file.path(dir, "part.csv"),
    row.names = FALSE
  )
  dataset <- arrow::open_dataset(dir, format = "csv")
  counter <- shape_count_calls(
    "arrow",
    c(
      "dim.Dataset",
      "dataset___Scanner__CountRows",
      "dataset___ScannerBuilder__Finish"
    )
  )
  # The traces reach this instance: counting its rows calls them.
  expect_identical(dim(dataset), c(50L, 2L))
  expect_gt(counter$n, 0L)
  counter$n <- 0L
  expect_identical(.jdv_source_listing_shape(dataset)$dim, c(NA, 2))
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(jdvres_csv_dataset = dataset)
  entry <- res_by_label()[["jdvres_csv_dataset"]]
  expect_identical(unlist(entry$dim), 2)
  expect_true(is.null(entry$dim[[1L]]))
  invisible(.jdv_resources_scan())
  expect_identical(counter$n, 0L)
})

test_that("listing a Polars lazy frame never resolves its schema", {
  skip_if_not_installed("polars")
  dir <- withr::local_tempdir()
  path <- file.path(dir, "data.csv")
  utils::write.csv(data.frame(x = 1:5), path, row.names = FALSE)
  lazy <- suppressWarnings(polars::pl$scan_csv(path))
  counter <- shape_count_calls("polars", "dim.polars_lazy_frame")
  expect_identical(dim(lazy), c(NA_integer_, 1L))
  expect_gt(counter$n, 0L)
  counter$n <- 0L
  expect_null(.jdv_source_listing_shape(lazy)$dim)
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(jdvres_lazy_csv = suppressWarnings(polars::pl$scan_csv(path)))
  entry <- res_by_label()[["jdvres_lazy_csv"]]
  expect_identical(entry$kind, "table")
  expect_null(entry$dim)
  invisible(.jdv_resources_scan())
  expect_identical(counter$n, 0L)
})

test_that("listing an Arrow reader does not consume it", {
  skip_if_not_installed("arrow")
  reader <- arrow::as_record_batch_reader(arrow::arrow_table(x = 1:3))
  expect_identical(.jdv_source_listing_shape(reader)$dim, c(NA, 1))
  batch <- reader$read_next_batch()
  expect_false(is.null(batch))
  expect_identical(batch$num_rows, 3L)
})
