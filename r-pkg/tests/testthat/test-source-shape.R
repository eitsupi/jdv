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
  expect_null(.jdv_source_shape(reader)$dim)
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
  expect_null(.jdv_source_shape(lazy)$dim)
})

test_that("a subclass of a known table class is not given a shape", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3)
  class(df) <- c("jdvshape_frame", class(df))
  expect_null(.jdv_source_shape(df))
})

test_that("every table of another package opens as a grid", {
  # The listing and the views must agree on which classes are tables.
  methods <- getNamespaceInfo(asNamespace("jdv"), "S3methods")
  for (entry in .jdv_source_foreign_tables) {
    for (class in entry$classes) {
      expect_true(
        any(methods[, 1] == "jdv_source" & methods[, 2] == class),
        info = class
      )
    }
  }
})

test_that("subclasses of lazy Arrow classes are tables without a shape", {
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  arrow::write_dataset(data.frame(x = 1:3), dir)
  dataset <- arrow::open_dataset(dir)
  expect_identical(class(dataset)[[1L]], "FileSystemDataset")
  shape <- .jdv_source_shape(dataset)
  expect_identical(shape$kind, "table")
  expect_null(shape$dim)
  expect_true(shape$foreign)
})
