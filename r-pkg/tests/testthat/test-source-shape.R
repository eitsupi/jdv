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

# Count the calls of functions in a package namespace until the calling
# test ends, one counter per function. A condition raised inside a traced
# function would be caught by the listing, so the counts live outside it.
shape_count_calls <- function(package, names) {
  counter <- new.env()
  for (name in names) {
    assign(name, 0L, envir = counter)
    suppressMessages(trace(
      name,
      bquote(assign(
        .(name),
        get(.(name), envir = .(counter)) + 1L,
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

shape_counts <- function(counter) {
  unlist(mget(sort(ls(counter)), envir = counter))
}

shape_csv_dir <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  utils::write.csv(
    data.frame(x = 1:50, y = letters[(0:49 %% 26) + 1]),
    file.path(dir, "part.csv"),
    row.names = FALSE
  )
  dir
}

shape_polars_lazy <- c("$.polars_lazy_frame", "dim.polars_lazy_frame")

shape_arrow_counting <- c(
  "dim.Dataset",
  "dataset___Scanner__CountRows",
  "dataset___ScannerBuilder__Finish"
)

test_that("listing a CSV dataset never counts its rows", {
  skip_if_not_installed("arrow")
  dir <- shape_csv_dir()
  counter <- shape_count_calls("arrow", shape_arrow_counting)
  dataset <- arrow::open_dataset(dir, format = "csv")
  made <- shape_counts(counter)
  expect_identical(.jdv_source_listing_shape(dataset)$dim, c(NA, 2))
  expect_identical(shape_counts(counter), made)
  # The traces reach a dataset like this one: counting the rows of another
  # instance goes through each of them.
  control <- arrow::open_dataset(dir, format = "csv")
  before <- shape_counts(counter)
  expect_identical(dim(control), c(50L, 2L))
  expect_true(all(shape_counts(counter) > before))
})

test_that("listing a Polars lazy frame never resolves its schema", {
  skip_if_not_installed("polars")
  path <- file.path(shape_csv_dir(), "part.csv")
  scan <- function() {
    suppressWarnings(polars::pl$scan_csv(path))
  }
  # Polars copies its methods into a table when it loads, so a method such
  # as collect_schema() is reached through `$`, and dim() through its own
  # method; the listing must use neither.
  counter <- shape_count_calls("polars", shape_polars_lazy)
  lazy <- scan()
  made <- shape_counts(counter)
  shape <- .jdv_source_listing_shape(lazy)
  expect_identical(shape$kind, "table")
  expect_null(shape$dim)
  expect_identical(shape_counts(counter), made)
  # The traces reach a frame like this one.
  control <- scan()
  before <- shape_counts(counter)
  invisible(dim(control))
  invisible(control$collect_schema())
  expect_true(all(shape_counts(counter) > before))
})

test_that("a subscribed rescan neither counts rows nor resolves schemas", {
  skip_if_not(.jdv_track_supported())
  skip_if_not_installed("arrow")
  skip_if_not_installed("polars")
  dir <- shape_csv_dir()
  arrow_counter <- shape_count_calls("arrow", shape_arrow_counting)
  polars_counter <- shape_count_calls("polars", shape_polars_lazy)
  res_session()
  res_assign(
    jdvres_csv_dataset = arrow::open_dataset(dir, format = "csv"),
    jdvres_lazy_csv = suppressWarnings(polars::pl$scan_csv(file.path(
      dir,
      "part.csv"
    )))
  )
  # Making the objects may already call the traced functions.
  made_arrow <- shape_counts(arrow_counter)
  made_polars <- shape_counts(polars_counter)
  listed <- res_by_label()
  expect_identical(unlist(listed[["jdvres_csv_dataset"]]$dim), 2)
  expect_null(listed[["jdvres_lazy_csv"]]$dim)
  # The comparison that runs after each top-level command while a host is
  # subscribed describes every binding again.
  invisible(.jdv_resources_scan())
  invisible(.jdv_resources_scan())
  expect_identical(shape_counts(arrow_counter), made_arrow)
  expect_identical(shape_counts(polars_counter), made_polars)
})

test_that("listing an Arrow reader does not consume it", {
  skip_if_not_installed("arrow")
  reader <- arrow::as_record_batch_reader(arrow::arrow_table(x = 1:3))
  expect_identical(.jdv_source_listing_shape(reader)$dim, c(NA, 1))
  batch <- reader$read_next_batch()
  expect_false(is.null(batch))
  expect_identical(batch$num_rows, 3L)
})

# Bind `names` in the global environment as active bindings that count how
# often they are evaluated, and remove them when the calling test ends.
shape_bind_counting <- function(names, .env = parent.frame()) {
  for (name in names) {
    if (exists(name, envir = globalenv(), inherits = FALSE)) {
      skip(paste("The global environment already binds", name))
    }
  }
  counter <- new.env()
  for (name in names) {
    assign(name, 0L, envir = counter)
    makeActiveBinding(
      name,
      local({
        key <- name
        function() {
          assign(key, get(key, envir = counter) + 1L, envir = counter)
          stop("evaluated")
        }
      }),
      globalenv()
    )
  }
  withr::defer(
    suppressWarnings(rm(list = names, envir = globalenv())),
    envir = .env
  )
  counter
}

test_that("an unrelated class named like an Arrow class is not called", {
  skip_if_not_installed("arrow")
  loadNamespace("arrow")
  read <- 0L
  fake <- new.env()
  makeActiveBinding(
    "schema",
    function() {
      read <<- read + 1L
      NULL
    },
    fake
  )
  class(fake) <- c("Dataset", "R6")
  expect_null(.jdv_source_listing_shape(fake))
  class(fake) <- c("Table", "R6")
  expect_null(.jdv_source_listing_shape(fake))
  expect_identical(read, 0L)
})

test_that("an unrelated class named like a Polars class is not called", {
  skip_if_not_installed("polars")
  loadNamespace("polars")
  expect_null(.jdv_source_listing_shape(structure(
    list(),
    class = "polars_data_frame"
  )))
  expect_null(.jdv_source_listing_shape(structure(
    list(),
    class = "polars_series"
  )))
})

test_that("a method bound in the global environment is not looked up", {
  skip_if_not_installed("arrow")
  table <- arrow::arrow_table(x = 1:3, y = 4:6)
  # A later class and `default` are candidates as well as the first class.
  for (name in c("dim.Table", "dim.ArrowObject", "dim.default")) {
    counter <- shape_bind_counting(name)
    shape <- .jdv_source_listing_shape(table)
    expect_identical(shape$kind, "table")
    expect_true(shape$foreign)
    expect_null(shape$dim)
    expect_identical(shape_counts(counter), setNames(0L, name))
    suppressWarnings(rm(list = name, envir = globalenv()))
  }
  # The binding is evaluated by a lookup that is not skipped.
  counter <- shape_bind_counting("dim.Table")
  try(dim(table), silent = TRUE)
  expect_identical(shape_counts(counter), c(dim.Table = 1L))
})

test_that("listing datasets and queries checks names() but not dim()", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("dplyr")
  counter <- shape_bind_counting(c("dim.Dataset", "dim.arrow_dplyr_query"))
  dir <- withr::local_tempdir()
  arrow::write_dataset(data.frame(x = 1:3), dir)
  dataset <- arrow::open_dataset(dir)
  expect_identical(.jdv_source_listing_shape(dataset)$dim, c(NA, 1))
  query <- dplyr::filter(arrow::arrow_table(x = 1:3, y = 4:6), x > 1)
  expect_identical(.jdv_source_listing_shape(query)$dim, c(NA, 2))
  expect_identical(
    shape_counts(counter),
    c(dim.Dataset = 0L, dim.arrow_dplyr_query = 0L)
  )
  shadowed <- shape_bind_counting(c(
    "names.FileSystemDataset",
    "names.arrow_dplyr_query"
  ))
  expect_null(.jdv_source_listing_shape(dataset)$dim)
  expect_null(.jdv_source_listing_shape(query)$dim)
  expect_true(.jdv_source_listing_shape(query)$foreign)
  expect_identical(
    shape_counts(shadowed),
    c(names.FileSystemDataset = 0L, names.arrow_dplyr_query = 0L)
  )
})

test_that("a Polars method bound in the global environment is not looked up", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3)
  series <- df$get_column("x")
  counter <- shape_bind_counting(c("dim.polars_object", "length.polars_series"))
  expect_null(.jdv_source_listing_shape(df)$dim)
  expect_identical(.jdv_source_listing_shape(df)$kind, "table")
  expect_null(.jdv_source_listing_shape(series)$length)
  expect_identical(.jdv_source_listing_shape(series)$kind, "value")
  expect_identical(
    shape_counts(counter),
    c(dim.polars_object = 0L, length.polars_series = 0L)
  )
})

# Listing `x` evaluates none of `names`, bound one at a time, and leaves out
# the size. Each can be evaluated by the package's own method. The binding is
# removed before the expectations, since testthat may use the same generics.
expect_shape_skips <- function(x, names) {
  force(x)
  for (name in names) {
    counter <- shape_bind_counting(name)
    shape <- .jdv_source_listing_shape(x)
    suppressWarnings(rm(list = name, envir = globalenv()))
    expect_true(shape$foreign)
    expect_null(shape$dim)
    expect_null(shape$length)
    expect_identical(shape_counts(counter), setNames(0L, name))
  }
}

test_that("methods that read the fields of an Arrow table are not looked up", {
  skip_if_not_installed("arrow")
  table <- arrow::arrow_table(x = 1:3)
  expect_shape_skips(table, "$.Table")
  expect_shape_skips(arrow::as_record_batch_reader(table), "[[.default")
})

test_that("methods that read the fields of a Polars object are not looked up", {
  skip_if_not_installed("polars")
  df <- polars::pl$DataFrame(x = 1:3)
  expect_shape_skips(df, c("$.default", "names.polars_object"))
  expect_shape_skips(
    df$get_column("x"),
    c("[[.polars_object", "names.polars_object")
  )
})

test_that("an entry that calls a method names the generic it calls", {
  for (entry in .jdv_source_foreign_tables) {
    calls <- !is.null(entry$stored_dim) || !is.null(entry$stored_length)
    expect_identical(!is.null(entry$generic), calls, info = entry$classes)
  }
})

test_that("a plain function bound in the global environment is not called", {
  skip_if_not_installed("arrow")
  if (exists("dim.Table", envir = globalenv(), inherits = FALSE)) {
    skip("The global environment already binds dim.Table")
  }
  table <- arrow::arrow_table(x = 1:3)
  called <- 0L
  assign(
    "dim.Table",
    function(x) {
      called <<- called + 1L
      c(1L, 1L)
    },
    envir = globalenv()
  )
  withr::defer(rm("dim.Table", envir = globalenv()))
  shape <- .jdv_source_listing_shape(table)
  expect_identical(shape$kind, "table")
  expect_null(shape$dim)
  expect_identical(called, 0L)
})

test_that("a method that cannot be checked is not looked up", {
  skip_if_not_installed("arrow")
  table <- arrow::arrow_table(x = 1:3)
  # Too long for a variable name, so exists() fails on it.
  class(table) <- c(class(table), strrep("a", 10001L))
  shape <- .jdv_source_listing_shape(table)
  expect_identical(shape$kind, "table")
  expect_null(shape$dim)
})

test_that("the resource tree lists a table with a bound method as a leaf", {
  skip_if(!.jdv_track_supported(), "Bindings are not readable before R 4.6.0.")
  skip_if_not_installed("arrow")
  res_session()
  res_assign(jdvres_bound_table = arrow::arrow_table(x = 1:3))
  counter <- shape_bind_counting("dim.Table")
  item <- res_by_label()[["jdvres_bound_table"]]
  expect_identical(item$kind, "table")
  expect_false(item$has_children)
  expect_identical(item$summary, "Table/ArrowTabular/ArrowObject/R6")
  expect_null(item$dim)
  expect_identical(shape_counts(counter), c(dim.Table = 0L))
})
