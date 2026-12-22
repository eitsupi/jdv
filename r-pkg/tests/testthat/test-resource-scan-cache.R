# The subscription scan reuses the entries of bindings whose fingerprint has
# not changed. These tests check that it always returns what describing every
# binding again returns.

scan_cache_check <- function() {
  expect_identical(.jdv_resources_scan(), .jdv_resources_scan_uncached())
}

scan_cache_run <- function(code) {
  code <- paste(code, collapse = "\n")
  for (expr in parse(text = code, keep.source = FALSE)) {
    eval(expr, globalenv())
  }
}

# Recognize the class `jdvres_tbl` as a table of another package until the
# calling test ends, with its size from dim(). The listing calls no method of
# a known table while the global environment binds one, so these tests give
# their own class an entry whose method they can define there, to describe
# tables whose methods change other bindings while the scan runs. The entry
# deliberately has no `generic`, which is what lets it bypass that check: it
# tests the scan cache, not the guard, and every entry of the real table
# names its generic (see test-source-shape.R).
scan_cache_table <- function(.env = parent.frame()) {
  local_mocked_bindings(
    .jdv_source_foreign_tables = c(
      .jdv_source_foreign_tables,
      list(list(
        package = "base",
        classes = "jdvres_tbl",
        kind = "table",
        stored_dim = function(x) dim(x)
      ))
    ),
    .env = .env
  )
}

test_that("only bindings described by stored facts get a fingerprint", {
  skip_if(!.jdv_track_supported(), "Bindings are not readable before R 4.6.0.")
  res_cleanup(c(
    "jdvres_int",
    "jdvres_list",
    "jdvres_fun",
    "jdvres_df",
    "jdvres_null",
    "jdvres_factor",
    "jdvres_matrix",
    "jdvres_env",
    "jdvres_tbl",
    "jdvres_promise",
    "jdvres_active",
    "jdvres_forced_fun",
    "jdvres_forced"
  ))
  scan_cache_run(paste(
    "jdvres_int <- 1:3; jdvres_list <- list(a = 1); jdvres_fun <- function() 1;",
    "jdvres_df <- data.frame(x = 1:2); jdvres_null <- NULL;",
    "jdvres_factor <- factor('a'); jdvres_matrix <- matrix(1:4, 2);",
    "jdvres_env <- new.env();",
    "jdvres_tbl <- structure(list(x = 1), class = c('tbl', 'data.frame'));",
    "delayedAssign('jdvres_promise', 1);",
    "makeActiveBinding('jdvres_active', function() 1, globalenv());",
    "delayedAssign('jdvres_forced_fun', jdvres_fun); force(jdvres_forced_fun);",
    "delayedAssign('jdvres_forced', 1:2); force(jdvres_forced)"
  ))
  names <- c(
    "jdvres_int",
    "jdvres_list",
    "jdvres_fun",
    "jdvres_df",
    "jdvres_null",
    "jdvres_factor",
    "jdvres_matrix",
    "jdvres_env",
    "jdvres_tbl",
    "jdvres_promise",
    "jdvres_active",
    "jdvres_forced",
    "jdvres_forced_fun",
    "jdvres_none"
  )
  prints <- .Call(C_jdv_resources_fingerprint, globalenv(), names)
  codes <- stats::setNames(prints$code, names)
  expect_true(all(
    codes[
      c(
        "jdvres_fun",
        "jdvres_int",
        "jdvres_list",
        "jdvres_df",
        "jdvres_null",
        "jdvres_promise",
        "jdvres_active",
        "jdvres_forced_fun",
        "jdvres_forced",
        "jdvres_none"
      )
    ] !=
      0L
  ))
  expect_true(all(
    codes[c("jdvres_factor", "jdvres_matrix", "jdvres_env", "jdvres_tbl")] == 0L
  ))
  expect_false(codes[["jdvres_int"]] == codes[["jdvres_forced"]])
  expect_false(codes[["jdvres_fun"]] == codes[["jdvres_forced_fun"]])
  expect_identical(prints$a[[1L]], 3)
  # A fingerprint taken from one read of a binding agrees with the one-pass
  # fingerprint.
  for (i in seq_along(names)) {
    read <- .jdv_tree_binding_read(globalenv(), names[[i]])
    taken <- .jdv_resources_fingerprint_read(names[[i]], read)
    expect_identical(taken$key, prints$key[[i]])
    expect_identical(
      c(taken$code, taken$a, taken$b),
      c(prints$code[[i]], prints$a[[i]], prints$b[[i]])
    )
  }
  # The fingerprint holds atomic metadata only, never a value.
  expect_true(all(vapply(prints, is.atomic, logical(1L))))
})

test_that("a data frame is fingerprinted by its column and row counts", {
  skip_if(!.jdv_track_supported(), "Bindings are not readable before R 4.6.0.")
  frame <- function(rows, columns = list(x = 1:3)) {
    structure(columns, class = "data.frame", row.names = rows)
  }
  frames <- list(
    compact = data.frame(x = 1:3),
    negative = frame(c(NA_integer_, -3L)),
    positive = frame(c(NA_integer_, 3L)),
    integer = frame(2:4),
    character = frame(c("a", "b", "c")),
    empty = data.frame(x = integer()),
    empty_compact = frame(c(NA_integer_, 0L), list(x = integer())),
    zero_columns = data.frame(x = 1:3)[, 0L],
    none = structure(list(x = 1:3), class = "data.frame"),
    two = frame(1:2, list(x = 1:2)),
    two_other = frame(c(5L, 9L), list(x = 1:2))
  )
  names <- paste0("jdvres_frame_", names(frames))
  res_cleanup(c(names, "jdvres_frame_malformed"))
  for (i in seq_along(frames)) {
    assign(names[[i]], frames[[i]], globalenv())
  }
  prints <- .Call(C_jdv_resources_fingerprint, globalenv(), names)
  expect_true(all(prints$code == 0x200L))
  expect_identical(prints$a, c(1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1))
  expect_identical(
    prints$b,
    vapply(
      frames,
      function(x) as.double(.row_names_info(x, 2L)),
      0,
      USE.NAMES = FALSE
    )
  )
  # Row names of an unexpected form are not fingerprinted, and the object is
  # listed as a table without a size. Do not call nrow(), dim() or
  # attr(, "row.names") on it or print it: base R takes abs(NA_integer_) in C
  # for it, which sanitizers report.
  malformed <- data.frame(x = 1:2)
  attr(malformed, "row.names") <- c(NA_integer_, NA_integer_)
  assign("jdvres_frame_malformed", malformed, globalenv())
  expect_identical(
    .Call(
      C_jdv_resources_fingerprint,
      globalenv(),
      "jdvres_frame_malformed"
    )$code,
    0L
  )
  read <- .jdv_tree_binding_read(globalenv(), "jdvres_frame_malformed")
  expect_identical(
    .Call(
      C_jdv_resources_fingerprint_read,
      "jdvres_frame_malformed",
      read$status,
      read$value
    )$code,
    0L
  )
  shape <- .jdv_source_listing_shape(malformed)
  expect_identical(shape$kind, "table")
  expect_null(shape$dim)
  scan_cache_check()
})

test_that("the cached scan always equals describing every binding", {
  names <- c(
    "jdvres_a",
    "jdvres_df",
    "jdvres_list",
    "jdvres_lazy",
    "jdvres_new",
    "jdvres_cls",
    ".jdvres_hidden",
    "jdvres_\u00e9"
  )
  res_cleanup(names)
  .jdv_state$res_cache <- NULL
  withr::defer(.jdv_state$res_cache <- NULL)
  steps <- c(
    "jdvres_a <- 1; jdvres_df <- data.frame(x = 1:3);",
    "jdvres_list <- list(a = 1, b = 2); .jdvres_hidden <- 1",
    "jdvres_a <- 2",
    "jdvres_a <- c(1, 2)",
    "jdvres_a <- 'text'",
    "jdvres_a[2] <- 'more'",
    "dim(jdvres_a) <- c(1L, 2L)",
    "jdvres_a <- 1:4",
    "class(jdvres_a) <- 'myclass'",
    "jdvres_a <- unclass(jdvres_a)",
    "jdvres_df <- data.frame(x = 4:6)",
    "jdvres_df <- data.frame(x = 1:5)",
    "row.names(jdvres_df) <- letters[1:5]",
    "row.names(jdvres_df) <- LETTERS[1:5]",
    "jdvres_df$y <- 1",
    "jdvres_df <- jdvres_df[, 0]",
    "jdvres_df <- jdvres_df[1:2, , drop = FALSE]",
    "attr(jdvres_df, 'row.names') <- c(NA_integer_, -2L)",
    "names(jdvres_list) <- c('c', 'd')",
    "jdvres_list <- list()",
    "jdvres_list <- expression(a, b)",
    "jdvres_list <- function(x) x",
    "jdvres_list <- structure(function(x) x, class = 'function')",
    "jdvres_list <- function(x, y = 2) x",
    "class(jdvres_list) <- 'myclass'",
    "jdvres_list <- function(z) z",
    "jdvres_list <- sum",
    "jdvres_list <- length",
    "jdvres_list <- quote",
    "jdvres_list <- substitute",
    "jdvres_list <- NULL",
    "delayedAssign('jdvres_lazy', 1:3)",
    "force(jdvres_lazy)",
    "jdvres_lazy <- 1:3",
    "makeActiveBinding('jdvres_new', function() 1, globalenv())",
    "rm(jdvres_new)",
    "jdvres_new <- globalenv()",
    "jdvres_new <- new.env()",
    "jdvres_cls <- structure(list(), class = 'data.frame', row.names = 1:3)",
    "jdvres_cls <- structure(list(x = 1), class = c('data.frame', 'x'))",
    if (!is.na(iconv(intToUtf8(233L), from = "UTF-8", to = ""))) {
      c("assign('jdvres_\\u00e9', 1)", "assign('jdvres_\\u00e9', 1:2)")
    },
    "rm(jdvres_a, .jdvres_hidden)"
  )
  for (step in steps) {
    scan_cache_run(step)
    scan_cache_check()
    # A second scan is served from the cache and stays equal.
    scan_cache_check()
  }
})

test_that("simple formals determine reuse, including numeric formatting", {
  skip_if_not(.jdv_track_supported())
  res_assign(jdvres_fun = function(x, y = 1L) x)
  .jdv_state$res_cache <- NULL
  withr::defer(.jdv_state$res_cache <- NULL)
  withr::local_options(list(scipen = 0L))
  local_mocked_bindings(.jdv_resources_scan_names = function() "jdvres_fun")
  scan_cache_check()
  for (f in list(
    function(x, z = 1L) x,
    function(z = 1L, x) x,
    function(z = 1, x) x,
    function(z = TRUE, x) x,
    function(z = NA, x) x,
    function(z = NA_integer_, x) x,
    function(z = NA_real_, x) x,
    function(z = FALSE, x) x,
    function(z = NULL, x) x,
    function(z, x) x,
    function(z = 1e5, x = 1.23456789) x
  )) {
    assign("jdvres_fun", f, globalenv())
    scan_cache_check()
    expect_true(.jdv_state$res_cache$code != 0L)
    scan_cache_check()
  }
  withr::local_options(list(OutDec = ",", digits = 3L))
  scan_cache_check()
  options(scipen = 100L)
  scan_cache_check()
  options(scipen = 0L)
  scan_cache_check()
  local_mocked_bindings(
    .jdv_resource_signature = function(x) stop("unexpected rebuild")
  )
  previous <- .jdv_state$res_cache$entries
  assign("jdvres_fun", function(z = 1e5, x = 1.23456789) z, globalenv())
  expect_identical(.jdv_resources_scan(), previous)
})

test_that("complex and oversized formals are described on every scan", {
  skip_if_not(.jdv_track_supported())
  f <- function(x) {
    x
  }
  formals(f)$x <- 1:100000
  wide <- function() {
    NULL
  }
  formals(wide) <- as.pairlist(stats::setNames(
    as.list(1:33),
    paste0("x", 1:33)
  ))
  long <- function(x) {
    x
  }
  names(formals(long)) <- strrep("x", 1010L)
  if (l10n_info()[["UTF-8"]]) {
    unicode <- function(x) {
      x
    }
    names(formals(unicode)) <- intToUtf8(233L)
    expect_identical(
      .jdv_resources_fingerprint_read(
        "f",
        list(status = "value", value = unicode)
      )$code,
      0L
    )
  }
  attributed <- function(x) {
    x
  }
  formals(attributed)$x <- structure(1L, label = "x")
  for (value in list(
    f,
    wide,
    long,
    attributed,
    function(`x=y`) NULL,
    function(x = stop()) x,
    function(x = "a") x,
    structure(function(x) x, class = "function"),
    sum
  )) {
    taken <- .jdv_resources_fingerprint_read(
      "f",
      list(status = "value", value = value)
    )
    expect_identical(taken$code, 0L)
  }
})

test_that("only plain functions can reuse metadata and skip the second pass", {
  skip_if_not(.jdv_track_supported())
  res_assign(jdvres_fun = function(x) x)
  .jdv_state$res_cache <- NULL
  withr::defer(.jdv_state$res_cache <- NULL)
  fingerprint <- .jdv_resources_fingerprint
  passes <- 0L
  local_mocked_bindings(
    .jdv_resources_scan_names = function() "jdvres_fun",
    .jdv_resources_fingerprint = function(names) {
      passes <<- passes + 1L
      fingerprint(names)
    }
  )
  scan_cache_check()
  expect_true(.jdv_state$res_cache$plain_function)
  expect_identical(passes, 1L)
  assign(
    "jdvres_fun",
    structure(function(x) x, class = "function"),
    globalenv()
  )
  scan_cache_check()
  expect_false(.jdv_state$res_cache$plain_function)
  assign("jdvres_fun", function(y) y, globalenv())
  scan_cache_check()
  expect_true(.jdv_state$res_cache$plain_function)
  passes <- 0L
  scan_cache_check()
  expect_identical(passes, 1L)
})

test_that("a binding changed while the scan runs is not cached wrongly", {
  skip_if(!.jdv_track_supported(), "Bindings are not readable before R 4.6.0.")
  # The table entry calls dim(), which here changes a binding that was
  # fingerprinted earlier in the same scan.
  res_cleanup(c("jdvres_0", "jdvres_a_tbl", "jdvres_z", "dim.jdvres_tbl"))
  scan_cache_table()
  .jdv_state$res_cache <- NULL
  withr::defer(.jdv_state$res_cache <- NULL)
  assign("jdvres_z", 1L, envir = globalenv())
  assign(
    "jdvres_a_tbl",
    structure(list(), class = "jdvres_tbl"),
    envir = globalenv()
  )
  scan_cache_run(
    "dim.jdvres_tbl <- function(x) { jdvres_z <<- 1:3; c(1L, 1L) }"
  )
  label_summary <- function(entries, label) {
    Filter(function(entry) identical(entry$label, label), entries)[[1L]]$summary
  }
  first <- .jdv_resources_scan()
  expect_identical(label_summary(first, "jdvres_z"), "integer (3)")
  scan_cache_run("dim.jdvres_tbl <- function(x) c(1L, 1L); jdvres_z <- 1L")
  scan_cache_check()
  expect_identical(
    label_summary(.jdv_resources_scan(), "jdvres_z"),
    "integer (1)"
  )
  scan_cache_check()
  # The binding is reused from the cache when the method changes it again:
  # the scan still ends with its current entry.
  scan_cache_run(
    "dim.jdvres_tbl <- function(x) { jdvres_z <<- 1:5; c(1L, 1L) }"
  )
  expect_identical(
    label_summary(.jdv_resources_scan(), "jdvres_z"),
    "integer (5)"
  )
  scan_cache_check()
  scan_cache_run(
    "dim.jdvres_tbl <- function(x) c(1L, 1L); jdvres_z <- function(x = 1e5) x"
  )
  withr::local_options(list(scipen = 0L))
  scan_cache_check()
  scan_cache_run(
    "dim.jdvres_tbl <- function(x) { jdvres_z <<- function(y = 1e5) y; c(1L, 1L) }"
  )
  scan_cache_check()
  scan_cache_run(
    "dim.jdvres_tbl <- function(x) { options(scipen = 100L); c(1L, 1L) }"
  )
  scan_cache_check()
  # Both functions start without keys. The method replaces one before
  # description and the other after it has already been described.
  scan_cache_run(c(
    "jdvres_0 <- jdvres_z <- function(x = sum(1)) x",
    "dim.jdvres_tbl <- function(x) {",
    "  jdvres_0 <<- jdvres_z <<- function(y = 2L) y",
    "  c(1L, 1L)",
    "}"
  ))
  scan_cache_check()
  cache <- .jdv_state$res_cache
  at <- match(c("jdvres_0", "jdvres_z"), cache$names)
  expect_true(all(cache$code[at] != 0L))
  expect_identical(
    cache$key[at],
    .jdv_resources_fingerprint(cache$names[at])$key
  )
  scan_cache_run(c(
    "jdvres_0 <- function(x = sum(1)) x",
    "dim.jdvres_tbl <- function(x) {",
    "  jdvres_0 <<- function(y = sum(2)) y",
    "  c(1L, 1L)",
    "}"
  ))
  scan_cache_check()
})

test_that("a binding that becomes a table during the scan is checked again", {
  skip_if(!.jdv_track_supported(), "Bindings are not readable before R 4.6.0.")
  res_cleanup(c("jdvres_a_tbl", "jdvres_b_tbl", "jdvres_c", "dim.jdvres_tbl"))
  scan_cache_table()
  .jdv_state$res_cache <- NULL
  withr::defer(.jdv_state$res_cache <- NULL)
  scan_cache_run(c(
    "jdvres_a_tbl <- structure(list(), class = 'jdvres_tbl');",
    "jdvres_b_tbl <- 1L; jdvres_c <- 1L;",
    "dim.jdvres_tbl <- function(x) c(1L, 1L)"
  ))
  .jdv_resources_scan()
  # The first table turns the reused binding jdvres_b_tbl into a table, whose
  # description then changes jdvres_c, which was already checked.
  scan_cache_run(c(
    "dim.jdvres_tbl <- function(x) {",
    "  if (!inherits(jdvres_b_tbl, 'jdvres_tbl')) {",
    "    jdvres_b_tbl <<- structure(list(), class = 'jdvres_tbl')",
    "  } else {",
    "    jdvres_c <<- 1:7",
    "  }",
    "  c(1L, 1L)",
    "}"
  ))
  entries <- .jdv_resources_scan()
  summary_of <- function(label) {
    Filter(function(entry) identical(entry$label, label), entries)[[1L]]$summary
  }
  expect_identical(summary_of("jdvres_c"), "integer (7)")
  scan_cache_run("dim.jdvres_tbl <- function(x) c(1L, 1L)")
  scan_cache_check()
})

test_that("methods that keep changing bindings drop the cache", {
  skip_if(!.jdv_track_supported(), "Bindings are not readable before R 4.6.0.")
  res_cleanup(c(paste0("jdvres_t", 1:6), "dim.jdvres_tbl"))
  scan_cache_table()
  .jdv_state$res_cache <- NULL
  withr::defer(.jdv_state$res_cache <- NULL)
  scan_cache_run(c(
    "local(for (i in 2:6) {",
    "  assign(paste0('jdvres_t', i), 1L, envir = globalenv())",
    "})",
    "jdvres_t1 <- structure(list(n = 1L), class = 'jdvres_tbl')",
    "dim.jdvres_tbl <- function(x) c(1L, 1L)"
  ))
  .jdv_resources_scan()
  expect_false(is.null(.jdv_state$res_cache))
  # Now each description of a table turns the next binding, which the scan
  # has reused, into a table: a chain longer than the passes allow.
  scan_cache_run(c(
    "dim.jdvres_tbl <- function(x) {",
    "  n <- x$n + 1L",
    "  if (n <= 6L) {",
    "    assign(paste0('jdvres_t', n),",
    "      structure(list(n = n), class = 'jdvres_tbl'), envir = globalenv())",
    "  }",
    "  c(1L, 1L)",
    "}"
  ))
  entries <- .jdv_resources_scan()
  expect_null(.jdv_state$res_cache)
  # The listing returned by that scan is still current: the last binding the
  # chain turned into a table is listed as one.
  last <- Filter(function(entry) identical(entry$label, "jdvres_t6"), entries)
  expect_identical(last[[1L]]$kind, "table")
  # The next scan describes everything again and agrees with a full one.
  scan_cache_run("dim.jdvres_tbl <- function(x) c(1L, 1L)")
  scan_cache_check()
})

test_that("the cache holds display metadata only and ends with the session", {
  res_session()
  res_assign(jdvres_big = seq_len(1e5) + 0)
  expect_identical(
    res_rpc("resources/subscribe", list(enabled = TRUE))$result$enabled,
    TRUE
  )
  cache <- .jdv_state$res_cache
  expect_false(is.null(cache))
  at <- match("jdvres_big", cache$names)
  entry <- cache$entries[[at]]
  expect_identical(entry, .jdv_resource_child("jdvres_big"))
  if (.jdv_track_supported()) {
    expect_identical(entry$summary, "double (100000)")
  } else {
    expect_identical(entry$unavailable, "opaque_binding")
  }
  # The cache keeps the entry and bounded metadata, nothing as large as the value.
  expect_lt(as.numeric(utils::object.size(entry)), 1e4)
  expect_setequal(
    names(cache),
    c("names", "entries", "plain_function", "code", "a", "b", "key")
  )
  for (field in c("names", "plain_function", "code", "a", "b", "key")) {
    expect_true(is.atomic(cache[[field]]))
    expect_length(cache[[field]], length(cache$entries))
  }
  jdv_disconnect()
  expect_null(.jdv_state$res_cache)
})
