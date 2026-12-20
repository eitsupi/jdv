local({
  initial_session <- save_notification_session()
  on.exit(restore_notification_session(initial_session), add = TRUE)

  skip_unless_capture <- function() {
    skip_if_not(.jdv_object_print_supported(), "Output capture needs UTF-8")
  }

  # A value whose print method runs `body`.
  printing <- function(body) {
    structure(list(body = body), class = "jdv_test_printing")
  }
  registerS3method(
    "print",
    "jdv_test_printing",
    function(x, ...) {
      x$body()
      invisible(x)
    },
    envir = asNamespace("jdv")
  )

  print_text <- function(x) {
    representations <- .jdv_object_print(x, list(kind = "tree"))
    expect_length(representations, 1L)
    representations[[1L]]
  }

  # Run `code` with the caller's output going to two files, the inner one
  # split, and return what each received, with a marker before and after.
  with_user_sinks <- function(code) {
    outer <- tempfile()
    inner <- tempfile()
    depth <- sink.number()
    on.exit({
      while (sink.number() > depth) {
        sink()
      }
      unlink(c(outer, inner))
    })
    sink(outer)
    sink(inner, split = TRUE)
    cat("before\n")
    result <- tryCatch(code, error = identity)
    cat("after\n")
    kept <- sink.number()
    sink()
    sink()
    list(
      result = result,
      depth = kept - depth,
      outer = readLines(outer),
      inner = readLines(inner)
    )
  }

  connections <- function() {
    nrow(showConnections(all = TRUE))
  }

  test_that("print and show output is captured once as plain text", {
    skip_unless_capture()
    calls <- 0L
    value <- printing(function() {
      calls <<- calls + 1L
      cat("line 1\n")
      writeLines(c("line 2", "line 3"))
    })
    representation <- print_text(value)
    expect_identical(calls, 1L)
    expect_identical(representation$type, "jdv.text")
    expect_identical(representation$media_type, "text/plain")
    expect_identical(representation$data, "line 1\nline 2\nline 3\n")
    expect_null(representation$metadata$truncated)
    expect_null(representation$metadata$language)

    expect_identical(
      print_text(mtcars[1:2, 1:3])$data,
      paste0(
        paste(capture.output(print(mtcars[1:2, 1:3])), collapse = "\n"),
        "\n"
      )
    )

    skip_if_not_installed("methods")
    class_name <- "jdvTestShown"
    methods::setClass(class_name, representation(x = "numeric"))
    on.exit(methods::removeClass(class_name), add = TRUE)
    methods::setMethod("show", class_name, function(object) {
      cat("<shown", object@x, ">\n")
    })
    expect_identical(
      print_text(methods::new(class_name, x = 3))$data,
      "<shown 3 >\n"
    )
  })

  test_that("captured output matches the console for each writing path", {
    skip_unless_capture()
    long <- strrep("abcdefghij", 50000)
    cases <- list(
      cat = function() cat(long, "\n", sep = ""),
      sprintf = function() cat(sprintf("%s|%d|%s\n", long, 42L, "end")),
      writeLines = function() writeLines(c(long, "", "tail")),
      no_newline = function() cat("no newline"),
      default = function() print(seq_len(500)),
      utf8 = function() cat("日本語と絵文字 😀\n")
    )
    for (name in names(cases)) {
      expected <- capture.output(cases[[name]]())
      captured <- print_text(printing(cases[[name]]))$data
      expect_identical(
        strsplit(captured, "\n", fixed = TRUE)[[1L]],
        expected[nzchar(expected) | seq_along(expected) < length(expected)],
        info = name
      )
    }
    withr::local_options(max.print = 10)
    expect_identical(
      print_text(seq_len(100))$data,
      paste0(paste(capture.output(print(seq_len(100))), collapse = "\n"), "\n")
    )
  })

  test_that("only the first bytes are kept, at a complete character", {
    skip_unless_capture()
    capture <- function(expr, capacity) {
      .jdv_capture_output(expr, capacity = capacity)
    }
    # Exactly full is not an overflow; a later empty write is not either.
    full <- capture(
      {
        cat("abcd")
        cat("")
      },
      4
    )
    expect_identical(full[[1L]], charToRaw("abcd"))
    expect_false(full[[2L]])
    over <- capture(cat("abcde"), 4)
    expect_identical(over[[1L]], charToRaw("abcd"))
    expect_true(over[[2L]])
    after_full <- capture(
      {
        cat("abcd")
        cat("e")
      },
      4
    )
    expect_true(after_full[[2L]])
    zero <- capture(cat("a"), 0)
    expect_identical(zero[[1L]], raw())
    expect_true(zero[[2L]])

    text <- "a日本😀"
    bytes <- charToRaw(text)
    for (capacity in 0:length(bytes)) {
      kept <- capture(cat(text), capacity)
      expect_identical(kept[[1L]], bytes[seq_len(capacity)])
      complete <- rawToChar(.jdv_object_complete_utf8(kept[[1L]]))
      expect_true(validUTF8(complete))
      expect_true(startsWith(text, complete))
    }

    # The method runs to the end after the capture is full.
    finished <- FALSE
    capture(
      {
        cat(strrep("x", 100))
        finished <- TRUE
      },
      10
    )
    expect_true(finished)
  })

  test_that("long output is truncated to the text limit", {
    skip_unless_capture()
    lines <- 0L
    value <- printing(function() {
      for (i in seq_len(40000)) {
        lines <<- lines + 1L
        cat(strrep("x", 39), "\n", sep = "")
      }
    })
    representation <- print_text(value)
    expect_identical(lines, 40000L)
    expect_true(representation$metadata$truncated)
    expect_lte(
      nchar(representation$data, type = "bytes"),
      .jdv_object_text_limit
    )
    # Cut at a line break near the limit, not in the middle of a line.
    expect_true(all(
      strsplit(representation$data, "\n", fixed = TRUE)[[1L]] == strrep("x", 39)
    ))
  })

  test_that("a failure before the capture starts leaves no print in progress", {
    skip_unless_capture()
    local_mocked_bindings(.jdv_capture_depths = function() stop("too early"))
    error <- tryCatch(.jdv_capture_output(cat("x")), error = identity)
    expect_match(conditionMessage(error), "too early")
    expect_false(.jdv_state$printing)
    local_mocked_bindings(
      .jdv_capture_depths = function() {
        c(output = sink.number(), messages = sink.number(type = "message"))
      }
    )
    expect_identical(print_text(1)$data, "[1] 1\n")
  })

  test_that("a failure while diverting the output leaves no diversion", {
    skip_unless_capture()
    before <- connections()
    failures <- list(
      before = function(connection) stop("cannot divert"),
      opened = function(connection) {
        open(connection, "w")
        stop("cannot divert")
      },
      diverted = function(connection) {
        open(connection, "w")
        sink(connection)
        stop("cannot divert")
      }
    )
    for (name in names(failures)) {
      local_mocked_bindings(.jdv_capture_divert = failures[[name]])
      seen <- with_user_sinks(.jdv_capture_output(cat("x\n")))
      expect_match(conditionMessage(seen$result), "cannot divert", info = name)
      expect_identical(seen$depth, 2L, info = name)
      expect_identical(seen$outer, c("before", "after"), info = name)
      expect_identical(seen$inner, c("before", "after"), info = name)
      expect_false(.jdv_state$printing)
      expect_identical(connections(), before, info = name)
    }
    local_mocked_bindings(
      .jdv_capture_divert = function(connection) {
        open(connection, "w")
        sink(connection)
      }
    )
    expect_identical(print_text(1)$data, "[1] 1\n")
  })

  test_that("the capture must receive the flush that confirms it", {
    skip_unless_capture()
    local_mocked_bindings(.jdv_capture_probe = function() NULL)
    seen <- with_user_sinks(.jdv_capture_output(cat("x\n")))
    expect_s3_class(seen$result, "jdv_error_producer_error")
    expect_identical(seen$depth, 2L)
    expect_identical(seen$outer, c("before", "after"))
    expect_identical(seen$inner, c("before", "after"))
    expect_false(.jdv_state$printing)
  })

  test_that("messages sent to the capture go back to their connection", {
    skip_unless_capture()
    file <- tempfile()
    connection <- file(file, "w")
    on.exit(
      {
        while (sink.number(type = "message") != 2L) {
          sink(type = "message")
        }
        close(connection)
        unlink(file)
      },
      add = TRUE
    )
    sink(connection, type = "message")
    representation <- print_text(printing(function() {
      cat("out\n")
      message("inside")
    }))
    expect_identical(representation$data, "out\n")
    error <- tryCatch(
      .jdv_object_print(
        printing(function() sink(stdout(), type = "message")),
        list(kind = "tree")
      ),
      error = identity
    )
    expect_s3_class(error, "jdv_error_producer_error")
    expect_identical(sink.number(type = "message"), as.integer(connection))
    message("after")
    sink(type = "message")
    flush(connection)
    expect_identical(readLines(file), c("inside", "after"))
  })

  test_that("an empty output is an empty representation", {
    skip_unless_capture()
    representation <- print_text(printing(function() NULL))
    expect_identical(representation$data, "")
    expect_null(representation$metadata$truncated)
  })

  test_that("a failing method is producer_error and restores the output", {
    skip_unless_capture()
    before <- connections()
    seen <- with_user_sinks(.jdv_object_print(
      printing(function() {
        cat("partial\n")
        stop("kaput")
      }),
      list(kind = "tree")
    ))
    expect_s3_class(seen$result, "jdv_error_producer_error")
    expect_match(conditionMessage(seen$result), "kaput")
    expect_identical(seen$depth, 2L)
    expect_identical(seen$outer, c("before", "after"))
    expect_identical(seen$inner, c("before", "after"))
    expect_false(.jdv_state$printing)
    expect_identical(connections(), before)

    # An error after the capture is full is still an error.
    late <- tryCatch(
      .jdv_capture_output(
        {
          cat(strrep("x", 100))
          stop("late")
        },
        capacity = 10
      ),
      error = identity
    )
    expect_match(conditionMessage(late), "late")
    expect_false(.jdv_state$printing)
  })

  test_that("the caller's output diversions are kept", {
    skip_unless_capture()
    before <- connections()
    expect_message(
      seen <- with_user_sinks(print_text(printing(function() {
        cat("captured\n")
        message("a message is not captured")
      }))),
      "a message is not captured"
    )
    expect_identical(seen$result$data, "captured\n")
    expect_identical(seen$depth, 2L)
    expect_identical(seen$outer, c("before", "after"))
    expect_identical(seen$inner, c("before", "after"))
    expect_identical(connections(), before)
  })

  test_that("warnings are left to R and still fail the print when fatal", {
    skip_unless_capture()
    value <- printing(function() {
      cat("first\n")
      warning("careful")
      cat("second\n")
    })
    warned <- FALSE
    representation <- withCallingHandlers(
      print_text(value),
      warning = function(w) {
        warned <<- TRUE
        invokeRestart("muffleWarning")
      }
    )
    expect_true(warned)
    expect_identical(representation$data, "first\nsecond\n")

    withr::local_options(warn = 2)
    seen <- with_user_sinks(.jdv_object_print(value, list(kind = "tree")))
    expect_s3_class(seen$result, "jdv_error_producer_error")
    expect_identical(seen$outer, c("before", "after"))
    expect_identical(seen$inner, c("before", "after"))
  })

  test_that("a detected change of the output destination fails", {
    skip_unless_capture()
    before <- connections()
    changes <- list(
      extra = function() {
        sink(tempfile())
        cat("x\n")
      },
      swapped = function() {
        sink()
        sink(tempfile())
        cat("x\n")
      },
      removed = function() sink(),
      message = function() sink(stdout(), type = "message")
    )
    for (name in names(changes)) {
      seen <- with_user_sinks(.jdv_object_print(
        printing(changes[[name]]),
        list(kind = "tree")
      ))
      expect_s3_class(seen$result, "jdv_error_producer_error")
      expect_match(
        conditionMessage(seen$result),
        "output destination changed",
        info = name
      )
      expect_identical(seen$depth, 2L, info = name)
      expect_identical(seen$outer, c("before", "after"), info = name)
      expect_identical(seen$inner, c("before", "after"), info = name)
      expect_false(.jdv_state$printing)
      expect_identical(sink.number(type = "message"), 2L, info = name)
    }
    expect_identical(connections(), before)
  })

  test_that("printing cannot start or open views while printing", {
    skip_unless_capture()
    object_session <- function() {
      skip_if_not_installed("withr")
      jdv_disconnect()
      withr::defer(jdv_disconnect(), envir = parent.frame(2L))
      jdv_session_start(host = list(view_kinds = c("grid", "tree", "object")))
      jdv_notifications()
    }
    object_session()
    nested <- tryCatch(
      .jdv_object_print(
        printing(function() .jdv_object_print(1, list(kind = "tree"))),
        list(kind = "tree")
      ),
      error = identity
    )
    expect_s3_class(nested, "jdv_error_producer_error")
    expect_match(conditionMessage(nested), "another is being printed")

    entries <- ls(.jdv_state$entries, all.names = TRUE)
    opened <- tryCatch(
      .jdv_object_print(
        printing(function() jdv_register(data.frame(a = 1))),
        list(kind = "tree")
      ),
      error = identity
    )
    expect_s3_class(opened, "jdv_error_producer_error")
    expect_match(conditionMessage(opened), "being printed for a viewer")
    expect_identical(ls(.jdv_state$entries, all.names = TRUE), entries)
    expect_length(jdv_notifications(), 0L)
    expect_false(.jdv_state$printing)
  })

  test_that("a sequential source is not printed", {
    calls <- 0L
    value <- printing(function() calls <<- calls + 1L)
    error <- tryCatch(
      .jdv_object_print(value, list(kind = "grid", access = "sequential")),
      error = identity
    )
    expect_s3_class(error, "jdv_error_unsupported")
    expect_identical(calls, 0L)
  })

  test_that("output that is not UTF-8 is replaced by the type", {
    skip_unless_capture()
    value <- printing(function() cat(rawToChar(as.raw(c(0x61, 0xff, 0x0a)))))
    representation <- print_text(value)
    expect_match(representation$data, "^type: list")
  })

  test_that("repeated captures release their connection and buffer", {
    skip_unless_capture()
    before <- connections()
    for (i in 1:50) {
      print_text(i)
      try(
        .jdv_object_print(printing(function() stop("x")), list(kind = "tree")),
        silent = TRUE
      )
    }
    expect_identical(connections(), before)
    expect_false(.jdv_state$printing)
  })

  test_that("an interrupt restores the output and the state", {
    skip_on_cran()
    skip_on_os("windows")
    skip_if_not_installed("callr")
    result <- callr::r(
      function(libpath) {
        .libPaths(libpath)
        namespace <- loadNamespace("jdv")
        if (!exists(".jdv_object_print", envir = namespace)) {
          return(NULL)
        }
        file <- tempfile()
        sink(file)
        cat("before\n")
        outcome <- tryCatch(
          namespace$.jdv_capture_output({
            cat("captured\n")
            tools::pskill(Sys.getpid(), tools::SIGINT)
            Sys.sleep(5)
            cat("not reached\n")
          }),
          interrupt = function(condition) "interrupt"
        )
        cat("after\n")
        depth <- sink.number()
        sink()
        list(
          outcome = outcome,
          depth = depth,
          lines = readLines(file),
          printing = get(".jdv_state", namespace)$printing,
          connections = nrow(showConnections(all = TRUE))
        )
      },
      args = list(libpath = .libPaths()),
      timeout = 60
    )
    if (is.null(result)) {
      skip("An installed jdv package with print capture is required")
    }
    expect_identical(result$outcome, "interrupt")
    expect_identical(result$depth, 1L)
    expect_identical(result$lines, c("before", "after"))
    expect_false(result$printing)
    expect_identical(result$connections, 3L)
  })

  test_that("closing every connection is detected but not undone", {
    skip_on_cran()
    skip_if_not_installed("callr")
    result <- callr::r(
      function(libpath) {
        .libPaths(libpath)
        namespace <- loadNamespace("jdv")
        if (!exists(".jdv_object_print", envir = namespace)) {
          return(NULL)
        }
        if (!namespace$.jdv_object_print_supported()) {
          return(NULL)
        }
        sink(tempfile())
        value <- structure(list(), class = "closing")
        registerS3method("print", "closing", function(x, ...) {
          closeAllConnections()
        })
        error <- tryCatch(
          namespace$.jdv_object_print(value, list(kind = "tree")),
          error = identity
        )
        list(
          class = class(error),
          depth = sink.number(),
          printing = get(".jdv_state", namespace)$printing
        )
      },
      args = list(libpath = .libPaths()),
      timeout = 60
    )
    if (is.null(result)) {
      skip("An installed jdv package with print capture is required")
    }
    expect_true("jdv_error_producer_error" %in% result$class)
    expect_identical(result$depth, 0L)
    expect_false(result$printing)
  })

  test_that("messages go to standard error if their connection was replaced", {
    first <- tempfile()
    second <- tempfile()
    connection <- file(first, "w")
    number <- as.integer(connection)
    close(connection)
    replacement <- file(second, "w")
    on.exit(
      {
        while (sink.number(type = "message") != 2L) {
          sink(type = "message")
        }
        close(replacement)
        unlink(c(first, second))
      },
      add = TRUE
    )
    skip_if_not(
      as.integer(replacement) == number,
      "The connection number was not reused"
    )
    # Each call starts from the other destination, so that a call that does
    # nothing fails.
    sink(replacement, type = "message")
    .jdv_capture_restore_messages(number, connection)
    expect_identical(sink.number(type = "message"), 2L)

    .jdv_capture_restore_messages(number, replacement)
    expect_identical(sink.number(type = "message"), number)
  })

  test_that("a connection that took the capture's number is left alone", {
    skip_on_cran()
    skip_if_not_installed("callr")
    result <- callr::r(
      function(libpath) {
        .libPaths(libpath)
        namespace <- loadNamespace("jdv")
        if (!exists(".jdv_capture_alive", envir = namespace)) {
          return(NULL)
        }
        if (!namespace$.jdv_object_print_supported()) {
          return(NULL)
        }
        file <- tempfile()
        other <- NULL
        error <- tryCatch(
          namespace$.jdv_capture_output({
            capture <- stdout()
            sink()
            close(capture)
            other <- file(file, "w")
          }),
          error = identity
        )
        writeLines("still open", other)
        close(other)
        list(class = class(error), lines = readLines(file))
      },
      args = list(libpath = .libPaths()),
      timeout = 60
    )
    if (is.null(result)) {
      skip("An installed jdv package with print capture is required")
    }
    expect_true("jdv_error_producer_error" %in% result$class)
    expect_identical(result$lines, "still open")
  })

  test_that("printing is unsupported outside a UTF-8 locale", {
    skip_on_cran()
    skip_on_os("windows")
    skip_if_not_installed("callr")
    result <- callr::r(
      function(libpath) {
        .libPaths(libpath)
        namespace <- loadNamespace("jdv")
        if (!exists(".jdv_object_print", envir = namespace)) {
          return(NULL)
        }
        stopifnot(!l10n_info()[["UTF-8"]])
        calls <- 0L
        value <- structure(list(), class = "counted")
        registerS3method("print", "counted", function(x, ...) {
          calls <<- calls + 1L
        })
        error <- tryCatch(
          namespace$.jdv_object_print(value, list(kind = "tree")),
          error = identity
        )
        list(class = class(error), calls = calls)
      },
      args = list(libpath = .libPaths()),
      env = c(callr::rcmd_safe_env(), LC_ALL = "C"),
      timeout = 60
    )
    if (is.null(result)) {
      skip("An installed jdv package with print capture is required")
    }
    expect_true("jdv_error_unsupported" %in% result$class)
    expect_identical(result$calls, 0L)
  })

  test_that("representations are validated before a view is registered", {
    valid <- function(...) {
      list(type = "jdv.text", media_type = "text/plain", data = "x", ...)
    }
    expect_invisible(.jdv_object_validate(list(valid())))
    expect_invisible(.jdv_object_validate(list(
      valid(metadata = list(language = "R", truncated = TRUE)),
      list(type = "acme.chart", media_type = "image/svg+xml", data = 1)
    )))
    # Unknown metadata members are not taken for known ones.
    expect_invisible(.jdv_object_validate(list(valid(
      metadata = list(language_hint = 1, truncated_at = "x")
    ))))
    # `valid()` with field `name` set to `value`, or removed when NULL.
    with <- function(name, value) {
      representation <- valid()
      representation[name] <- list(value)
      if (is.null(value)) {
        representation[[name]] <- NULL
      }
      list(representation)
    }
    bytes <- "\xff"
    Encoding(bytes) <- "bytes"
    invalid <- list(
      none = list(),
      fields = with("data", NULL),
      extra = list(c(valid(), list(other = 1))),
      one_component = with("type", "text"),
      upper = with("type", "Acme.text"),
      reserved = with("type", "jdv.other"),
      long = with("type", paste0("a.", strrep("b", 127))),
      media = with("media_type", "Text/Plain"),
      parameter = with("media_type", "text/plain;q=1"),
      data = with("data", c("a", "b")),
      missing = with("data", NA_character_),
      bytes = with("data", bytes),
      metadata = with("metadata", list(1)),
      language = with("metadata", list(language = "r lang")),
      empty_language = with("metadata", list(language = "")),
      truncated = with("metadata", list(truncated = "yes")),
      type_newline = with("type", "acme.x\n"),
      media_newline = c(
        with("media_type", "text/plain\n"),
        # A valid plain text one, so that only the media type is wrong.
        list(list(type = "acme.other", media_type = "text/plain", data = "y"))
      ),
      language_newline = with("metadata", list(language = "r\n")),
      duplicate_field = list(c(valid(), list(data = "y"))),
      duplicate_metadata = with(
        "metadata",
        list(truncated = TRUE, truncated = TRUE)
      ),
      no_plain = list(list(
        type = "acme.chart",
        media_type = "image/png",
        data = 1
      )),
      duplicate = list(valid(), valid())
    )
    for (name in names(invalid)) {
      error <- tryCatch(.jdv_object_validate(invalid[[name]]), error = identity)
      expect_s3_class(error, "jdv_error_producer_error")
      expect_match(
        conditionMessage(error),
        "invalid representation",
        info = name
      )
    }

    # Every built-in representation passes.
    values <- list(
      sum,
      `if`,
      function(x) x + 1,
      quote(f(x)),
      quote(x),
      y ~ x,
      expression(a, b),
      structure(quote(f(x)), class = c("quosure", "formula")),
      new.env()
    )
    for (value in values) {
      expect_invisible(.jdv_object_validate(.jdv_object_generate(value)))
    }
  })

  test_that("jdv_register() calls jdv_source() once", {
    skip_if_not_installed("withr")
    calls <- 0L
    registerS3method(
      "jdv_source",
      "jdv_test_counted",
      function(x, ...) {
        calls <<- calls + 1L
        NextMethod()
      },
      envir = asNamespace("jdv")
    )
    withr::defer({
      table <- get(".__S3MethodsTable__.", asNamespace("jdv"))
      rm(list = "jdv_source.jdv_test_counted", envir = table)
    })
    jdv_disconnect()
    withr::defer(jdv_disconnect())
    jdv_session_start(host = list(view_kinds = c("grid", "tree", "object")))
    jdv_notifications()
    value <- structure(
      data.frame(a = 1:3),
      class = c("jdv_test_counted", "data.frame")
    )
    jdv_register(value)
    expect_identical(calls, 1L)
  })

  test_that("resources/open calls jdv_source() once", {
    skip_if_not(.jdv_track_supported(), "Bindings are read safely on R 4.6.0+")
    skip_if_not_installed("withr")
    calls <- 0L
    registerS3method(
      "jdv_source",
      "jdv_test_counted",
      function(x, ...) {
        calls <<- calls + 1L
        NextMethod()
      },
      envir = asNamespace("jdv")
    )
    withr::defer({
      table <- get(".__S3MethodsTable__.", asNamespace("jdv"))
      rm(list = "jdv_source.jdv_test_counted", envir = table)
    })
    jdv_disconnect()
    withr::defer(jdv_disconnect())
    jdv_session_start(host = list(view_kinds = c("grid", "tree", "object")))
    jdv_notifications()
    value <- structure(
      data.frame(a = 1:3),
      class = c("jdv_test_counted", "data.frame")
    )
    res_assign(jdvres_counted = value)
    opened <- res_rpc("resources/open", list(node = "b:jdvres_counted"))
    expect_identical(opened$result$kind, "grid")
    expect_identical(calls, 1L)
  })
})
