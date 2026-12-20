local({
  initial_session <- save_notification_session()
  on.exit(restore_notification_session(initial_session), add = TRUE)

  object_kinds <- list(view_kinds = c("grid", "tree", "object"))

  rpc <- function(method, params) {
    request <- list(id = 1, method = method, params = params)
    .jdv_json_parse(jdv_rpc(.jdv_json_encode(request)), limit = 1e8)
  }

  # Start an embedded session that accepts object views, or that declares
  # nothing, and end it when the test ends.
  object_session <- function(host = object_kinds, .env = parent.frame()) {
    skip_if_not_installed("withr")
    jdv_disconnect()
    withr::defer(jdv_disconnect(), envir = .env)
    jdv_session_start(host = host)
    jdv_notifications()
  }

  open_of <- function(x, ...) {
    registered <- jdv_register(x, ...)
    messages <- lapply(jdv_notifications(), .jdv_json_parse, limit = 1e8)
    for (message in messages) {
      if (
        identical(message$method, "view/open") &&
          identical(message$params$view, registered$id)
      ) {
        return(message$params)
      }
    }
    stop("no view/open")
  }

  source_text <- function(text) {
    eval(parse(text = text, keep.source = TRUE))
  }

  test_that("auto selects object views by type and class attribute only", {
    selected <- list(
      closure = function(x) x,
      builtin = sum,
      special = `if`,
      symbol = quote(x),
      call = quote(f(x)),
      formula = y ~ x
    )
    for (name in names(selected)) {
      expect_true(.jdv_object_auto(selected[[name]]), label = name)
    }
    expect_true(.jdv_object_auto(new("externalptr")))
    kept <- list(
      list = list(1),
      environment = new.env(),
      expression = expression(a + 1),
      quosure = structure(
        quote(~a + b),
        class = c("quosure", "formula"),
        .Environment = globalenv()
      ),
      classed_call = structure(quote(f(x)), class = "my_call"),
      double = 1,
      null = NULL,
      s4 = methods::new("numeric")
    )
    for (name in names(kept)) {
      expect_false(.jdv_object_auto(kept[[name]]), label = name)
    }
  })

  test_that("a session that declares nothing keeps the views it had", {
    object_session(host = NULL)
    expect_identical(open_of(function(x) x)$kind, "tree")
    expect_identical(open_of(quote(a + b))$kind, "tree")
    hello <- .jdv_json_parse(.jdv_json_encode(.jdv_hello(
      .jdv_embedded_hello_limits(),
      NULL
    )))
    expect_null(hello$params$view_kinds)
    expect_null(hello$params$displays)
  })

  test_that("hello lists the view kinds when objects are accepted", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    jdv_session_start(host = list(view_kinds = c("tree", "object", "grid")))
    hello <- .jdv_json_parse(jdv_notifications(), limit = 1e6)
    expect_identical(hello$method, "hello")
    expect_identical(
      unlist(hello$params$view_kinds),
      c("grid", "tree", "object")
    )
    expect_identical(
      unlist(hello$params$displays),
      c("auto", "tree", "object", if (.jdv_object_print_supported()) "print")
    )
    # A host without object views receives the hello it knew.
    jdv_disconnect()
    jdv_session_start(host = list(view_kinds = c("grid", "tree")))
    hello <- .jdv_json_parse(jdv_notifications(), limit = 1e6)
    expect_false(any(c("view_kinds", "displays") %in% names(hello$params)))
  })

  test_that("a closure shows the source kept in memory", {
    skip_if_not(.jdv_track_supported(), "Bindings are read safely on R 4.6.0+")
    object_session()
    f <- source_text("function(x) {\n  x + 1 # caf\u00e9\n}")
    params <- open_of(f, title = "f")
    expect_identical(params$kind, "object")
    expect_identical(params$access, "snapshot")
    expect_identical(params$encoding, "jdv-json")
    expect_identical(params$type, "closure")
    expect_null(params$capabilities)
    expect_null(params$tracking)
    representation <- params$representations[[1L]]
    expect_identical(representation$type, "jdv.source")
    expect_identical(representation$media_type, "text/plain")
    expect_identical(
      representation$data,
      "function(x) {\n  x + 1 # caf\u00e9\n}"
    )
    expect_identical(representation$metadata$language, "r")
    expect_null(representation$metadata$truncated)
  })

  test_that(
    "a closure without kept source is deparsed, never read from a file",
    {
      without <- utils::removeSource(source_text("function(x) x + 1"))
      expect_identical(
        .jdv_object_builtin(without)[[1L]]$data,
        paste(deparse(without), collapse = "\n")
      )
      # A source reference to a file is not followed.
      path <- tempfile(fileext = ".R")
      writeLines("function(x) 'from file'", path)
      g <- function(x) {
        x
      }
      attr(g, "srcref") <- srcref(srcfile(path), c(1L, 1L, 1L, 23L, 1L, 23L))
      unlink(path)
      expect_null(.jdv_object_srcref_text(g))
      expect_identical(
        .jdv_object_builtin(g)[[1L]]$data,
        paste(deparse(g), collapse = "\n")
      )
    }
  )

  test_that("primitives, language objects, and others have built-in text", {
    primitive <- .jdv_object_builtin(sum)
    expect_identical(primitive[[1L]]$type, "jdv.text")
    expect_identical(primitive[[1L]]$data, ".Primitive(\"sum\")")
    expect_null(primitive[[1L]]$metadata$language)
    expect_identical(.jdv_object_builtin(`if`)[[1L]]$type, "jdv.text")

    for (value in list(quote(x), quote(f(x, y = 2)), y ~ x + z)) {
      representation <- .jdv_object_builtin(value)[[1L]]
      expect_identical(representation$type, "jdv.source")
      expect_identical(
        representation$data,
        paste(deparse(value), collapse = "\n")
      )
    }
    expect_identical(
      .jdv_object_builtin(expression(a + 1, b))[[1L]]$data,
      "expression(a + 1, b)"
    )

    quosure <- structure(
      quote(~a + b),
      class = c("quosure", "formula"),
      .Environment = new.env()
    )
    representations <- .jdv_object_builtin(quosure)
    expect_identical(
      vapply(representations, `[[`, "", "type"),
      c("jdv.source", "jdv.text")
    )
    expect_identical(representations[[1L]]$data, "a + b")
    expect_match(representations[[2L]]$data, "environment")

    pointer <- .jdv_object_builtin(new("externalptr"))[[1L]]
    expect_identical(pointer$type, "jdv.text")
    expect_identical(pointer$data, "type: externalptr")
    expect_identical(
      .jdv_object_type_text(mtcars),
      "type: list\nclass: data.frame"
    )
    expect_identical(
      .jdv_object_type_text(matrix(1:6, 2L)),
      "type: integer\nlength: 6\ndim: 2 x 3"
    )
  })

  test_that("deparsing calls no method of the value", {
    runs <- 0L
    counting <- function(x, i, ...) {
      runs <<- runs + 1L
      .subset2(x, i)
    }
    registerS3method("[[", "jdv_test_language", counting)
    x <- structure(quote(a + b), class = "jdv_test_language")
    # deparse() with its default `backtick` calls mode(), which dispatches.
    invisible(deparse(x))
    expect_identical(runs, 1L)
    runs <- 0L
    representation <- .jdv_object_builtin(x)[[1L]]
    expect_identical(representation$type, "jdv.source")
    expect_match(representation$data, "a + b", fixed = TRUE)
    expect_identical(runs, 0L)
  })

  test_that("code holding an ALTREP constant is not deparsed", {
    omitted <- "Source omitted because the value contains an ALTREP object."
    check <- function(x, type) {
      representations <- .jdv_object_builtin(x)
      expect_length(representations, 1L)
      expect_identical(representations[[1L]]$type, "jdv.text")
      expect_identical(
        representations[[1L]]$data,
        paste0(.jdv_object_type_text(x), "\n", omitted)
      )
      expect_match(representations[[1L]]$data, paste0("^type: ", type))
      expect_null(representations[[1L]]$metadata$truncated)
    }
    check(call("f", 1:10), "language")
    holding <- expression(NULL)
    holding[[1L]] <- 1:10
    check(holding, "expression")
    f <- function(x) {
      NULL
    }
    body(f) <- call("g", 1:10)
    check(f, "closure")
    g <- function(x = 1) {
      x
    }
    formals(g)$x <- 1:10
    check(g, "closure")
    check(structure(quote(f(x)), extra = 1:10), "language")
    quosure <- structure(
      call("~", call("f", 1:10)),
      class = c("quosure", "formula"),
      .Environment = globalenv()
    )
    representations <- .jdv_object_builtin(quosure)
    expect_length(representations, 1L)
    expect_identical(
      representations[[1L]]$data,
      paste0("type: language\nclass: quosure, formula\n", omitted)
    )
    # Code written in the source is a call to `:`, not a constant.
    expect_identical(.jdv_object_builtin(quote(f(1:10)))[[1L]]$data, "f(1:10)")
  })

  test_that("source file attributes that deparse prints are inspected", {
    for (name in c("srcfile", "wholeSrcref")) {
      x <- expression(x)
      attr(x, name) <- 1:10
      expect_identical(.jdv_object_scan(x), "altrep", label = name)
    }
    # A srcref attribute is never printed, so it is not inspected.
    x <- expression(x)
    attr(x, "srcref") <- 1:10
    expect_identical(.jdv_object_scan(x), "ok")
    expect_identical(deparse(x, backtick = TRUE), "expression(x)")
  })

  test_that("every attribute is inspected, and a full stack stops the scan", {
    later <- structure(quote(f(x)), first = "a", second = 1:10)
    expect_identical(.jdv_object_scan(later), "altrep")
    first <- structure(quote(f(x)), first = 1:10, second = "a")
    expect_identical(.jdv_object_scan(first), "altrep")
    many <- quote(f(x))
    attributes(many) <- stats::setNames(as.list(1:20), paste0("a", 1:20))
    local_mocked_bindings(.jdv_object_scan_limits = c(10, 256, 8 * 1024^2))
    expect_identical(.jdv_object_scan(many), "limit")
  })

  test_that("a compiled closure inside a call is inspected on R 4.6.0+", {
    compiled <- compiler::cmpfun(utils::removeSource(function(x) x + 1))
    expected <- if (getRversion() >= "4.6.0") "ok" else "limit"
    expect_identical(.jdv_object_scan(call("f", compiled)), expected)
    holding <- compiled
    body(holding) <- call("g", 1:10)
    if (getRversion() >= "4.6.0") {
      expect_identical(.jdv_object_scan(call("f", holding)), "altrep")
    }
  })

  test_that("an ALTREP vector of another package is not read", {
    skip_if_not_installed("arrow")
    values <- as.vector(arrow::Array$create(c(1.5, 2.5)))
    skip_if_not(.jdv_object_altrep(values), "arrow returned a plain vector")
    expect_identical(.jdv_object_scan(call("f", values)), "altrep")
  })

  test_that("code too large or deep to inspect is not deparsed", {
    limit <- paste(
      "Source omitted because the value could not be inspected safely",
      "within the inspection limits."
    )
    wide <- as.call(c(list(as.name("{")), rep(list(quote(x)), 200000)))
    expect_identical(
      .jdv_object_builtin(wide)[[1L]]$data,
      paste0("type: language\n", limit)
    )
    deep <- quote(x)
    for (index in seq_len(300L)) {
      deep <- call("f", deep)
    }
    expect_identical(.jdv_object_scan(deep), "limit")
    expect_identical(.jdv_object_scan(call("f", strrep("x", 9e6))), "limit")
    expect_identical(.jdv_object_scan(call("f", rnorm(5e5))), "limit")
    expect_identical(.jdv_object_scan(call("f", new.env())), "ok")
  })

  test_that("compiled functions without kept source are deparsed", {
    compiled <- compiler::cmpfun(utils::removeSource(function(x) x + 1))
    representation <- .jdv_object_builtin(compiled)[[1L]]
    expect_identical(representation$type, "jdv.source")
    expect_identical(
      representation$data,
      paste(deparse(compiled, backtick = TRUE), collapse = "\n")
    )
    expect_identical(.jdv_object_scan(stats::lm), "ok")
    expect_identical(.jdv_object_builtin(stats::lm)[[1L]]$type, "jdv.source")
    # A closure is inspected through its formals and body from R, on every
    # version, and the limits apply to them.
    small <- utils::removeSource(function(x) x)
    large <- utils::removeSource(function(x) f(g(h(i(j(k(x)))))))
    local_mocked_bindings(.jdv_object_scan_limits = c(10, 256, 8 * 1024^2))
    expect_identical(.jdv_object_scan(small), "ok")
    expect_identical(.jdv_object_scan(large), "limit")
  })

  test_that("representations are converted to UTF-8 before they are cut", {
    latin1 <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))
    Encoding(latin1) <- "latin1"
    converted <- .jdv_object_utf8(latin1)
    expect_identical(Encoding(converted), "UTF-8")
    expect_identical(
      charToRaw(converted),
      as.raw(c(0x63, 0x61, 0x66, 0xc3, 0xa9))
    )
    representation <- .jdv_object_representation("jdv.text", latin1)
    expect_identical(representation$data, converted)
    truncated <- .jdv_object_truncate(representation, 4)
    expect_identical(truncated$data, "caf")
    expect_identical(.jdv_object_truncate(representation, 5)$data, converted)
    bytes <- "caf\xe9"
    Encoding(bytes) <- "bytes"
    expect_null(.jdv_object_utf8(bytes))
    expect_null(.jdv_object_utf8(NA_character_))
    expect_error(
      .jdv_object_representation("jdv.text", bytes),
      "not valid text"
    )
    # A value whose text cannot be converted is described by its type.
    local_mocked_bindings(
      .jdv_object_deparse = function(x) list(text = bytes, truncated = FALSE)
    )
    representations <- .jdv_object_generate(quote(f(x)))
    expect_identical(representations[[1L]]$data, "type: language")
  })

  test_that("text from a non-UTF-8 locale is converted to UTF-8", {
    skip_on_cran()
    skip_on_os("windows")
    skip_if_not_installed("callr")
    result <- callr::r(
      function(libpath) {
        .libPaths(libpath)
        namespace <- loadNamespace("jdv")
        if (!exists(".jdv_object_utf8", envir = namespace)) {
          return(NULL)
        }
        stopifnot(!l10n_info()[["UTF-8"]])
        latin1 <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))
        Encoding(latin1) <- "latin1"
        representation <- namespace$.jdv_object_representation(
          "jdv.text",
          latin1
        )
        list(
          raw = charToRaw(representation$data),
          one = charToRaw(namespace$.jdv_object_truncate(
            representation,
            4
          )$data),
          two = charToRaw(namespace$.jdv_object_truncate(
            representation,
            5
          )$data)
        )
      },
      args = list(libpath = .libPaths()),
      env = c(callr::rcmd_safe_env(), LC_ALL = "C"),
      timeout = 60
    )
    if (is.null(result)) {
      skip("An installed jdv package with object views is required")
    }
    expect_identical(result$raw, as.raw(c(0x63, 0x61, 0x66, 0xc3, 0xa9)))
    expect_identical(result$one, as.raw(c(0x63, 0x61, 0x66)))
    expect_identical(result$two, result$raw)
  })

  test_that("a failing built-in representation falls back to the type", {
    local_mocked_bindings(.jdv_object_deparse = function(x) stop("boom"))
    quosure <- structure(
      quote(~a),
      class = c("quosure", "formula"),
      .Environment = globalenv()
    )
    representations <- .jdv_object_generate(quosure)
    expect_length(representations, 1L)
    expect_identical(representations[[1L]]$type, "jdv.text")
    expect_identical(
      representations[[1L]]$data,
      "type: language\nclass: quosure, formula"
    )
  })

  test_that("text is cut at a complete character, at a near line break", {
    expect_identical(.jdv_object_cut("abc", 10), "abc")
    expect_identical(.jdv_object_cut("ab\u00e9", 3), "ab")
    expect_identical(.jdv_object_cut("\u3042\u3044", 4), "\u3042")
    expect_identical(.jdv_object_cut("\u3042\u3044", 3), "\u3042")
    expect_identical(.jdv_object_cut("\u3042\u3044", 5), "\u3042")
    expect_identical(.jdv_object_cut("a\u3042", 1), "a")
    expect_identical(.jdv_object_cut("abcdefgh\nij", 10), "abcdefgh")
    expect_identical(.jdv_object_cut("ab\ncdefghijkl", 10), "ab\ncdefghi")
    expect_identical(.jdv_object_cut("\u00e9", 1), "")
    expect_true(validUTF8(.jdv_object_cut(strrep("\u00e9", 100), 51)))
  })

  test_that("the source is cut at byte positions, not columns", {
    skip_if_not(.jdv_track_supported(), "Bindings are read safely on R 4.6.0+")
    tab <- source_text("\tfunction(x) x + 1")
    expect_identical(.jdv_object_srcref_text(tab), "function(x) x + 1")
    wide <- source_text("{\u3042 <- 1; function(x) x}")
    expect_identical(.jdv_object_srcref_text(wide), "function(x) x")
    lines <- source_text("function(x) {\n\tx\t}\t")
    expect_identical(.jdv_object_srcref_text(lines), "function(x) {\n\tx\t}")
  })

  test_that("reading the kept source runs no code", {
    skip_if_not(.jdv_track_supported(), "Bindings are read safely on R 4.6.0+")
    runs <- 0L
    with_source <- function(setup) {
      f <- function() {
        1
      }
      srcfile <- new.env()
      setup(srcfile)
      attr(f, "srcref") <- structure(
        c(1L, 1L, 1L, 6L, 1L, 6L),
        srcfile = srcfile,
        class = "srcref"
      )
      f
    }
    active <- with_source(function(env) {
      makeActiveBinding(
        "lines",
        function() {
          runs <<- runs + 1L
          "abcdef"
        },
        env
      )
    })
    delayed <- with_source(function(env) {
      delayedAssign(
        "lines",
        {
          runs <<- runs + 1L
          "abcdef"
        },
        assign.env = env
      )
    })
    fixed <- with_source(function(env) {
      env$lines <- "abcdef"
      delayedAssign(
        "fixedNewlines",
        {
          runs <<- runs + 1L
          TRUE
        },
        assign.env = env
      )
    })
    for (f in list(active, delayed, fixed)) {
      expect_null(.jdv_object_srcref_text(f))
      expect_identical(
        .jdv_object_builtin(f)[[1L]]$data,
        paste(deparse(f), collapse = "\n")
      )
    }
    expect_identical(runs, 0L)
    # A source reference with a class of its own is not dispatched on.
    length.jdv_test_srcref <- function(x) {
      runs <<- runs + 1L
      6L
    }
    `[.jdv_test_srcref` <- length.jdv_test_srcref
    registerS3method("length", "jdv_test_srcref", length.jdv_test_srcref)
    registerS3method("[", "jdv_test_srcref", `[.jdv_test_srcref`)
    plain <- with_source(function(env) {
      env$lines <- "abcdef"
      env$fixedNewlines <- TRUE
    })
    srcref <- attr(plain, "srcref")
    class(srcref) <- "jdv_test_srcref"
    attr(plain, "srcref") <- srcref
    expect_identical(.jdv_object_srcref_text(plain), "abcdef")
    expect_identical(runs, 0L)
  })

  test_that(
    "describing a type calls no method of the value or its attributes",
    {
      runs <- 0L
      length.jdv_test_class <- function(x) {
        runs <<- runs + 1L
        1L
      }
      registerS3method("length", "jdv_test_class", length.jdv_test_class)
      registerS3method("anyNA", "jdv_test_class", length.jdv_test_class)
      registerS3method("nchar", "jdv_test_class", length.jdv_test_class)
      x <- 1L
      attr(x, "class") <- structure("foo", class = "jdv_test_class")
      expect_identical(.jdv_object_type_text(x), "type: integer")
      expect_null(.jdv_object_facts(x)$class)
      dims <- structure(2L, class = "jdv_test_class")
      y <- 1:2
      attr(y, "dim") <- dims
      expect_identical(.jdv_object_type_text(y), "type: integer\nlength: 2")
      expect_identical(runs, 0L)
      # The length of an ALTREP vector is not asked for.
      expect_identical(.jdv_object_type_text(1:10), "type: integer")
    }
  )

  test_that("a deparse cut at its line bound is marked as truncated", {
    local_mocked_bindings(.jdv_object_deparse_lines = 3L)
    long <- as.call(c(list(as.name("{")), rep(list(1L), 10)))
    representation <- .jdv_object_builtin(long)[[1L]]
    expect_identical(representation$data, "{\n    1L\n    1L")
    expect_true(representation$metadata$truncated)
    short <- .jdv_object_builtin(quote(f(x)))[[1L]]
    expect_null(short$metadata$truncated)
  })

  test_that("optional text cut away entirely is dropped", {
    representations <- list(
      .jdv_object_representation("jdv.source", "abcdef"),
      .jdv_object_representation("jdv.text", "ghi")
    )
    fitted <- .jdv_object_fit_text(representations, 6)
    expect_length(fitted, 1L)
    expect_null(fitted[[1L]]$metadata$truncated)
    expect_error(
      .jdv_object_fit_text(representations[1L], 0),
      class = "jdv_error_limit_exceeded"
    )
  })

  test_that("escaped text is cut to the longest prefix that fits", {
    old <- options(jdv.max_message_bytes = 1024^2)
    on.exit(options(old), add = TRUE)
    text <- strrep("\001", 600000)
    encoded <- .jdv_object_encode(
      "v-1",
      1,
      NULL,
      NULL,
      list(type = "closure"),
      "register",
      list(.jdv_object_representation("jdv.source", text))
    )
    size <- nchar(encoded$open, type = "bytes")
    expect_lte(size, 1024^2)
    # Six bytes per character, so the prefix is close to a sixth of the limit.
    kept <- nchar(encoded$representations[[1L]]$data, type = "bytes")
    expect_gt(kept, 170000)
    expect_gt(size, 1024^2 - 64)
  })

  test_that("the prefix search finds a first character that fits", {
    encode <- function(text, truncated = FALSE, reserve = 0) {
      .jdv_object_encode(
        "v",
        1,
        NULL,
        NULL,
        list(type = "closure"),
        "register",
        list(.jdv_object_representation(
          "jdv.source",
          text,
          truncated = truncated
        )),
        reserve
      )
    }
    emoji <- "\U0001F600"
    one <- nchar(encode(emoji, truncated = TRUE)$open, type = "bytes")
    reserve <- .jdv_object_message_limit() - one
    fitted <- encode(paste0(emoji, strrep("\001", 3)), reserve = reserve)
    expect_identical(fitted$representations[[1L]]$data, emoji)
    expect_true(fitted$representations[[1L]]$metadata$truncated)
    # A line break is preferred only once the prefix is found, and never
    # leaves the text empty.
    fitted <- encode(
      paste0("\n", emoji, strrep("\001", 3)),
      reserve = reserve - 6
    )
    expect_true(nzchar(fitted$representations[[1L]]$data))
  })

  test_that("object views stay within an explicit work budget", {
    object_session()
    old <- options(jdv.max_work_bytes = 8192)
    on.exit(options(old), add = TRUE)
    long <- .jdv_object_representation("jdv.source", strrep("a", 100000))
    encoded <- .jdv_object_encode(
      "v",
      1,
      NULL,
      NULL,
      list(type = "closure"),
      "register",
      list(long)
    )
    expect_true(encoded$representations[[1L]]$metadata$truncated)
    # The budget is not raised: the same descriptor encodes within it.
    expect_identical(.jdv_json_encode(encoded$descriptor), encoded$open)
    body <- paste(rep(strrep("x", 99), 100), collapse = "\n")
    big <- source_text(paste0("function() {\n", body, "\n}"))
    registered <- jdv_register(big)
    open <- jdv_notifications()
    expect_lte(nchar(open, type = "bytes"), 8192)
    jdv_close(registered$id)
    jdv_notifications()
    # A budget too small for any descriptor opens nothing.
    options(jdv.max_work_bytes = 1024)
    expect_error(jdv_register(big), class = "jdv_error_limit_exceeded")
    expect_identical(jdv_notifications(), character())
  })

  test_that("source that cannot be read safely is deparsed", {
    local_mocked_bindings(
      .jdv_object_stored = function(env, name) {
        list(status = "opaque", value = NULL)
      }
    )
    f <- source_text("function(x) {\n  x # kept comment\n}")
    expect_null(.jdv_object_srcref_text(f))
    expect_identical(
      .jdv_object_builtin(f)[[1L]]$data,
      paste(deparse(f), collapse = "\n")
    )
  })

  test_that("large text is truncated to the text and message limits", {
    object_session()
    body <- paste(rep(strrep("x", 99), 20000), collapse = "\n")
    f <- source_text(paste0("function() {\n", body, "\n}"))
    params <- open_of(f)
    representation <- params$representations[[1L]]
    expect_true(representation$metadata$truncated)
    expect_lte(nchar(representation$data, type = "bytes"), 1024^2)
    expect_true(validUTF8(representation$data))
    # Without the kept source, as before R 4.6.0, the code is deparsed: the
    # source references on its braced block are not inspected.
    local({
      local_mocked_bindings(
        .jdv_object_stored = function(env, name) {
          list(status = "opaque", value = NULL)
        }
      )
      expect_identical(.jdv_object_scan(f), "ok")
      deparsed <- .jdv_object_builtin(f)[[1L]]
      expect_identical(deparsed$type, "jdv.source")
      expect_true(.jdv_object_fit_text(list(deparsed), 1024^2)[[
        1L
      ]]$metadata$truncated)
    })

    # Control characters take six bytes each in JSON.
    old <- options(jdv.max_message_bytes = 64 * 1024)
    on.exit(options(old), add = TRUE)
    controls <- source_text(paste0(
      "function() \"",
      strrep("\\001", 30000),
      "\""
    ))
    registered <- jdv_register(controls)
    messages <- jdv_notifications()
    open <- messages[[length(messages)]]
    expect_lte(nchar(open, type = "bytes"), 64 * 1024)
    params <- .jdv_json_parse(open, limit = 1e6)$params
    expect_true(params$representations[[1L]]$metadata$truncated)
    jdv_close(registered$id)
  })

  test_that("a view that cannot fit even cut is not registered", {
    object_session()
    before <- ls(.jdv_state$entries, all.names = TRUE)
    old <- options(jdv.max_message_bytes = 1024)
    on.exit(options(old), add = TRUE)
    expect_error(
      jdv_register(function(x) x, title = strrep("t", 2000)),
      class = "jdv_error_limit_exceeded"
    )
    expect_identical(ls(.jdv_state$entries, all.names = TRUE), before)
    expect_identical(jdv_notifications(), character())
  })

  test_that("object views are snapshots without paths, refresh, or tracking", {
    object_session()
    f <- function(x) {
      x
    }
    registered <- jdv_register(f)
    jdv_notifications()
    view <- list(view = registered$id, generation = registered$generation)
    for (method in c("view/refresh", "view/schema", "grid/rows")) {
      expect_identical(rpc(method, view)$error$code, "unsupported")
    }
    expect_identical(
      rpc("view/track", c(view, list(enabled = TRUE)))$error$code,
      "unsupported"
    )
    expect_identical(
      rpc("object/children", c(view, list(path = list())))$error$code,
      "unsupported"
    )
    expect_identical(
      rpc(
        "object/open",
        c(view, list(path = list(list(type = "index", index = 1))))
      )$error$code,
      "unsupported"
    )
    entry <- get(registered$id, envir = .jdv_state$entries)
    expect_null(entry$tree_value)
    expect_null(entry$source)
    closed <- rpc("view/close", view)
    expect_true(closed$result$closed)
  })

  test_that("a binding cannot be followed by an object view", {
    # Before R 4.6.0 jdv_binding() returns NULL, since no binding is followed.
    skip_if_not(.jdv_track_supported(), "Bindings are followed on R 4.6.0+")
    object_session()
    f <- function(x) {
      x
    }
    expect_error(
      jdv_register(f, binding = jdv_binding("f", environment())),
      "object view",
      class = "jdv_error_invalid_argument"
    )
    expect_identical(jdv_notifications(), character())
  })

  test_that("object/open opens a function child as an object view", {
    object_session()
    parent <- jdv_register(list(f = function(x) x, n = 1))
    jdv_notifications()
    view <- list(view = parent$id, generation = parent$generation)
    child <- rpc(
      "object/open",
      c(view, list(path = list(list(type = "index", index = 1))))
    )
    expect_identical(child$result$kind, "object")
    expect_identical(child$result$reason, "child")
    expect_identical(child$result$parent, parent$id)
    opens <- Filter(
      function(message) identical(message$method, "view/open"),
      lapply(jdv_notifications(), .jdv_json_parse, limit = 1e6)
    )
    expect_identical(opens[[1L]]$params$view, child$result$view)
    other <- rpc(
      "object/open",
      c(view, list(path = list(list(type = "index", index = 2))))
    )
    expect_identical(other$result$kind, "tree")
  })

  # Run `open` with 100 long warnings raised while the representations are made,
  # and return the raw response and the view/open notifications.
  open_with_warnings <- function(open) {
    original <- .jdv_object_generate
    local_mocked_bindings(
      .jdv_object_generate = function(x) {
        for (index in seq_len(100L)) {
          warning(strrep("w", 600L), call. = FALSE)
        }
        original(x)
      }
    )
    raw <- open()
    opens <- Filter(
      function(message) identical(message$method, "view/open"),
      lapply(jdv_notifications(), .jdv_json_parse, limit = 1e7)
    )
    list(raw = raw, response = .jdv_json_parse(raw, limit = 1e7), opens = opens)
  }

  test_that("the response that opens an object view fits with its warnings", {
    object_session()
    old <- options(jdv.max_message_bytes = 128 * 1024)
    on.exit(options(old), add = TRUE)
    body <- paste(rep(strrep("x", 99), 1200), collapse = "\n")
    big <- source_text(paste0("function() {\n", body, "\n}"))
    parent <- jdv_register(list(f = big))
    res_assign(jdvres_big = big)
    jdv_notifications()
    requests <- list(function() {
      jdv_rpc(.jdv_json_encode(list(
        id = 1,
        method = "object/open",
        params = list(
          view = parent$id,
          generation = parent$generation,
          path = list(list(type = "index", index = 1))
        )
      )))
    })
    open_resource <- function() {
      jdv_rpc(.jdv_json_encode(list(
        id = 2,
        method = "resources/open",
        params = list(node = "b:jdvres_big")
      )))
    }
    # Before R 4.6.0 a binding of the global environment cannot be read
    # without evaluating it, so resources/open opens nothing.
    if (.jdv_track_supported()) {
      requests <- c(requests, open_resource)
    } else {
      expect_identical(
        .jdv_json_parse(open_resource())$error$code,
        "unavailable"
      )
      expect_identical(jdv_notifications(), character())
    }
    for (request in requests) {
      opened <- open_with_warnings(request)
      expect_lte(nchar(opened$raw, type = "bytes"), 128 * 1024)
      expect_length(opened$response$warnings, 100L)
      expect_identical(opened$response$result$kind, "object")
      expect_length(opened$opens, 1L)
      expect_lte(
        nchar(.jdv_json_encode(opened$opens[[1L]], 1e7), type = "bytes"),
        128 * 1024
      )
      expect_identical(
        opened$opens[[1L]]$params$representations,
        opened$response$result$representations
      )
      expect_true(opened$response$result$representations[[
        1L
      ]]$metadata$truncated)
    }
  })

  test_that("an object view whose response cannot fit opens nothing", {
    object_session()
    old <- options(jdv.max_message_bytes = 32 * 1024)
    on.exit(options(old), add = TRUE)
    parent <- jdv_register(list(f = function(x) x))
    jdv_notifications()
    before <- ls(.jdv_state$entries, all.names = TRUE)
    opened <- open_with_warnings(function() {
      jdv_rpc(.jdv_json_encode(list(
        id = 1,
        method = "object/open",
        params = list(
          view = parent$id,
          generation = parent$generation,
          path = list(list(type = "index", index = 1))
        )
      )))
    })
    expect_identical(opened$response$error$code, "limit_exceeded")
    expect_length(opened$opens, 0L)
    expect_identical(ls(.jdv_state$entries, all.names = TRUE), before)
  })

  test_that("resources/open opens a function as an untracked object view", {
    skip_if_not(.jdv_track_supported(), "Bindings are read safely on R 4.6.0+")
    object_session()
    res_assign(jdvres_fun = function(x) x + 1)
    opened <- res_rpc("resources/open", list(node = "b:jdvres_fun"))
    expect_identical(opened$result$kind, "object")
    expect_identical(opened$result$reason, "resource")
    expect_null(opened$result$tracking)
    expect_false(isTRUE(.jdv_state$tracking))
  })

  test_that("refresh keeps the existing tree and grid rules", {
    object_session()
    registered <- jdv_register(list(1))
    jdv_notifications()
    entry <- get(registered$id, envir = .jdv_state$entries)
    .jdv_update_view(entry, function(x) x, NULL, NULL)
    open <- .jdv_json_parse(jdv_notifications(), limit = 1e6)
    expect_identical(open$params$kind, "tree")
    expect_identical(open$params$generation, 2)
  })

  test_that("handles keep their grid and tree choice", {
    object_session()
    handle <- jdv_handle(list(f = function(x) x))
    child <- jdv_handle_open(handle, list(list(type = "index", index = 1)))
    descriptor <- .jdv_json_parse(jdv_handle_descriptor(child))
    expect_identical(descriptor$kind, "tree")
  })
})
