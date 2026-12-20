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

  test_that("hello lists view kinds and displays when objects are accepted", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    jdv_session_start(host = list(view_kinds = c("tree", "object", "grid")))
    hello <- .jdv_json_parse(jdv_notifications(), limit = 1e6)
    expect_identical(hello$method, "hello")
    expect_identical(
      unlist(hello$params$view_kinds),
      c("grid", "tree", "object")
    )
    expect_identical(unlist(hello$params$displays), c("auto", "tree", "object"))
    # A host without object views receives the hello it knew.
    jdv_disconnect()
    jdv_session_start(host = list(view_kinds = c("grid", "tree")))
    hello <- .jdv_json_parse(jdv_notifications(), limit = 1e6)
    expect_false(any(c("view_kinds", "displays") %in% names(hello$params)))
  })

  test_that("a closure shows the source kept in memory", {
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
    expect_identical(.jdv_object_cut("abcdefgh\nij", 10), "abcdefgh")
    expect_identical(.jdv_object_cut("ab\ncdefghijkl", 10), "ab\ncdefghi")
    expect_identical(.jdv_object_cut("\u00e9", 1), "")
    expect_true(validUTF8(.jdv_object_cut(strrep("\u00e9", 100), 51)))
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

  test_that("resources/open opens a function as an untracked object view", {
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
