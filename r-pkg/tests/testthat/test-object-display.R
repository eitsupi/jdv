local({
  initial_session <- save_notification_session()
  on.exit(restore_notification_session(initial_session), add = TRUE)

  object_kinds <- list(view_kinds = c("grid", "tree", "object"))

  rpc <- function(method, params) {
    request <- list(id = 1, method = method, params = params)
    .jdv_json_parse(jdv_rpc(.jdv_json_encode(request)), limit = 1e8)
  }

  object_session <- function(host = object_kinds, .env = parent.frame()) {
    skip_if_not_installed("withr")
    jdv_disconnect()
    withr::defer(jdv_disconnect(), envir = .env)
    jdv_session_start(host = host)
    jdv_notifications()
  }

  opened <- function() {
    Filter(
      function(message) identical(message$method, "view/open"),
      lapply(jdv_notifications(), .jdv_json_parse, limit = 1e8)
    )
  }

  open_of <- function(x, ...) {
    registered <- jdv_register(x, ...)
    for (message in opened()) {
      if (identical(message$params$view, registered$id)) {
        return(message$params)
      }
    }
    stop("no view/open")
  }

  entries <- function() {
    ls(.jdv_state$entries, all.names = TRUE)
  }

  # A value of class "jdvdisp_trap" counts the calls of its print and
  # jdv_source() methods, and of format(), which print methods may use.
  counts <- new.env()
  trap <- function(x = list(1)) {
    structure(x, class = "jdvdisp_trap")
  }
  # S3 methods defined in the global environment are found by dispatch from
  # the jdv namespace, whose parents end there.
  local_methods <- function(methods, .env = parent.frame()) {
    skip_if_not_installed("withr")
    for (name in names(methods)) {
      assign(name, methods[[name]], envir = globalenv())
    }
    withr::defer(
      suppressWarnings(rm(list = names(methods), envir = globalenv())),
      envir = .env
    )
  }
  local_trap <- function(.env = parent.frame()) {
    counts$print <- 0L
    counts$source <- 0L
    counts$format <- 0L
    local_methods(
      list(
        print.jdvdisp_trap = function(x, ...) {
          counts$print <- counts$print + 1L
          cat("trap printed\n")
          invisible(x)
        },
        format.jdvdisp_trap = function(x, ...) {
          counts$format <- counts$format + 1L
          "trap"
        },
        jdv_source.jdvdisp_trap = function(x, ...) {
          counts$source <- counts$source + 1L
          NextMethod()
        }
      ),
      .env = .env
    )
  }

  # Tests of printed output need a session that can capture it; elsewhere
  # "print" is unsupported, which other tests check.
  skip_if_no_print <- function() {
    skip_if_not(
      .jdv_object_print_supported(),
      "Printed output cannot be captured in this session"
    )
  }

  test_that("display selects the view for each kind of value", {
    object_session()
    f <- function(x) {
      x + 1
    }
    expect_identical(open_of(f)$kind, "object")
    expect_identical(open_of(f, display = "auto")$kind, "object")
    expect_identical(open_of(f, display = "tree")$kind, "tree")
    expect_identical(open_of(f, display = "object")$kind, "object")
    if (.jdv_object_print_supported()) {
      printed <- open_of(f, display = "print")
      expect_identical(printed$kind, "object")
      expect_identical(printed$representations[[1L]]$type, "jdv.text")
      expect_match(printed$representations[[1L]]$data, "x + 1", fixed = TRUE)
    }

    df <- data.frame(a = 1:2)
    expect_identical(open_of(df)$kind, "grid")
    expect_error(
      jdv_register(df, display = "tree"),
      "grid",
      class = "jdv_error_unsupported"
    )
    as_object <- open_of(df, display = "object")
    expect_identical(as_object$kind, "object")
    expect_match(as_object$representations[[1L]]$data, "data.frame")
    if (.jdv_object_print_supported()) {
      as_print <- open_of(df, display = "print")
      expect_match(as_print$representations[[1L]]$data, "a\n1 1", fixed = TRUE)
    }

    listed <- list(a = 1)
    expect_identical(open_of(listed)$kind, "tree")
    expect_identical(open_of(listed, display = "tree")$kind, "tree")
    expect_identical(open_of(listed, display = "object")$kind, "object")

    expressions <- expression(a + 1)
    expect_identical(open_of(expressions)$kind, "tree")
    expect_identical(
      open_of(expressions, display = "object")$representations[[1L]]$type,
      "jdv.source"
    )
  })

  test_that("print runs show() for an S4 object", {
    skip_if_no_print()
    object_session()
    methods::setClass("jdvDisplayShown", representation(x = "numeric"))
    on.exit(methods::removeClass("jdvDisplayShown"), add = TRUE)
    methods::setMethod("show", "jdvDisplayShown", function(object) {
      cat("shown", object@x, "\n")
    })
    value <- methods::new("jdvDisplayShown", x = 3)
    printed <- open_of(value, display = "print")
    expect_identical(printed$representations[[1L]]$data, "shown 3 \n")
  })

  test_that("display must be exactly one of the names", {
    object_session()
    invalid <- list(
      "p",
      "Print",
      NA_character_,
      c("auto", "tree"),
      c("auto", "tree", "object", "print"),
      structure("object", class = "jdvdisp_name"),
      factor("object"),
      1
    )
    for (display in invalid) {
      expect_error(
        jdv_register(list(1), display = display),
        "'display'",
        class = "jdv_error_invalid_argument"
      )
    }
    expect_identical(entries(), character())
  })

  test_that("a named display is the plain name it holds", {
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    choices <- c(look = "object", run = "print")
    params <- open_of(trap(), display = choices["look"])
    expect_identical(params$kind, "object")
    expect_identical(params$type, "list")
    expect_identical(
      c(counts$print, counts$source, counts$format),
      c(0L, 0L, 0L)
    )
    if (.jdv_object_print_supported()) {
      open_of(trap(), display = choices["run"])
      expect_identical(counts$print, 1L)
    }
    expect_identical(
      .jdv_display_arg(structure("tree", names = "a", extra = 1)),
      "tree"
    )
  })

  test_that("an invalid title fails before the value is printed", {
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    expect_error(jdv_register(trap(), title = NA_character_, display = "print"))
    expect_error(jdv_register(trap(), title = c("a", "b"), display = "print"))
    expect_identical(counts$print, 0L)
    expect_identical(entries(), character())
  })

  test_that("a host without object views gets no object or print view", {
    object_session(host = NULL)
    f <- function(x) {
      x
    }
    expect_identical(open_of(f)$kind, "tree")
    expect_identical(open_of(f, display = "tree")$kind, "tree")
    before <- entries()
    for (display in c("object", "print")) {
      expect_error(
        jdv_register(f, display = display),
        "does not accept object views",
        class = "jdv_error_unsupported"
      )
    }
    expect_identical(entries(), before)
  })

  test_that("display object reads the value without dispatching on it", {
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    value <- trap()
    params <- open_of(value, display = "object")
    expect_identical(params$kind, "object")
    expect_match(params$representations[[1L]]$data, "jdvdisp_trap")
    expect_identical(
      c(counts$print, counts$source, counts$format),
      c(0L, 0L, 0L)
    )

    parent <- jdv_register(list(value))
    jdv_notifications()
    child <- rpc(
      "object/open",
      list(
        view = parent$id,
        generation = parent$generation,
        path = list(list(type = "index", index = 1)),
        display = "object"
      )
    )
    expect_identical(child$result$kind, "object")
    expect_identical(
      c(counts$print, counts$source, counts$format),
      c(0L, 0L, 0L)
    )

    res_assign(jdvres_trap = value)
    resource <- res_rpc(
      "resources/open",
      list(node = "b:jdvres_trap", display = "object")
    )
    if (is.null(resource$error)) {
      expect_identical(resource$result$kind, "object")
    } else {
      # Older R cannot read bindings, which fails before anything runs.
      expect_false(.jdv_track_supported())
    }
    expect_identical(
      c(counts$print, counts$source, counts$format),
      c(0L, 0L, 0L)
    )
  })

  test_that("print runs the method once per request and never otherwise", {
    skip_if_no_print()
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    value <- trap()
    params <- open_of(value, display = "print")
    expect_identical(params$representations[[1L]]$data, "trap printed\n")
    expect_identical(counts$print, 1L)

    parent <- jdv_register(list(value))
    jdv_notifications()
    base <- list(
      view = parent$id,
      generation = parent$generation,
      path = list(list(type = "index", index = 1))
    )
    child <- rpc("object/open", c(base, list(display = "print")))
    expect_identical(child$result$kind, "object")
    expect_identical(counts$print, 2L)
    # Invalid options fail before the method runs.
    bad <- rpc("object/open", c(base, list(display = "print", mode = "bad")))
    expect_identical(bad$error$code, "invalid_request")
    stale <- rpc(
      "object/open",
      c(
        list(view = parent$id, generation = parent$generation + 1),
        base["path"],
        list(display = "print")
      )
    )
    expect_false(is.null(stale$error))
    expect_identical(counts$print, 2L)
    # Opening the structure, listing children, and the default open do not
    # print.
    rpc("object/children", base[c("view", "generation")])
    rpc("object/open", base)
    rpc("object/open", c(base, list(display = "tree")))
    expect_identical(counts$print, 2L)
  })

  test_that("resources/open prints a readable binding once", {
    skip_if_no_print()
    skip_if_not(.jdv_track_supported(), "Bindings are read safely on R 4.6.0+")
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    res_assign(jdvres_trap = trap())
    opened_view <- res_rpc(
      "resources/open",
      list(node = "b:jdvres_trap", display = "print")
    )
    expect_identical(opened_view$result$kind, "object")
    expect_null(opened_view$result$tracking)
    expect_identical(counts$print, 1L)
    # A binding that cannot be read without evaluating it is not printed.
    delayedAssign("jdvres_lazy", trap(), assign.env = globalenv())
    res_cleanup("jdvres_lazy")
    lazy <- res_rpc(
      "resources/open",
      list(node = "b:jdvres_lazy", display = "print")
    )
    expect_identical(lazy$error$code, "unavailable")
    expect_identical(counts$print, 1L)
    # The tree display follows the variable as before.
    tree <- res_rpc(
      "resources/open",
      list(node = "b:jdvres_trap", display = "tree")
    )
    expect_identical(tree$result$kind, "tree")
    expect_identical(tree$result$tracking$name, "jdvres_trap")
    expect_identical(counts$print, 1L)
  })

  test_that("print runs the method of the value that was passed", {
    skip_if_no_print()
    object_session()
    local_methods(list(
      print.jdvdisp_outer = function(x, ...) cat("outer\n"),
      print.jdvdisp_inner = function(x, ...) cat("inner\n"),
      jdv_source.jdvdisp_outer = function(x, ...) {
        structure(
          list(kind = "tree", data = structure(1:3, class = "jdvdisp_inner")),
          class = "jdv_tree_source"
        )
      }
    ))
    value <- structure(list(), class = "jdvdisp_outer")
    params <- open_of(value, display = "print")
    expect_identical(params$representations[[1L]]$data, "outer\n")
    # The descriptor describes the printed value, not the adapted one.
    expect_identical(params$type, "list")
    expect_identical(unlist(params$class), "jdvdisp_outer")
    parent <- jdv_register(list(value))
    jdv_notifications()
    child <- rpc(
      "object/open",
      list(
        view = parent$id,
        generation = parent$generation,
        path = list(list(type = "index", index = 1)),
        display = "print"
      )
    )
    expect_identical(child$result$representations[[1L]]$data, "outer\n")
    expect_identical(child$result$type, "list")
    expect_identical(unlist(child$result$class), "jdvdisp_outer")
  })

  test_that("print on older R runs once for a direct call", {
    skip_if_no_print()
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    local_mocked_bindings(.jdv_track_supported = function() FALSE)
    params <- open_of(trap(), display = "print")
    expect_identical(params$kind, "object")
    expect_identical(counts$print, 1L)
  })

  test_that("request display names are checked against the hello", {
    object_session()
    parent <- jdv_register(list(function(x) x))
    jdv_notifications()
    base <- list(
      view = parent$id,
      generation = parent$generation,
      path = list(list(type = "index", index = 1))
    )
    for (display in list("p", "", "Print", NULL, 1, list("auto"))) {
      response <- rpc("object/open", c(base, list(display = display)))
      expect_identical(response$error$code, "invalid_request")
    }
    children <- rpc(
      "object/children",
      c(base[c("view", "generation")], list(display = "auto"))
    )
    expect_identical(children$error$code, "invalid_request")
    expect_identical(
      rpc("object/open", c(base, list(display = "tree")))$result$kind,
      "tree"
    )

    # A session that listed no displays accepts none, while omitting the
    # parameter keeps the default.
    object_session(host = NULL)
    parent <- jdv_register(list(function(x) x))
    jdv_notifications()
    base$view <- parent$id
    base$generation <- parent$generation
    for (display in c("auto", "tree", "object", "print")) {
      response <- rpc("object/open", c(base, list(display = display)))
      expect_identical(response$error$code, "unsupported")
    }
    expect_identical(rpc("object/open", base)$result$kind, "tree")
  })

  test_that("print is offered only where output can be captured", {
    skip_if_not_installed("withr")
    local_mocked_bindings(.jdv_object_print_supported = function() FALSE)
    object_session()
    local_trap()
    hello_displays <- .jdv_state$session_displays
    expect_identical(hello_displays, c("auto", "tree", "object"))
    parent <- jdv_register(list(1))
    jdv_notifications()
    response <- rpc(
      "object/open",
      list(
        view = parent$id,
        generation = parent$generation,
        path = list(list(type = "index", index = 1)),
        display = "print"
      )
    )
    expect_identical(response$error$code, "unsupported")
    # The R API checks support when it is called.
    expect_error(
      jdv_register(1, display = "print"),
      "UTF-8",
      class = "jdv_error_unsupported"
    )
    # Nothing is printed where the output cannot be captured.
    expect_error(
      jdv_register(trap(), display = "print"),
      class = "jdv_error_unsupported"
    )
    expect_identical(
      rpc(
        "object/open",
        list(
          view = parent$id,
          generation = parent$generation,
          path = list(list(type = "index", index = 1)),
          display = "print"
        )
      )$error$code,
      "unsupported"
    )
    expect_identical(counts$print, 0L)
    # The other displays are unaffected.
    expect_identical(open_of(trap(), display = "object")$kind, "object")
    expect_identical(open_of(trap(), display = "tree")$kind, "tree")
  })

  test_that("a print that was not offered stays unavailable to requests", {
    skip_if_not_installed("withr")
    supported <- FALSE
    local_mocked_bindings(.jdv_object_print_supported = function() supported)
    object_session()
    supported <- TRUE
    parent <- jdv_register(list(1))
    jdv_notifications()
    response <- rpc(
      "object/open",
      list(
        view = parent$id,
        generation = parent$generation,
        path = list(list(type = "index", index = 1)),
        display = "print"
      )
    )
    expect_identical(response$error$code, "unsupported")
  })

  test_that("a binding conflicts with a display that opens an object view", {
    skip_if_not(.jdv_track_supported(), "Bindings are followed on R 4.6.0+")
    skip_if_not_installed("withr")
    object_session()
    local_trap()
    value <- trap()
    binding <- jdv_binding("value", environment())
    if (.jdv_object_print_supported()) {
      expect_error(
        jdv_register(value, binding = binding, display = "print"),
        "'binding' cannot be used with display = \"print\".*display = \"tree\"",
        class = "jdv_error_invalid_argument"
      )
    }
    expect_error(
      jdv_register(value, binding = binding, display = "object"),
      "'binding' cannot be used with display = \"object\".*display = \"tree\"",
      class = "jdv_error_invalid_argument"
    )
    expect_identical(counts$print, 0L)
    df <- data.frame(a = 1)
    expect_error(
      jdv_register(
        df,
        binding = jdv_binding("df", environment()),
        display = "object"
      ),
      "display = \"auto\"",
      class = "jdv_error_invalid_argument"
    )
    f <- function(x) {
      x
    }
    tracked <- jdv_register(
      f,
      binding = jdv_binding("f", environment()),
      display = "tree"
    )
    expect_identical(
      get(tracked$id, envir = .jdv_state$entries)$track_name,
      "f"
    )
    expect_identical(
      sum(vapply(
        entries(),
        function(id) {
          identical(get(id, envir = .jdv_state$entries)$mode, "object")
        },
        logical(1L)
      )),
      0L
    )
  })

  test_that("a forced tree stays a tree when it is refreshed", {
    object_session()
    f <- function(x) {
      x
    }
    registered <- jdv_register(f, display = "tree")
    jdv_notifications()
    entry <- get(registered$id, envir = .jdv_state$entries)
    .jdv_update_view(entry, function(y) y, NULL, NULL)
    open <- .jdv_json_parse(jdv_notifications(), limit = 1e6)
    expect_identical(open$params$kind, "tree")
    expect_identical(open$params$generation, 2)
  })

  test_that("a session that ends while printing registers nothing", {
    skip_if_no_print()
    skip_if_not_installed("withr")
    object_session()
    local_methods(list(
      print.jdvdisp_ender = function(x, ...) {
        jdv_disconnect()
        cat("ended\n")
        invisible(x)
      }
    ))
    value <- structure(list(1), class = "jdvdisp_ender")
    expect_error(jdv_register(value, display = "print"), class = "jdv_error")
    expect_identical(entries(), character())
  })
})
