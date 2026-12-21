# Children below the bindings of the global environment. The helpers
# res_session(), res_assign(), res_children(), res_rpc() and res_child_of()
# come from helper-resources.R.

# The page of children of `label` at the root, listed with a token unless
# `checked` is FALSE. Before R 4.6.0 a binding cannot be read without
# evaluating it, so nothing below the root is listed and the test is skipped.
nest_expand <- function(label, checked = TRUE) {
  skip_if_not(
    .jdv_track_supported(),
    "Listing below the root needs R 4.6.0 or later"
  )
  root <- if (checked) {
    res_children(want_token = TRUE, limit = 500)$result
  } else {
    res_children(limit = 500)$result
  }
  node <- res_child_of(root, label)
  expect_false(is.null(node))
  page <- if (checked) {
    res_children(node = node$id, token = root$token)
  } else {
    res_children(node = node$id)
  }
  expect_null(page$error)
  page$result
}

nest_labels <- function(page) {
  vapply(page$children, `[[`, "", "label")
}

test_that("before R 4.6.0 nothing below the root is listed", {
  skip_if(.jdv_track_supported())
  res_session()
  res_assign(jdvnest_old = list(a = list(1)), jdvnest_old_env = new.env())
  root <- res_children(want_token = TRUE, limit = 500)$result
  for (label in c("jdvnest_old", "jdvnest_old_env")) {
    node <- res_child_of(root, label)
    expect_identical(node$unavailable, "opaque_binding")
    expect_false(node$has_children)
    page <- res_children(node = node$id, token = root$token)
    expect_null(page$error)
    expect_length(page$result$children, 0)
  }
})

test_that("lists, pairlists and expressions list their elements", {
  res_session()
  res_assign(
    jdvnest_list = list(a = 1:3, 2, a = "dup"),
    jdvnest_pairs = pairlist(x = 1, 2),
    jdvnest_expr = expression(a + b, 1)
  )
  page <- nest_expand("jdvnest_list")
  expect_identical(nest_labels(page), c("a", "[[2]]", "a"))
  expect_identical(page$total_children, 3)
  ids <- vapply(page$children, `[[`, "", "id")
  expect_identical(anyDuplicated(ids), 0L)
  first <- page$children[[1]]
  expect_identical(first$kind, "value")
  expect_identical(first$type, "integer")
  expect_identical(first$length, 3)
  expect_false(first$has_children)
  expect_true(first$viewable)

  expect_identical(nest_labels(nest_expand("jdvnest_pairs")), c("x", "[[2]]"))
  expr <- nest_expand("jdvnest_expr")
  expect_identical(nest_labels(expr), c("[[1]]", "[[2]]"))
  expect_identical(expr$children[[1]]$type, "language")
})

test_that("environments list their bindings without evaluating them", {
  skip_if_not(.jdv_track_supported())
  res_session()
  env <- new.env()
  assign("b", 1, envir = env)
  assign("A", 2, envir = env)
  assign(".hidden", 3, envir = env)
  evaluated <- 0L
  delayedAssign("lazy", stop("evaluated"), assign.env = env)
  makeActiveBinding(
    "active",
    function() {
      evaluated <<- evaluated + 1L
      1
    },
    env
  )
  res_assign(jdvnest_env = env)
  page <- nest_expand("jdvnest_env")
  # The byte order of the UTF-8 names, as at the root.
  expect_identical(nest_labels(page), c(".hidden", "A", "active", "b", "lazy"))
  by_label <- stats::setNames(page$children, nest_labels(page))
  expect_true(by_label$.hidden$hidden)
  expect_identical(by_label$lazy$unavailable, "delayed_binding")
  expect_identical(by_label$active$unavailable, "active_binding")
  expect_false(by_label$lazy$viewable)
  expect_identical(evaluated, 0L)
  opened <- res_rpc("resources/open", list(node = by_label$active$id))
  expect_identical(opened$error$code, "unavailable")
  expect_identical(evaluated, 0L)
})

test_that("S4 objects list their slots without .Data or class", {
  res_session()
  methods::setClass(
    "JdvNestSlots",
    representation(x = "numeric", y = "list"),
    contains = "list",
    where = globalenv()
  )
  on.exit(methods::removeClass("JdvNestSlots", where = globalenv()), add = TRUE)
  res_assign(
    jdvnest_s4 = methods::new("JdvNestSlots", list(1), x = 1, y = list())
  )
  page <- nest_expand("jdvnest_s4")
  expect_setequal(nest_labels(page), c("x", "y"))
  expect_false(res_child_of(page, "y")$has_children)
})

test_that("data frame entries carry stored dimensions and columns", {
  res_session()
  res_assign(jdvnest_holder = list(df = mtcars, m = matrix(1:6, 2)))
  page <- nest_expand("jdvnest_holder")
  df <- res_child_of(page, "df")
  expect_identical(df$kind, "table")
  expect_identical(df$dim, list(32, 11))
  expect_true(df$has_children)
  expect_identical(res_child_of(page, "m")$dim, list(2, 3))
  columns <- res_children(node = df$id)$result
  expect_identical(nest_labels(columns), names(mtcars))
})

test_that("listing calls no method of the listed classes", {
  res_session()
  called <- character()
  for (generic in c("length", "dim", "names", "[", "[[", "format", "print")) {
    local({
      g <- generic
      registerS3method(
        g,
        "jdvnest_trap",
        function(x, ...) {
          called <<- c(called, g)
          stop("method called")
        },
        envir = globalenv()
      )
    })
  }
  trap <- structure(list(a = 1, b = list(c = 2)), class = "jdvnest_trap")
  res_assign(jdvnest_trap = trap, jdvnest_box = list(inner = trap))
  page <- nest_expand("jdvnest_box")
  inner <- res_child_of(page, "inner")
  expect_true(inner$has_children)
  expect_identical(inner$length, 2)
  deeper <- res_children(node = inner$id)$result
  expect_identical(nest_labels(deeper), c("a", "b"))
  expect_identical(called, character())
})

test_that("cycles stop expansion and the global environment is not relisted", {
  res_session()
  env <- new.env()
  env$self <- env
  res_assign(jdvnest_cycle = env, jdvnest_global = list(g = globalenv()))
  self <- res_child_of(nest_expand("jdvnest_cycle"), "self")
  expect_identical(self$unavailable, "cycle")
  expect_false(self$has_children)
  expect_true(self$viewable)
  g <- res_child_of(nest_expand("jdvnest_global"), "g")
  expect_identical(g$unavailable, "cycle")
  expect_false(g$has_children)
})

test_that("expansion stops at the depth limit", {
  skip_if_not(.jdv_track_supported())
  res_session()
  value <- 1
  for (i in seq_len(.jdv_tree_path_limit + 1L)) {
    value <- list(value)
  }
  res_assign(jdvnest_deep = value)
  root <- res_children(limit = 500)$result
  node <- res_child_of(root, "jdvnest_deep")
  depth <- 0L
  while (isTRUE(node$has_children)) {
    page <- res_children(node = node$id)$result
    expect_null(page$error)
    node <- page$children[[1]]
    depth <- depth + 1L
  }
  expect_identical(depth, .jdv_tree_path_limit)
  expect_true(node$viewable)
})

test_that("long pairlists list up to the traversal limit", {
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(
    jdvnest_ok = as.pairlist(as.list(seq_len(5000))),
    jdvnest_long = as.pairlist(as.list(seq_len(5001)))
  )
  root <- res_children(limit = 500)$result
  ok <- res_child_of(root, "jdvnest_ok")
  expect_true(ok$has_children)
  page <- res_children(node = ok$id, offset = 4900, limit = 500)$result
  expect_length(page$children, 100)
  expect_null(page$next_offset)
  long <- res_child_of(root, "jdvnest_long")
  expect_false(long$has_children)
  expect_identical(res_children(node = long$id)$error$code, "limit_exceeded")
})

test_that("children page through next_offset below the root", {
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(jdvnest_many = as.list(seq_len(1200)))
  root <- res_children(limit = 500)$result
  node <- res_child_of(root, "jdvnest_many")
  seen <- character()
  offset <- 0
  repeat {
    page <- res_children(node = node$id, offset = offset, limit = 500)$result
    seen <- c(seen, nest_labels(page))
    if (is.null(page$next_offset)) {
      break
    }
    offset <- page$next_offset
  }
  expect_identical(seen, paste0("[[", seq_len(1200), "]]"))
})

test_that("a node of the wrong kind for its container is unavailable", {
  res_session()
  res_assign(jdvnest_shape = list(a = 1))
  slot <- .jdv_resource_child_id(
    "b:jdvnest_shape",
    list(type = "slot", name = "a"),
    1
  )
  expect_identical(res_children(node = slot)$error$code, "unavailable")
  beyond <- .jdv_resource_child_id(
    "b:jdvnest_shape",
    list(type = "index", index = 2),
    1
  )
  expect_identical(res_children(node = beyond)$error$code, "unavailable")
  expect_identical(
    res_rpc("resources/open", list(node = beyond))$error$code,
    "unavailable"
  )
})

test_that("a child opens as its own view without following the binding", {
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(jdvnest_open = list(df = mtcars, `odd name` = list(1)))
  page <- nest_expand("jdvnest_open")
  df <- res_child_of(page, "df")
  opened <- res_rpc(
    "resources/open",
    list(node = df$id, token = page$token, track = TRUE)
  )
  expect_null(opened$error)
  expect_identical(opened$result$title, "jdvnest_open$df")
  expect_identical(opened$result$kind, "grid")
  expect_null(opened$result$tracking)
  odd <- res_child_of(page, "odd name")
  titled <- res_rpc("resources/open", list(node = odd$id))
  expect_identical(titled$result$title, "jdvnest_open$`odd name`")
  jdv_close(opened$result$view)
  expect_null(res_children(node = df$id)$error)
})

test_that("checked selections below the root detect changes on their path", {
  skip_if_not(.jdv_track_supported())
  res_session()
  methods::setClass(
    "JdvNestCheck",
    representation(s = "numeric"),
    where = globalenv()
  )
  on.exit(methods::removeClass("JdvNestCheck", where = globalenv()), add = TRUE)
  env <- new.env()
  env$b <- 1
  res_assign(
    jdvnest_chk = list(a = list(x = 1), b = 2),
    jdvnest_chk_env = env,
    jdvnest_chk_s4 = methods::new("JdvNestCheck", s = 1)
  )
  open_at <- function(label, child) {
    page <- nest_expand(label)
    node <- res_child_of(page, child)$id
    function() {
      res_rpc("resources/open", list(node = node, token = page$token))$error
    }
  }
  # A different value of another type at the same position.
  check <- open_at("jdvnest_chk", "b")
  assign("jdvnest_chk", list(a = list(x = 1), b = "two"), globalenv())
  expect_identical(check()$details$reason, "stale")
  # The same position under another name.
  check <- open_at("jdvnest_chk", "b")
  assign("jdvnest_chk", list(a = list(x = 1), c = "two"), globalenv())
  expect_identical(check()$details$reason, "stale")
  # A reassigned parent whose child no longer exists.
  check <- open_at("jdvnest_chk", "a")
  assign("jdvnest_chk", list(a = 1), globalenv())
  expect_identical(check()$details$reason, "stale")
  # A removed environment binding.
  check <- open_at("jdvnest_chk_env", "b")
  rm("b", envir = env)
  expect_identical(check()$details$reason, "stale")
  # A replaced slot of another length.
  check <- open_at("jdvnest_chk_s4", "s")
  slot_value <- get("jdvnest_chk_s4", globalenv())
  slot_value@s <- c(1, 2)
  assign("jdvnest_chk_s4", slot_value, globalenv())
  expect_identical(check()$details$reason, "stale")
})

test_that("an equal replacement is detected only after explicit invalidation", {
  skip_if_not(.jdv_track_supported())
  res_session()
  env <- new.env()
  env$b <- 1
  res_assign(jdvnest_same = list(b = 1), jdvnest_same_env = env)
  page <- nest_expand("jdvnest_same")
  node <- res_child_of(page, "b")$id
  assign("jdvnest_same", list(b = 2), globalenv())
  # Same name, type and size: the listing cannot tell the values apart.
  expect_null(res_rpc(
    "resources/open",
    list(node = node, token = page$token)
  )$error)
  # A binding removed and created again with an equal description.
  page <- nest_expand("jdvnest_same_env")
  node <- res_child_of(page, "b")$id
  rm("b", envir = env)
  env$b <- 3
  expect_null(res_children(node = node, token = page$token)$error)
  expect_identical(
    res_rpc("resources/invalidate", list())$result$invalidated,
    TRUE
  )
  expect_identical(
    res_children(node = node, token = page$token)$error$details$reason,
    "stale"
  )
})

test_that("checked continuation below the root detects shifted boundaries", {
  skip_if_not(.jdv_track_supported())
  res_session()
  env <- new.env()
  for (name in c("b", "c", "d")) {
    assign(name, 1, envir = env)
  }
  res_assign(
    jdvnest_cont = env,
    jdvnest_cont_list = list(p = list(a = 1, b = 2, c = 3), q = list(1, 2, 3))
  )
  root <- res_children(want_token = TRUE, limit = 500)$result
  parent <- res_child_of(root, "jdvnest_cont")$id
  first <- res_children(node = parent, token = root$token, limit = 1)$result
  expect_identical(nest_labels(first), "b")
  # Insert before the boundary and remove after it: the count is unchanged.
  rm("d", envir = env)
  assign("a", 1, envir = env)
  more <- res_children(
    node = parent,
    offset = first$next_offset,
    token = first$token,
    limit = 1
  )
  expect_identical(more$error$details$reason, "stale")

  # Positions keep their ids, so the element name at the boundary is checked.
  list_page <- nest_expand("jdvnest_cont_list")
  p <- res_child_of(list_page, "p")$id
  first <- res_children(node = p, token = list_page$token, limit = 1)$result
  assign(
    "jdvnest_cont_list",
    list(p = list(z = 0, a = 1, b = 2), q = list(1, 2, 3)),
    globalenv()
  )
  more <- res_children(
    node = p,
    offset = first$next_offset,
    token = first$token,
    limit = 1
  )
  expect_identical(more$error$details$reason, "stale")

  # The parent's own position is checked as well.
  list_page <- nest_expand("jdvnest_cont_list")
  p <- res_child_of(list_page, "p")$id
  first <- res_children(node = p, token = list_page$token, limit = 1)$result
  assign(
    "jdvnest_cont_list",
    list(r = list(a = 1, b = 2, c = 3), q = list(1, 2, 3)),
    globalenv()
  )
  more <- res_children(
    node = p,
    offset = first$next_offset,
    token = first$token,
    limit = 1
  )
  expect_identical(more$error$details$reason, "stale")
})

test_that("lazy Arrow and Polars objects are listed without running them", {
  skip_if_not_installed("arrow")
  res_session()
  tbl <- arrow::arrow_table(x = 1:3, y = c("a", "b", "c"))
  query <- dplyr::filter(tbl, x > 1)
  res_assign(jdvnest_arrow = list(tbl = tbl, query = query))
  if (requireNamespace("polars", quietly = TRUE)) {
    lf <- polars::pl$DataFrame(x = 1:3)$lazy()
    res_assign(jdvnest_polars = list(lf = lf))
  }
  traced <- 0L
  trace_target <- function(...) {
    traced <<- traced + 1L
  }
  suppressMessages(trace(
    "collect",
    trace_target,
    where = asNamespace("dplyr"),
    print = FALSE
  ))
  on.exit(
    suppressMessages(untrace("collect", where = asNamespace("dplyr"))),
    add = TRUE
  )
  page <- nest_expand("jdvnest_arrow")
  for (child in page$children) {
    expect_true(child$viewable)
    if (isTRUE(child$has_children)) {
      expect_null(res_children(node = child$id, limit = 500)$error)
    }
  }
  if (requireNamespace("polars", quietly = TRUE)) {
    lf_page <- nest_expand("jdvnest_polars")
    lf <- res_child_of(lf_page, "lf")
    if (isTRUE(lf$has_children)) {
      expect_null(res_children(node = lf$id, limit = 500)$error)
    }
  }
  expect_identical(traced, 0L)
})

test_that("checked navigation passes through unnamed elements", {
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(jdvnest_unnamed = list(list(1, 2), expression(a), pairlist(3)))
  page <- nest_expand("jdvnest_unnamed")
  for (child in page$children) {
    below <- res_children(node = child$id, token = page$token)
    expect_null(below$error)
    opened <- res_rpc(
      "resources/open",
      list(node = below$result$children[[1]]$id, token = below$result$token)
    )
    expect_null(opened$error)
  }
  # A name given later to an unnamed position is a change on the path.
  first <- res_children(node = page$children[[1]]$id, token = page$token)$result
  value <- get("jdvnest_unnamed", globalenv())
  names(value) <- c("named", "", "")
  assign("jdvnest_unnamed", value, globalenv())
  expect_identical(
    res_rpc(
      "resources/open",
      list(node = first$children[[1]]$id, token = first$token)
    )$error$details$reason,
    "stale"
  )
})

test_that("a classed or ALTREP dim attribute is not read for the summary", {
  res_session()
  called <- FALSE
  registerS3method(
    "is.numeric",
    "jdvnest_dim",
    function(x) {
      called <<- TRUE
      stop("method called")
    },
    envir = globalenv()
  )
  m <- matrix(1:6, 2)
  attr(m, "dim") <- structure(c(2L, 3L), class = "jdvnest_dim")
  res_assign(jdvnest_dim_box = list(m = 1:6))
  box <- get("jdvnest_dim_box", globalenv())
  box$m <- m
  assign("jdvnest_dim_box", box, globalenv())
  entry <- res_child_of(nest_expand("jdvnest_dim_box", checked = FALSE), "m")
  expect_null(entry$dim)
  expect_false(called)
})

test_that("nodes on a cycle or at the depth limit list no children", {
  res_session()
  env <- new.env()
  env$self <- env
  res_assign(jdvnest_loop = env, jdvnest_gl = list(g = globalenv()))
  g <- res_child_of(nest_expand("jdvnest_gl", checked = FALSE), "g")
  page <- res_children(node = g$id)$result
  expect_length(page$children, 0)
  expect_null(res_rpc("resources/open", list(node = g$id))$error)
  self <- res_child_of(nest_expand("jdvnest_loop", checked = FALSE), "self")
  expect_length(res_children(node = self$id)$result$children, 0)
  # A path that goes on through the cycle is not one the listing gives out.
  through <- .jdv_resource_child_id(
    self$id,
    list(type = "binding", name = "self"),
    2
  )
  expect_identical(res_children(node = through)$error$code, "unavailable")
})

test_that("continuing a page whose parent is gone or changed kind is stale", {
  skip_if_not(.jdv_track_supported())
  res_session()
  env <- new.env()
  env$a <- 1
  env$b <- 2
  res_assign(jdvnest_gone = list(e = env))
  page <- nest_expand("jdvnest_gone")
  parent <- res_child_of(page, "e")$id
  first <- res_children(node = parent, token = page$token, limit = 1)$result
  assign("jdvnest_gone", list(), globalenv())
  expect_identical(
    res_children(
      node = parent,
      offset = first$next_offset,
      token = first$token,
      limit = 1
    )$error$details$reason,
    "stale"
  )
  # An environment replaced by an unnamed list of the same size.
  assign("jdvnest_gone", list(e = env), globalenv())
  page <- nest_expand("jdvnest_gone")
  parent <- res_child_of(page, "e")$id
  first <- res_children(node = parent, token = page$token, limit = 1)$result
  assign("jdvnest_gone", list(e = list(1, 2)), globalenv())
  expect_identical(
    res_children(
      node = parent,
      offset = first$next_offset,
      token = first$token,
      limit = 1
    )$error$details$reason,
    "stale"
  )
})

test_that("continuing a page whose parent became a cycle is stale", {
  skip_if_not(.jdv_track_supported())
  res_session()
  inner <- new.env()
  inner$a <- 1
  inner$b <- 2
  res_assign(jdvnest_turn = list(e = inner))
  page <- nest_expand("jdvnest_turn")
  parent <- res_child_of(page, "e")$id
  first <- res_children(node = parent, token = page$token, limit = 1)$result
  # The same bindings, but `e` is now the global environment itself.
  assign("a", 1, globalenv())
  assign("jdvnest_turn", list(e = globalenv()), globalenv())
  withr::defer(suppressWarnings(rm("a", envir = globalenv())))
  expect_identical(
    res_children(
      node = parent,
      offset = first$next_offset,
      token = first$token,
      limit = 1
    )$error$details$reason,
    "stale"
  )
})

test_that("tables of other packages are listed by shape, not by internals", {
  skip_if_not(.jdv_track_supported())
  skip_if_not_installed("arrow")
  skip_if_not_installed("polars")
  res_session()
  res_assign(
    jdvnest_arrow = arrow::arrow_table(x = 1:3, y = letters[1:3]),
    jdvnest_polars = polars::pl$DataFrame(x = 1:4)
  )
  listed <- res_by_label(res_all())
  arrow_entry <- listed[["jdvnest_arrow"]]
  expect_identical(arrow_entry$kind, "table")
  expect_false(arrow_entry$has_children)
  expect_identical(unlist(arrow_entry$dim), c(3, 2))
  expect_match(arrow_entry$summary, "^Table/.* \\[3 \u00d7 2\\]$")
  polars_entry <- listed[["jdvnest_polars"]]
  expect_identical(unlist(polars_entry$dim), c(4, 1))
  expect_false(polars_entry$has_children)
})

test_that("tables of other packages list no children even when asked", {
  skip_if_not_installed("arrow")
  res_session()
  res_assign(jdvnest_box_arrow = list(t = arrow::arrow_table(x = 1:3)))
  entry <- res_child_of(nest_expand("jdvnest_box_arrow", checked = FALSE), "t")
  expect_false(entry$has_children)
  expect_length(res_children(node = entry$id)$result$children, 0)
  expect_null(res_rpc("resources/open", list(node = entry$id))$error)
  below <- .jdv_resource_child_id(
    entry$id,
    list(type = "binding", name = "num_rows"),
    2
  )
  expect_identical(res_children(node = below)$error$code, "unavailable")
})

test_that("a checked child with a changed signature must be listed again", {
  skip_if_not(.jdv_track_supported())
  res_session()
  res_assign(jdvnest_functions = list(f = function(x = 1) x))
  page <- nest_expand("jdvnest_functions")
  item <- res_child_of(page, "f")
  expect_identical(item$summary, "function (x = 1)")
  assign("jdvnest_functions", list(f = function(x = 2) x), globalenv())
  opened <- res_rpc("resources/open", list(node = item$id, token = page$token))
  expect_identical(opened$error$details$reason, "stale")
  updated <- nest_expand("jdvnest_functions")
  expect_identical(res_child_of(updated, "f")$summary, "function (x = 2)")
})
