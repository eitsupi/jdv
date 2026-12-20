# Shared helpers for the resource tree tests.

# Bindings created by these tests start with this prefix, so the checks ignore
# whatever else the global environment holds.
res_prefix <- "jdvres_"

# Assign bindings in the global environment and remove them when the test
# ends. Pass promises and active bindings through res_assign_special().
res_assign <- function(..., .env = parent.frame()) {
  skip_if_not_installed("withr")
  values <- list(...)
  for (name in names(values)) {
    assign(name, values[[name]], envir = globalenv())
  }
  withr::defer(
    suppressWarnings(rm(list = names(values), envir = globalenv())),
    envir = .env
  )
  invisible(names(values))
}

res_cleanup <- function(names, .env = parent.frame()) {
  skip_if_not_installed("withr")
  withr::defer(
    suppressWarnings(rm(list = names, envir = globalenv())),
    envir = .env
  )
}

# An embedded session that has no views, which is what a host sees right after
# it connects.
res_session <- function(.env = parent.frame()) {
  skip_if_not_installed("withr")
  jdv_disconnect()
  withr::defer(jdv_disconnect(), envir = .env)
  first <- jdv_register(mtcars)
  jdv_close(first$id)
  jdv_notifications()
  invisible(NULL)
}

res_rpc <- function(method, params = NULL, id = "res-1") {
  request <- list(id = id, method = method)
  if (!is.null(params)) {
    request$params <- if (length(params)) params else jdv_json_object()
  }
  .jdv_json_parse(jdv_rpc(.jdv_json_encode(request)))
}

res_children <- function(...) {
  res_rpc("resources/children", list(...))
}

# The child labelled `label` in a page of children.
res_child_of <- function(page, label) {
  for (child in page$children) {
    if (identical(child$label, label)) {
      return(child)
    }
  }
  NULL
}

# Every child of the root, paging through next_offset.
res_all <- function(limit = 500) {
  children <- list()
  offset <- 0
  repeat {
    response <- res_children(offset = offset, limit = limit)
    expect_null(response$error)
    children <- c(children, response$result$children)
    if (is.null(response$result$next_offset)) {
      break
    }
    offset <- response$result$next_offset
  }
  children
}

res_mine <- function(children = res_all()) {
  keep <- vapply(
    children,
    function(child) grepl("^\\.?jdvres_", child$label),
    logical(1L)
  )
  children[keep]
}

res_by_label <- function(children = res_mine()) {
  stats::setNames(children, vapply(children, `[[`, "", "label"))
}

res_text <- function(x) {
  paste(unlist(x), collapse = " ")
}

res_methods <- function(messages = jdv_notifications()) {
  notification_methods(messages)
}
