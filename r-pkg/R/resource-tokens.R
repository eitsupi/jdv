# Path components are byte-length prefixed. Index names are observations,
# not part of the identity of a position. Binding and slot names use the
# same byte-preserving encoding as root bindings.
.jdv_resource_child_id <- function(parent, step, depth) {
  if (depth > .jdv_tree_path_limit || is.null(parent)) {
    return(NULL)
  }
  if (step$type == "index") {
    step <- .jdv_tree_step(step)
    value <- sprintf("%.0f", step$index)
  } else if (step$type %in% c("binding", "slot")) {
    if (
      !is.character(step$name) ||
        length(step$name) != 1L ||
        is.na(step$name) ||
        !nzchar(step$name)
    ) {
      query_error("invalid_request", "Invalid resource name.")
    }
    value <- .jdv_resource_id(step$name)
    if (is.null(value)) return(NULL)
  } else {
    query_error("invalid_request", "Invalid resource path step.")
  }
  if (depth == 1L) {
    parent <- paste0("p:", nchar(parent, "bytes"), ":", parent)
  }
  id <- paste0(
    parent,
    substr(step$type, 1, 1),
    nchar(value, "bytes"),
    ":",
    value
  )
  if (nchar(id, "bytes") <= .jdv_resource_id_limit) id else NULL
}

# Dropping the whole cache advances the observed generation. Never reuse
# a serial within a session, even after an eviction or invalidation.
.jdv_resources_invalidate <- function() {
  .jdv_state$res_pages <- list()
  .jdv_state$res_bytes <- 0
  invisible(NULL)
}

.jdv_resource_stale <- function(changed = FALSE) {
  if (changed) {
    .jdv_resources_invalidate()
  }
  query_error(
    "unavailable",
    "List the resources again.",
    list(reason = "stale")
  )
}

.jdv_resource_token <- function(params) {
  if (!"token" %in% names(params)) {
    return(NULL)
  }
  token <- query_string(params[["token"]], Inf)
  if (!nzchar(token) || nchar(token, "bytes") > 256L) {
    query_error("invalid_request", "Invalid resource token.")
  }
  record <- .jdv_state$res_pages[[token]]
  if (is.null(record)) .jdv_resource_stale()
  record
}

# Check a selection against the page that listed it, and return the resolved
# node so the caller describes, expands or opens exactly the value that was
# checked. Without a record there is nothing to check and the result is NULL.
# The node must be one the page returned; every position on its path must
# still carry the element name observed then; and the entry built from its
# current value must equal the one returned, which catches a change of type,
# class, size or summary under an unchanged name.
.jdv_resource_validate_item <- function(record, node) {
  if (is.null(record)) {
    return(NULL)
  }
  if (is.null(node)) {
    .jdv_resource_stale()
  }
  # A malformed id is rejected as such before it is looked up.
  .jdv_resource_path(node)
  if (!node %in% record$ids) {
    .jdv_resource_stale()
  }
  index <- match(node, record$ids)
  resolved <- .jdv_resource_resolve_checked(node)
  if (length(resolved$steps)) {
    .jdv_resource_check_names(resolved, record$observations[[index]])
  }
  current <- .jdv_resource_resolved_entry(node, resolved)
  if (!identical(current, record$items[[index]])) {
    .jdv_resource_stale(changed = TRUE)
  }
  resolved
}

# Resolve a node for a checked request: a node that no longer resolves has
# changed since it was listed, so it is stale rather than merely unavailable.
.jdv_resource_resolve_checked <- function(node) {
  tryCatch(
    .jdv_resource_resolve(node),
    jdv_query_error = function(error) {
      if (identical(error$code, "unavailable")) {
        .jdv_resource_stale(changed = TRUE)
      }
      stop(error)
    }
  )
}

# The element names observed along a path must still be the same. Named steps
# (bindings and slots) carry their name in the id, so only positions are
# compared.
.jdv_resource_check_names <- function(resolved, observations) {
  if (length(observations) != length(resolved$steps)) {
    .jdv_resource_stale(changed = TRUE)
  }
  for (i in seq_along(resolved$steps)) {
    if (
      identical(resolved$steps[[i]]$type, "index") &&
        !identical(resolved$observations[[i]], observations[[i]])
    ) {
      .jdv_resource_stale(changed = TRUE)
    }
  }
  invisible(NULL)
}

# Continue a checked page of the children of a node. The positions on the
# parent's own path must still carry the names observed for the first page,
# the count must be unchanged, and the last child returned must still be at
# the same place: for an environment or S4 object, the child id there is
# compared; for a list, the element name there is compared, since positions do
# not move with the content.
.jdv_resource_validate_continuation <- function(record, resolved, offset) {
  .jdv_resource_check_names(resolved, record$parent_observations)
  # A parent that can no longer be expanded, for example one that now refers
  # back to its own path, would end the listing early without saying so.
  if (!isTRUE(resolved$expandable)) {
    .jdv_resource_stale(changed = TRUE)
  }
  x <- resolved$read$value
  info <- .jdv_tree_info(x)
  # The node must still list the same kind of children: positions of an
  # unnamed list are not comparable with the bindings of an environment.
  if (!identical(.jdv_resource_child_step(info), record$child_step)) {
    .jdv_resource_stale(changed = TRUE)
  }
  listed <- .jdv_resource_child_steps(x, info, offset - 1, 1)
  if (
    !identical(as.double(listed$total), record$total) || !length(listed$steps)
  ) {
    .jdv_resource_stale(changed = TRUE)
  }
  last <- length(record$ids)
  step <- listed$steps[[1L]]
  same <- if (identical(step$type, "index")) {
    observed <- record$observations[[last]]
    identical(listed$names[[1L]], observed[[length(observed)]])
  } else {
    identical(
      .jdv_resource_child_id(
        record$parent,
        step,
        length(resolved$steps) + 1L
      ) %||%
        NA_character_,
      record$ids[[last]]
    )
  }
  if (!same) {
    .jdv_resource_stale(changed = TRUE)
  }
  invisible(NULL)
}

.jdv_resource_page <- function(params) {
  want <- "want_token" %in% names(params)
  if (
    want &&
      !identical(params[["want_token"]], TRUE) &&
      !identical(params[["want_token"]], FALSE)
  ) {
    query_error("invalid_request", "want_token must be a boolean.")
  }
  record <- .jdv_resource_token(params)
  if (is.null(record) && !isTRUE(params[["want_token"]])) {
    return(.jdv_resources_children(params))
  }
  node <- params[["node"]]
  offset <- if (is.null(params[["offset"]])) {
    0
  } else {
    query_integer(params[["offset"]], "offset")
  }
  if (is.null(record)) {
    if (!is.null(node) || offset != 0) {
      query_error("invalid_request", "Start a checked listing at the root.")
    }
  }
  resolved <- NULL
  if (!is.null(record) && offset == 0) {
    resolved <- .jdv_resource_validate_item(record, node)
  } else if (
    !is.null(record) &&
      (!identical(node, record$parent) ||
        !identical(as.double(offset), record$next_offset))
  ) {
    .jdv_resource_stale()
  }
  page <- .jdv_resources_children(params, record, resolved)
  .jdv_state$res_serial <- .jdv_state$res_serial + 1
  page$token <- paste0(
    .jdv_state$session_id,
    ":",
    sprintf("%.0f", .jdv_state$res_serial)
  )
  page
}

# Only commit a page after the encoder has chosen the final short page.
# Keep display metadata, never the objects behind the bindings.
.jdv_resource_remember <- function(page, bytes) {
  items <- page$children
  ids <- vapply(items, function(item) item$id %||% NA_character_, character(1L))
  pages <- .jdv_state$res_pages
  while (
    length(pages) &&
      (length(pages) >= 64L || .jdv_state$res_bytes + bytes > 16 * 1024^2)
  ) {
    .jdv_state$res_bytes <- .jdv_state$res_bytes - pages[[1L]]$bytes
    pages <- pages[-1L]
  }
  pages[[page$token]] <- list(
    parent = page$node,
    total = page$total_children,
    next_offset = page$next_offset,
    ids = ids,
    items = items,
    observations = lapply(items, attr, which = "jdv_path_names", exact = TRUE),
    parent_observations = attr(page, "jdv_parent_names", exact = TRUE),
    child_step = attr(page, "jdv_child_step", exact = TRUE),
    bytes = bytes
  )
  .jdv_state$res_pages <- pages
  .jdv_state$res_bytes <- .jdv_state$res_bytes + bytes
}

# Decode by byte length, including names containing colons and non-ASCII
# text. Accept only canonical components that the encoder can produce.
.jdv_resource_path <- function(node) {
  invalid <- function() {
    query_error("invalid_request", "Invalid resource path.")
  }
  node <- query_string(node, Inf)
  if (nchar(node, "bytes") > .jdv_resource_id_limit) {
    invalid()
  }
  if (!startsWith(node, "p:")) {
    return(list(root = .jdv_resource_name(node), steps = list()))
  }
  bytes <- charToRaw(node)
  cursor <- 3L
  take <- function() {
    first <- cursor
    while (cursor <= length(bytes) && as.integer(bytes[cursor]) %in% 48:57) {
      cursor <<- cursor + 1L
    }
    if (
      cursor == first ||
        cursor - first > 5L ||
        cursor >= length(bytes) ||
        bytes[first] == charToRaw("0") ||
        bytes[cursor] != charToRaw(":")
    ) {
      invalid()
    }
    size <- as.integer(rawToChar(bytes[first:(cursor - 1L)]))
    end <- cursor + size
    if (end > length(bytes)) {
      invalid()
    }
    text <- rawToChar(bytes[(cursor + 1L):end])
    if (!validUTF8(text)) {
      invalid()
    }
    Encoding(text) <- "UTF-8"
    cursor <<- end + 1L
    text
  }
  root <- .jdv_resource_name(take())
  steps <- list()
  while (cursor <= length(bytes)) {
    if (length(steps) >= .jdv_tree_path_limit) {
      invalid()
    }
    tag <- rawToChar(bytes[cursor])
    cursor <- cursor + 1L
    value <- take()
    if (tag == "i") {
      if (!grepl("^[1-9][0-9]{0,15}$", value) || as.double(value) > 2^53 - 1) {
        invalid()
      }
      step <- list(type = "index", index = as.double(value))
    } else if (tag %in% c("b", "s")) {
      step <- list(
        type = if (tag == "b") "binding" else "slot",
        name = .jdv_resource_name(value)
      )
    } else {
      invalid()
    }
    steps[[length(steps) + 1L]] <- step
  }
  if (!length(steps)) {
    invalid()
  }
  list(root = root, steps = steps)
}
