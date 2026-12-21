# Resource tree of the R producer: the bindings of the global environment and,
# below them, the elements of lists, pairlists and expressions, the bindings of
# environments, and the slots of S4 objects.
#
# Every node names a binding or a position, not a value: the id is resolved
# again from the global environment for each request, so a reassigned binding
# opens its current value and a removed one is unavailable. Bindings are read
# through .jdv_tree_binding_read() or, for the subscription scan, the C
# fingerprint routines, which never evaluate a promise or an active binding.
# Listing calls no jdv_source() method and no user-visible S3 generic, except
# the dim(), names() or length() method of a known table of another package,
# which is skipped when the global environment binds a candidate method (see
# .jdv_source_foreign() and .jdv_source_method_bound()).

.jdv_resource_id_limit <- 16384L
.jdv_resource_page_limit <- 500L
.jdv_resource_methods <- c(
  "resources/children",
  "resources/open",
  "resources/invalidate",
  "resources/subscribe"
)

# The resource tree is a session feature fixed when hello is created (see
# .jdv_hello()). It answers only while a session exists.
.jdv_resources_active <- function() {
  isTRUE(.jdv_state$resources) && !identical(.jdv_session_owner(), "none")
}

# Whether `jdv.resources` leaves the resource tree enabled. Only a single
# `FALSE` disables it.
.jdv_resources_option <- function() {
  !isFALSE(getOption("jdv.resources", TRUE))
}

# A binding name as valid UTF-8, or NULL when it is not.
.jdv_resource_utf8 <- function(name) {
  utf8 <- tryCatch(enc2utf8(name), error = function(error) NULL)
  if (is.null(utf8) || !isTRUE(validUTF8(utf8))) NULL else utf8
}

# The id of a binding name, or NULL when the id would exceed the id limit. A
# name that is valid UTF-8 is carried as text ("b:" prefix); any other name is
# carried as the hex of its bytes ("h:" prefix) so the id still round-trips.
.jdv_resource_id <- function(name) {
  utf8 <- .jdv_resource_utf8(name)
  id <- if (is.null(utf8)) {
    paste0(
      "h:",
      paste(sprintf("%02x", as.integer(charToRaw(name))), collapse = "")
    )
  } else {
    paste0("b:", utf8)
  }
  if (nchar(id, type = "bytes") > .jdv_resource_id_limit) NULL else id
}

# The binding name an id refers to. An id that is not one of ours is an
# invalid request; whether the binding exists is decided by the caller.
.jdv_resource_name <- function(node) {
  invalid <- function() {
    query_error("invalid_request", "Unknown resource node id.")
  }
  if (
    !is.character(node) ||
      (is.object(node) && !inherits(node, "jdv_json_array")) ||
      !is.null(dim(node)) ||
      length(node) != 1L ||
      is.na(node) ||
      nchar(node, type = "bytes") > .jdv_resource_id_limit ||
      !isTRUE(validUTF8(node))
  ) {
    invalid()
  }
  node <- unname(node)
  prefix <- substr(node, 1L, 2L)
  rest <- substr(node, 3L, nchar(node, type = "chars"))
  if (!nzchar(rest)) {
    invalid()
  }
  if (identical(prefix, "b:")) {
    Encoding(rest) <- "UTF-8"
    return(rest)
  }
  if (identical(prefix, "h:") && grepl("^([0-9a-f]{2})+$", rest)) {
    digits <- substring(
      rest,
      seq.int(1L, nchar(rest), by = 2L),
      seq.int(2L, nchar(rest), by = 2L)
    )
    name <- tryCatch(
      rawToChar(as.raw(strtoi(digits, 16L))),
      error = function(error) NULL
    )
    if (!is.null(name) && nzchar(name)) {
      return(name)
    }
  }
  invalid()
}

# Binding names in a locale-independent order: the byte order of their UTF-8
# form, which is the order of code points. ls() is not relied on to sort.
.jdv_resource_names <- function(env = globalenv()) {
  names <- base::ls(envir = env, all.names = TRUE, sorted = FALSE)
  if (length(names) < 2L) {
    return(names)
  }
  keys <- vapply(
    names,
    function(name) {
      utf8 <- .jdv_resource_utf8(name)
      if (is.null(utf8)) {
        paste(sprintf("%02x", as.integer(charToRaw(name))), collapse = "")
      } else {
        utf8
      }
    },
    character(1L),
    USE.NAMES = FALSE
  )
  names[order(keys, method = "radix")]
}

# The display kind of a value, decided from its type and class attribute alone.
# jdv_source() and S3 methods are not consulted, so the view that actually
# opens is known only from the view/open descriptor.
.jdv_resource_kind <- function(info) {
  if (info$type %in% c("closure", "builtin", "special")) {
    "function"
  } else if (
    "data.frame" %in% info$class ||
      (isTRUE(info$is_matrix) && info$type %in% .jdv_tree_atomic_types)
  ) {
    "table"
  } else if (info$type %in% .jdv_tree_atomic_types) {
    "value"
  } else {
    "object"
  }
}

# Deparse a function expression with a dummy body so that neither the body
# nor source references of the listed function are inspected. Check defaults
# before deparsing, with smaller budgets than for an explicitly opened view.
.jdv_resource_signature <- function(x) {
  tryCatch(
    {
      if (is.primitive(x)) {
        x <- args(x)
        if (is.null(x)) {
          return("function")
        }
      }
      signature <- call("function", formals(x), NULL)
      if (
        !identical(
          .Call(C_jdv_object_scan, signature, c(1024, 64, 32768)),
          "ok"
        )
      ) {
        return("function")
      }
      lines <- deparse(
        signature,
        width.cutoff = 500L,
        backtick = TRUE,
        control = "keepInteger",
        nlines = 33L
      )
      # Request one extra line to distinguish truncation from an exact fit.
      truncated <- length(lines) > 32L
      if (truncated) {
        lines <- lines[seq_len(32L)]
      }
      text <- if (length(lines) == 1L) {
        lines
      } else {
        paste(trimws(lines), collapse = " ")
      }
      if (!truncated) {
        text <- sub(" NULL$", "", text)
      }
      text <- enc2utf8(sub("^function *", "function ", text))
      if (truncated || nchar(text) > .jdv_tree_text_limit) {
        text <- paste0(substr(text, 1L, .jdv_tree_text_limit - 1L), "\u2026")
      }
      text
    },
    error = function(e) "function",
    warning = function(w) "function"
  )
}

# The one-line summary uses stored metadata and, for plain functions, the
# signature. It reads no vector element of the listed value and calls no
# function that can dispatch on the class of the value: attr(),
# .row_names_info() and the C reader behind `info` are not generic, whereas
# length(), dim(), names(), levels(), `[` and format() are (?InternalMethods).
# A length is therefore the stored length of the object, which a user-defined
# length() method may disagree with.
.jdv_resource_summary <- function(
  x,
  info,
  shape = .jdv_source_listing_shape(x, info)
) {
  label <- .jdv_tree_class_text(info)
  type <- info$type
  stored_length <- function() {
    paste0(" (", format(max(0, info$length), scientific = FALSE), ")")
  }
  counted <- function(dims) {
    paste0(
      label,
      " [",
      paste(
        ifelse(is.na(dims), "?", format(dims, scientific = FALSE, trim = TRUE)),
        collapse = " \u00d7 "
      ),
      "]"
    )
  }
  text <- if (
    !length(info$class) && type %in% c("closure", "builtin", "special")
  ) {
    .jdv_resource_signature(x)
  } else if (isTRUE(shape$foreign)) {
    # A table of another package: its rows and columns when they are known
    # without running it, its length for a column, or else its class.
    if (!is.null(shape$dim)) {
      counted(shape$dim)
    } else if (!is.null(shape$length)) {
      paste0(label, " (", format(shape$length, scientific = FALSE), ")")
    } else {
      label
    }
  } else if (identical(type, "environment") || identical(type, "s4")) {
    label
  } else if ("data.frame" %in% info$class && identical(type, "list")) {
    if (!is.null(shape$dim)) {
      counted(shape$dim)
    } else {
      paste0(label, stored_length())
    }
  } else if (
    type %in% .jdv_tree_atomic_types &&
      (isTRUE(info$is_array) || isTRUE(info$is_matrix))
  ) {
    # The checked dimensions, so that a classed, ALTREP or very long `dim`
    # attribute is never passed to a function that could dispatch on it.
    dims <- shape$dim %||% .jdv_source_stored_dim(x, info)
    if (length(dims)) {
      shape <- paste(
        format(dims, scientific = FALSE, trim = TRUE),
        collapse = " \u00d7 "
      )
      kind <- if (length(info$class)) {
        label
      } else if (isTRUE(info$is_matrix)) {
        "matrix"
      } else {
        "array"
      }
      paste0(kind, " ", type, " [", shape, "]")
    } else {
      paste0(label, stored_length())
    }
  } else if (
    type %in%
      c(.jdv_tree_atomic_types, "list", "expression", "pairlist", "dots")
  ) {
    paste0(label, stored_length())
  } else {
    label
  }
  enc2utf8(substr(text, 1L, .jdv_tree_text_limit))
}

.jdv_resource_summaries <- c(
  delayed_binding = "Promise that has not been evaluated",
  active_binding = "Active binding",
  missing_binding = "Missing argument",
  opaque_binding = "Value cannot be read without evaluating it on this R",
  promise = "Promise that has not been evaluated",
  cycle = "Refers back to a value on its own path",
  unavailable = "Unavailable",
  id_limit = "Name is too long to identify"
)

# The token explaining why a binding read cannot be opened, or NULL.
.jdv_resource_unavailable <- function(status) {
  if (identical(status, "opaque")) {
    return("opaque_binding")
  }
  .jdv_tree_unavailable_token(status)
}

# The slot names of an S4 object: its attribute names without `class`, which
# names the class rather than holding a slot. The `.Data` part is not a slot
# that can be read without coercion, so it is left out as well.
.jdv_resource_slots <- function(x) {
  names <- .jdv_tree_names(x)
  names[!is.na(names) & nzchar(names) & !names %in% c("class", ".Data")]
}

# How the children of a value are addressed: "binding" for an environment,
# "slot" for an S4 object, "index" for a list, expression or pairlist, or NULL
# for a value without children in the resource tree. Atomic vectors are not
# expanded; their elements are explored in an opened view.
.jdv_resource_child_step <- function(info) {
  if (identical(info$type, "s4")) {
    "slot"
  } else if (identical(info$type, "environment")) {
    "binding"
  } else if (info$type %in% c("list", "expression", "pairlist")) {
    "index"
  } else {
    NULL
  }
}

# Whether a value may have children, decided without listing them. An
# environment is reported as expandable without counting its bindings, so a
# page of its children may be empty.
.jdv_resource_has_children <- function(x, info, depth) {
  step <- .jdv_resource_child_step(info)
  if (is.null(step) || depth >= .jdv_tree_path_limit) {
    return(FALSE)
  }
  switch(
    step,
    binding = TRUE,
    slot = length(.jdv_resource_slots(x)) > 0L,
    index = info$length > 0
  )
}

# One child entry. `read` is the result of reading the node without
# evaluating it (status and value); `depth` is the number of steps from the
# global environment to the node; `seen` holds the values on the node's own
# path, which the node must not refer back to.
.jdv_resource_entry <- function(
  label,
  id,
  read,
  depth,
  seen = list(),
  hidden = FALSE
) {
  child <- list(
    label = enc2utf8(substr(label, 1L, .jdv_tree_text_limit)),
    kind = "unknown",
    has_children = FALSE,
    viewable = FALSE
  )
  unavailable <- NULL
  if (is.null(id)) {
    unavailable <- "id_limit"
  } else {
    child$id <- id
    unavailable <- .jdv_resource_unavailable(read$status)
    if (is.null(unavailable)) {
      described <- tryCatch(
        {
          info <- .jdv_tree_info(read$value)
          shape <- .jdv_source_listing_shape(read$value, info)
          cycle <- .jdv_resource_seen(read$value, seen)
          out <- list(
            kind = shape$kind %||% .jdv_resource_kind(info),
            class = .jdv_tree_class(info),
            type = .jdv_tree_typeof(info),
            summary = .jdv_resource_summary(read$value, info, shape),
            # The internals of a table of another package (an R6 or
            # external pointer) are not listed; it is explored in its view.
            has_children = !cycle &&
              !isTRUE(shape$foreign) &&
              .jdv_resource_has_children(read$value, info, depth)
          )
          if (!is.null(shape$length)) {
            out$length <- shape$length
          } else if (
            info$type %in%
              c(.jdv_tree_atomic_types, "list", "expression", "pairlist") &&
              info$length >= 0
          ) {
            out$length <- as.double(info$length)
          }
          dims <- shape$dim %||% .jdv_source_stored_dim(read$value, info)
          if (!is.null(dims)) {
            out$dim <- .jdv_json_values(as.list(dims))
          }
          if (cycle) {
            out$unavailable <- "cycle"
          }
          out
        },
        error = function(error) NULL
      )
      if (is.null(described)) {
        unavailable <- "unavailable"
      } else {
        child[names(described)] <- described
        child$viewable <- TRUE
      }
    }
  }
  if (!is.null(unavailable)) {
    child$unavailable <- unavailable
    summary <- unname(.jdv_resource_summaries[unavailable])
    child$summary <- if (is.na(summary)) "Unavailable" else summary
  }
  if (hidden) {
    child$hidden <- TRUE
  }
  .jdv_tree_object(child)
}

# The label of a binding name: the name, or its escaped form when it is not
# valid UTF-8.
.jdv_resource_label <- function(name) {
  utf8 <- .jdv_resource_utf8(name)
  if (is.null(utf8)) encodeString(name) else utf8
}

# One child entry for the binding `name` of the global environment, built from
# `read`, a read of the binding without evaluating it.
.jdv_resource_child <- function(
  name,
  read = .jdv_tree_binding_read(globalenv(), name)
) {
  .jdv_resource_entry(
    .jdv_resource_label(name),
    .jdv_resource_id(name),
    read,
    depth = 0L,
    seen = list(globalenv()),
    hidden = grepl("^\\.", name, useBytes = TRUE)
  )
}

# The display-only title of a view opened from a node: the binding name written
# as an R symbol, or the escaped label for a name that is not valid UTF-8,
# followed by the steps below it (`x$a`, `x[[2]]`, `e$b`, `obj@s`). It is cut
# to fit the title limit.
.jdv_resource_title <- function(name, resolved = NULL) {
  utf8 <- .jdv_resource_utf8(name)
  title <- if (is.null(utf8)) encodeString(name) else .jdv_title_symbol(utf8)
  for (i in seq_along(resolved$steps)) {
    title <- .jdv_title_step(
      title,
      resolved$steps[[i]],
      resolved$containers[[i]]
    )
  }
  title <- substr(enc2utf8(title), 1L, .jdv_tree_text_limit)
  while (nchar(title, type = "bytes") > .jdv_title_limit) {
    title <- substr(title, 1L, nchar(title) - 1L)
  }
  title
}

# Resolve a node id to the value it names now. The path is followed from the
# global environment one step at a time, and each step must fit its container:
# a slot of an S4 object (checked before the storage type, since an S4 object
# can be based on a list or an environment), a binding of an environment, or a
# position in a list, expression or pairlist. Nothing is evaluated. The result
# has the final read (status and value), the steps, the container and the
# observed name of each step, and the values on the path for cycle checks. A
# node that no longer resolves is `unavailable`.
.jdv_resource_resolve <- function(node) {
  path <- .jdv_resource_path(node)
  gone <- function() {
    query_error("unavailable", "The resource no longer exists.")
  }
  read <- .jdv_tree_binding_read(globalenv(), path$root)
  if (identical(read$status, "unbound")) {
    gone()
  }
  seen <- list(globalenv())
  containers <- list()
  observations <- list()
  for (step in path$steps) {
    if (!read$status %in% c("value", "forced")) {
      gone()
    }
    value <- read$value
    # A value that refers back to its own path, or a table of another
    # package, is listed but not expanded, so a path through it is not one
    # the listing gives out.
    if (
      .jdv_resource_seen(value, seen) ||
        !is.null(.jdv_source_foreign(.jdv_tree_info(value)))
    ) {
      gone()
    }
    seen[[length(seen) + 1L]] <- value
    info <- .jdv_tree_info(value)
    expected <- .jdv_resource_child_step(info)
    if (!identical(expected, step$type)) {
      gone()
    }
    observed <- NULL
    if (identical(step$type, "slot")) {
      if (!step$name %in% .jdv_resource_slots(value)) {
        gone()
      }
    } else if (identical(step$type, "index")) {
      if (info$length < 0 || step$index > info$length) {
        gone()
      }
      observed <- tryCatch(
        .jdv_tree_vector_names(value, step$index),
        error = function(error) NULL
      )
    }
    containers[[length(containers) + 1L]] <- value
    observations[length(observations) + 1L] <- list(observed)
    read <- tryCatch(
      .Call(
        C_jdv_tree_child,
        value,
        step$type,
        if (identical(step$type, "index")) as.double(step$index) else 0,
        if (identical(step$type, "index")) "" else step$name
      ),
      error = function(error) list(status = "error", value = NULL)
    )
    if (identical(read$status, "unbound")) {
      gone()
    }
  }
  # The node itself can be opened, but its children are not listed when it
  # refers back to its path, sits at the depth limit, or is a table of another
  # package, which is explored in its view.
  expandable <- read$status %in% c("value", "forced") &&
    length(path$steps) < .jdv_tree_path_limit &&
    !.jdv_resource_seen(read$value, seen) &&
    is.null(.jdv_source_foreign(.jdv_tree_info(read$value)))
  list(
    root = path$root,
    steps = path$steps,
    read = read,
    containers = containers,
    observations = observations,
    seen = seen,
    expandable = expandable
  )
}

# Whether `value` is the same reference as one of the values in `seen`.
.jdv_resource_seen <- function(value, seen) {
  any(vapply(
    seen,
    function(previous) .jdv_tree_same_reference(value, previous),
    logical(1L)
  ))
}

# The entry that a listing gives the resolved node, built again from its
# current value.
.jdv_resource_resolved_entry <- function(node, resolved) {
  n <- length(resolved$steps)
  if (!n) {
    return(.jdv_resource_child(resolved$root))
  }
  step <- resolved$steps[[n]]
  container <- resolved$containers[[n]]
  entry <- .jdv_resource_entry(
    .jdv_resource_step_label(step, container, resolved$observations[[n]]),
    node,
    resolved$read,
    depth = n,
    seen = resolved$seen,
    hidden = identical(step$type, "binding") &&
      grepl("^\\.", step$name, useBytes = TRUE)
  )
  attr(entry, "jdv_path_names") <- resolved$observations
  entry
}

# The label of a child: its binding or slot name, or for a position the name of
# the element, or `[[i]]` when it has none.
.jdv_resource_step_label <- function(step, container, name = NULL) {
  if (!identical(step$type, "index")) {
    return(.jdv_resource_label(step$name))
  }
  if (is.null(name)) {
    name <- tryCatch(
      .jdv_tree_vector_names(container, step$index),
      error = function(error) NULL
    )
  }
  if (
    is.character(name) && length(name) == 1L && !is.na(name) && nzchar(name)
  ) {
    .jdv_resource_label(name)
  } else {
    paste0("[[", format(step$index, scientific = FALSE), "]]")
  }
}

# The steps that address the children of `x`, all of them for an environment
# or an S4 object, whose names are needed to order them, and `offset + 1`
# through `offset + limit` for a list, expression or pairlist. The result has
# the total count and, for the page, the steps and, for positions, the element
# names (NULL when the container has none).
.jdv_resource_child_steps <- function(x, info, offset, limit) {
  type <- .jdv_resource_child_step(info)
  if (is.null(type)) {
    return(list(total = 0, steps = list(), names = list()))
  }
  if (!identical(type, "index")) {
    names <- if (identical(type, "binding")) {
      .jdv_resource_names(x)
    } else {
      .jdv_resource_slots(x)
    }
    total <- length(names)
    page <- if (offset >= total) {
      character()
    } else {
      names[seq.int(offset + 1, min(total, offset + limit))]
    }
    return(list(
      total = total,
      steps = lapply(page, function(name) list(type = type, name = name)),
      names = vector("list", length(page))
    ))
  }
  total <- max(0, info$length)
  if (offset >= total) {
    return(list(total = total, steps = list(), names = list()))
  }
  indices <- seq.int(offset + 1, min(total, offset + limit))
  element_names <- tryCatch(
    .jdv_tree_vector_names(x, indices),
    error = function(error) NULL
  )
  list(
    total = total,
    steps = lapply(indices, function(i) list(type = "index", index = i)),
    names = if (length(element_names) == length(indices)) {
      as.list(element_names)
    } else {
      vector("list", length(indices))
    }
  )
}

# A page of the children of a resolved node. Each entry carries, as the
# attribute `jdv_path_names`, the observed element name of every step on its
# path, which a checked listing keeps to validate later selections.
.jdv_resource_child_page <- function(node, resolved, offset, limit) {
  x <- resolved$read$value
  info <- .jdv_tree_info(x)
  if (.jdv_resource_child_step(info) %in% "index" && info$length < 0) {
    query_error(
      "limit_exceeded",
      "Pairlist is cyclic or exceeds the safe traversal limit."
    )
  }
  listed <- .jdv_resource_child_steps(x, info, offset, limit)
  depth <- length(resolved$steps) + 1L
  seen <- c(resolved$seen, list(x))
  children <- lapply(seq_along(listed$steps), function(k) {
    step <- listed$steps[[k]]
    name <- listed$names[[k]]
    read <- tryCatch(
      .Call(
        C_jdv_tree_child,
        x,
        step$type,
        if (identical(step$type, "index")) as.double(step$index) else 0,
        if (identical(step$type, "index")) "" else step$name
      ),
      error = function(error) list(status = "error", value = NULL)
    )
    entry <- .jdv_resource_entry(
      .jdv_resource_step_label(step, x, name),
      .jdv_resource_child_id(node, step, depth),
      read,
      depth = depth,
      seen = seen,
      hidden = identical(step$type, "binding") &&
        grepl("^\\.", step$name, useBytes = TRUE)
    )
    attr(entry, "jdv_path_names") <- c(resolved$observations, list(name))
    entry
  })
  last <- offset + length(listed$steps)
  page <- list(
    node = node,
    offset = as.double(offset),
    children = .jdv_tree_array(children),
    total_children = as.double(listed$total),
    next_offset = if (length(children) && last < listed$total) {
      as.double(last)
    } else {
      NULL
    }
  )
  attr(page, "jdv_parent_names") <- resolved$observations
  attr(page, "jdv_child_step") <- .jdv_resource_child_step(info)
  page
}

.jdv_resources_params <- function(params, allowed, required = character()) {
  if (is.null(params)) {
    params <- list()
  }
  if (
    !is.list(params) ||
      (is.object(params) && !inherits(params, "jdv_json_object"))
  ) {
    query_error("invalid_request", "params must be an object.")
  }
  if (length(params)) {
    # Unknown members are ignored for forward compatibility.
    .jdv_fields(params, allowed, required)
  } else if (length(required)) {
    query_error("invalid_request", "Missing resource request parameter.")
  }
  params
}

.jdv_resources_children <- function(params, record = NULL, resolved = NULL) {
  offset <- if (is.null(params[["offset"]])) {
    0
  } else {
    query_integer(params[["offset"]], "offset")
  }
  if (offset > 2^53 - 1) {
    query_error("invalid_request", "offset must be a safe integer.")
  }
  limit <- if (is.null(params[["limit"]])) {
    200
  } else {
    query_integer(params[["limit"]], "limit", 1)
  }
  if (limit > .jdv_resource_page_limit) {
    query_error("invalid_request", "limit exceeds the resource page cap.")
  }
  node <- params[["node"]]
  if (!is.null(node)) {
    resolved <- resolved %||%
      if (is.null(record)) {
        .jdv_resource_resolve(node)
      } else {
        .jdv_resource_resolve_checked(node)
      }
    if (!is.null(record) && offset > 0) {
      .jdv_resource_validate_continuation(record, resolved, offset)
    }
    if (!isTRUE(resolved$expandable)) {
      # A node that cannot be read, that refers back to its path, or that sits
      # at the depth limit has no children listed, but it still exists.
      return(list(
        node = node,
        offset = as.double(offset),
        children = jdv_json_array(),
        total_children = 0,
        next_offset = NULL
      ))
    }
    return(.jdv_resource_child_page(node, resolved, offset, limit))
  }
  names <- .jdv_resource_names()
  total <- length(names)
  if (!is.null(record) && offset > 0) {
    # The last retained ID reflects any shortening by the encoder.
    if (
      total != record$total ||
        !identical(
          .jdv_resource_id(names[[offset]]) %||% NA_character_,
          record$ids[[length(record$ids)]]
        )
    ) {
      .jdv_resource_stale(changed = TRUE)
    }
  }
  last <- min(total, offset + limit)
  page <- if (offset >= total) character() else names[seq.int(offset + 1, last)]
  list(
    node = NULL,
    offset = as.double(offset),
    children = .jdv_tree_array(lapply(page, .jdv_resource_child)),
    total_children = as.double(total),
    next_offset = if (length(page) && last < total) as.double(last) else NULL
  )
}

# Keep the first `count` children of a children page. Dropping the rest never
# ends the listing, so the page continues at the first dropped child.
.jdv_resources_trim_page <- function(page, count) {
  page$children <- .jdv_tree_array(page$children[seq_len(count)])
  page$next_offset <- page$offset + count
  page
}

.jdv_resources_open <- function(params) {
  params <- .jdv_resources_params(
    params,
    c("node", "mode", "collation", "token", "display", "track"),
    "node"
  )
  track <- params[["track"]]
  if (
    "track" %in% names(params) &&
      !identical(track, TRUE) &&
      !identical(track, FALSE)
  ) {
    query_error("invalid_request", "track must be a boolean.")
  }
  resolved <- .jdv_resource_validate_item(
    .jdv_resource_token(params),
    params$node
  ) %||%
    .jdv_resource_resolve(params$node)
  name <- resolved$root
  mode <- "auto"
  if ("mode" %in% names(params)) {
    mode <- query_string(params$mode, Inf)
    if (!mode %in% c("auto", "snapshot", "paged")) {
      query_error("invalid_request", "Invalid view mode.")
    }
  }
  collation <- NULL
  if ("collation" %in% names(params)) {
    collation <- query_string(params$collation, Inf)
    if (!collation %in% c("C", "locale")) {
      query_error("invalid_request", "Invalid view collation.")
    }
  }
  display <- .jdv_display_param(params)
  read <- resolved$read
  if (!read$status %in% c("value", "forced")) {
    query_error(
      "unavailable",
      paste0(
        "The resource cannot be read without evaluating it (",
        read$status,
        ")."
      )
    )
  }
  x <- read$value
  # Follow the variable when R can read bindings safely, the node is a binding
  # of the global environment, the value is not a stream or an object view,
  # and the name can be shown in the descriptor; otherwise the view is a plain
  # view of the current value. A view opened below a binding does not follow
  # it.
  prepared <- NULL
  # jdv_source() is called at most once, and registration uses the same
  # result. The display is checked before anything is generated or tracked.
  source <- .jdv_display_source(x, display)
  view <- .jdv_display_view(source, display)
  if (
    !identical(track, FALSE) &&
      !length(resolved$steps) &&
      .jdv_track_supported() &&
      !is.null(.jdv_resource_utf8(name))
  ) {
    if (
      view %in% c("tree", "source") && !identical(source$access, "sequential")
    ) {
      prepared <- .jdv_track_prepare(globalenv(), name, x)
      if (is.character(prepared)) {
        prepared <- NULL
      }
    }
  }
  registered <- .jdv_register_internal(
    x,
    .jdv_resource_title(name, resolved),
    mode,
    collation,
    emit = FALSE,
    reason = "resource",
    title_slot = FALSE,
    tracking = if (!is.null(prepared)) {
      .jdv_tracking_json(prepared$name, "active")
    },
    source = source,
    display = display
  )
  committed <- FALSE
  on.exit(
    if (!committed) .jdv_close_internal(registered$id, notify = FALSE),
    add = TRUE
  )
  if (!is.null(prepared)) {
    entry <- get(registered$id, envir = .jdv_state$entries, inherits = FALSE)
    .jdv_track_attach(entry, prepared$ref, prepared$name, x)
  }
  descriptor <- registered$descriptor
  if (is.null(descriptor)) {
    descriptor <- .jdv_json_parse(
      registered$open,
      limit = max(1024, .jdv_max_message_bytes())
    )
  }
  result <- descriptor$params
  attr(result, "jdv_child_id") <- registered$id
  # The view/open message is queued once the response is final, before it.
  attr(result, "jdv_child_open") <- registered$open
  attr(result, "jdv_child_rebuild") <- registered$rebuild
  committed <- TRUE
  result
}

.jdv_resources_request <- function(method, params) {
  if (!.jdv_resources_active()) {
    query_error("unsupported", "This session does not provide resource trees.")
  }
  if (identical(method, "resources/children")) {
    .jdv_resource_page(.jdv_resources_params(
      params,
      c("node", "offset", "limit", "token", "want_token")
    ))
  } else if (identical(method, "resources/invalidate")) {
    .jdv_resources_params(params, character())
    .jdv_resources_invalidate()
    list(invalidated = TRUE)
  } else if (identical(method, "resources/subscribe")) {
    .jdv_resources_subscribe(params)
  } else {
    .jdv_resources_open(params)
  }
}

# Change notifications. A session that subscribed compares the listing after
# each top-level task with the one it saw last, and tells the host once when it
# differs. The comparison uses exactly what the listing shows for a binding
# (.jdv_resource_child()), so it reads bindings without evaluating them and
# calls no S3 or S4 method apart from those of the tables of other packages
# (see .jdv_source_foreign()), and it holds no value, only display metadata
# and the fingerprints described below.

.jdv_resource_changed_message <- '{"method":"resources/changed","params":{}}'

# The displayed class cannot distinguish an explicit "function" class from
# an implicit one. Record eligibility from the same read as the entry.
.jdv_resource_plain_function <- function(x) {
  is.function(x) &&
    !is.object(x) &&
    !isS4(x) &&
    is.null(attr(x, "dim", exact = TRUE))
}

# The display metadata of every binding of the global environment, in a fixed
# order that does not depend on the locale or on the order ls() returns. The
# page order of the listing is not needed here, only a repeatable one.
#
# Describing every binding again after each task costs far more than the scan
# itself, so the entries of the previous scan are reused. A fingerprint from C
# (see C_jdv_resources_fingerprint) records, for a binding whose entry is
# decided by a few stored facts, its read status, type and stored length, or
# for a plain data frame its column and row counts. A whole entry is reused
# only when the name and nonzero fingerprint match the previous read. Simple
# closures include their encoded formals and, for double defaults, scipen.
# For other plain functions of the same type we rebuild just the signature.
# The cache never retains the original values.
.jdv_resources_scan <- function() {
  names <- .jdv_resources_scan_names()
  prints <- .jdv_resources_fingerprint(names)
  if (is.null(prints)) {
    .jdv_state$res_cache <- NULL
    return(lapply(names, .jdv_resource_child))
  }
  entries <- vector("list", length(names))
  reuse <- logical(length(names))
  cache <- .jdv_state$res_cache
  if (!is.null(cache)) {
    at <- match(names, cache$names)
    reuse <- !is.na(at) & prints$code != 0L
    old <- at[reuse]
    reuse[reuse] <- cache$code[old] == prints$code[reuse] &
      cache$a[old] == prints$a[reuse] &
      cache$b[old] == prints$b[reuse] &
      cache$key[old] == prints$key[reuse]
    entries[reuse] <- cache$entries[at[reuse]]
  }
  # A binding that is described again gets the fingerprint of the very read its
  # entry is built from, not the one taken above: a method called while other
  # bindings are described can change it in between.
  code <- prints$code
  a <- prints$a
  b <- prints$b
  key <- prints$key
  plain_function <- logical(length(names))
  if (any(reuse)) {
    plain_function[reuse] <- cache$plain_function[at[reuse]]
  }
  describe <- function(i, recheck = FALSE) {
    read <- .jdv_tree_binding_read(globalenv(), names[[i]])
    plain <- .jdv_resource_plain_function(read$value)
    # Skip a failed key lookup only on the first pass. A method may
    # replace an unkeyed function with one that now has a key.
    if (recheck || !plain || code[[i]] != 0L) {
      taken <- .jdv_resources_fingerprint_read(names[[i]], read)
      code[[i]] <<- taken$code
      a[[i]] <<- taken$a
      b[[i]] <<- taken$b
      key[[i]] <<- taken$key
    }
    if (
      plain &&
        !is.null(cache) &&
        !is.na(at[[i]]) &&
        cache$plain_function[[at[[i]]]]
    ) {
      prior <- cache$entries[[at[[i]]]]
      if (identical(prior$type, typeof(read$value))) {
        plain_function[[i]] <<- TRUE
        prior$summary <- .jdv_resource_signature(read$value)
        entries[[i]] <<- prior
        return(invisible(NULL))
      }
    }
    entries[[i]] <<- .jdv_resource_child(names[[i]], read)
    plain_function[[i]] <<- plain && isTRUE(entries[[i]]$viewable)
  }
  for (i in which(!reuse)) {
    describe(i)
  }
  # Describing a binding without a fingerprint may run a method of a table of
  # another package, which may change any binding. Check every fingerprinted
  # entry once more and describe again those that no longer match, until a
  # pass describes only fingerprinted bindings, which runs no method; the
  # entries then agree with the bindings as the scan ends. Methods that keep
  # changing bindings end the checks after a few passes: the cache is then
  # dropped and every binding is described again without it, as a scan without
  # the cache would.
  # Plain functions need a fresh signature but cannot run a table method.
  ran_method <- any(!reuse & code == 0L & !plain_function)
  passes <- 0L
  while (ran_method && passes < .jdv_resources_scan_passes) {
    passes <- passes + 1L
    again <- .jdv_resources_fingerprint(names)
    stale <- if (is.null(again)) {
      code != 0L
    } else {
      again$code != code |
        (code != 0L & (again$a != a | again$b != b | again$key != key))
    }
    # A method can replace one complex function with another. Neither
    # has a key, so only a fresh signature can detect that change.
    stale <- which(stale | (code == 0L & plain_function))
    for (i in stale) {
      describe(i, recheck = TRUE)
    }
    ran_method <- any(code[stale] == 0L & !plain_function[stale])
  }
  if (ran_method) {
    .jdv_state$res_cache <- NULL
    return(lapply(names, .jdv_resource_child))
  }
  .jdv_state$res_cache <- list(
    names = names,
    entries = entries,
    plain_function = plain_function,
    code = code,
    a = a,
    b = b,
    key = key
  )
  entries
}

# The fingerprint of one read of a binding, or code 0 (never reused) when it
# cannot be taken.
.jdv_resources_fingerprint_read <- function(name, read) {
  tryCatch(
    .Call(
      C_jdv_resources_fingerprint_read,
      name,
      as.character(read$status),
      read$value
    ),
    error = function(error) list(code = 0L, a = 0, b = 0, key = "")
  )
}

# The most passes that check reused entries again within one scan.
.jdv_resources_scan_passes <- 4L

# The fingerprints of the global environment bindings `names`, or NULL when
# they cannot be taken, in which case nothing is reused.
.jdv_resources_fingerprint <- function(names) {
  tryCatch(
    .Call(C_jdv_resources_fingerprint, globalenv(), names),
    error = function(error) NULL
  )
}

# The same list without the cache, for tests that compare the two.
.jdv_resources_scan_uncached <- function() {
  lapply(.jdv_resources_scan_names(), .jdv_resource_child)
}

.jdv_resources_scan_names <- function() {
  names <- base::ls(envir = globalenv(), all.names = TRUE, sorted = FALSE)
  if (length(names) > 1L) {
    names <- tryCatch(
      names[order(names, method = "radix")],
      error = function(error) names
    )
  }
  names
}

# Forget the subscription of the ended session, and stop the task callback when
# nothing tracks a view either. Safe to call at any time.
.jdv_resources_release <- function(end_session = TRUE) {
  if (end_session) {
    .jdv_resources_invalidate()
  }
  was_subscribed <- isTRUE(.jdv_state$res_subscribed)
  .jdv_state$res_subscribed <- FALSE
  .jdv_state$res_baseline <- NULL
  .jdv_state$res_cache <- NULL
  .jdv_state$res_pending <- FALSE
  if (was_subscribed && !.jdv_track_active()) {
    .jdv_track_remove_callback()
  }
  invisible(NULL)
}

# resources/subscribe: set whether the session is told about changes.
.jdv_resources_subscribe <- function(params) {
  params <- .jdv_resources_params(params, "enabled", "enabled")
  enabled <- params$enabled
  if (
    !is.logical(enabled) ||
      is.object(enabled) ||
      length(enabled) != 1L ||
      is.na(enabled)
  ) {
    query_error("invalid_request", "enabled must be true or false.")
  }
  if (!enabled) {
    .jdv_resources_release(end_session = FALSE)
  } else if (!isTRUE(.jdv_state$res_subscribed)) {
    # The baseline exists before the response, so a change after it is seen.
    baseline <- .jdv_resources_scan()
    .jdv_state$res_baseline <- baseline
    .jdv_state$res_pending <- FALSE
    .jdv_state$res_subscribed <- TRUE
    .jdv_track_install_callback()
  }
  list(enabled = isTRUE(.jdv_state$res_subscribed))
}

# Queue resources/changed unless one is already waiting to be delivered. The
# flag is cleared whenever the queue is taken or discarded.
.jdv_resources_notify_changed <- function() {
  if (isTRUE(.jdv_state$res_pending)) {
    return(invisible(FALSE))
  }
  .jdv_notify(.jdv_resource_changed_message)
  .jdv_state$res_pending <- TRUE
  invisible(TRUE)
}

# Compare the listing with the last one seen and queue a notification when it
# differs. Returns without work under the gates of .jdv_track_poll(): while a
# request, a refresh, or another poll runs, or while the transport is busy; the
# next poll covers it. The outcome of the task (`ok`, `visible`) is not a
# condition, because a failed task can change the global environment too.
.jdv_resources_poll <- function() {
  if (!isTRUE(.jdv_state$res_subscribed)) {
    return(invisible(FALSE))
  }
  if (identical(.jdv_session_owner(), "none")) {
    .jdv_resources_release()
    return(invisible(FALSE))
  }
  if (
    isTRUE(.jdv_state$unloading) ||
      isTRUE(.jdv_state$refreshing) ||
      isTRUE(.jdv_state$tracking) ||
      isTRUE(.jdv_state$res_polling) ||
      .jdv_state$rpc_depth > 0L
  ) {
    return(invisible(FALSE))
  }
  status <- .jdv_transport_status()
  if (!is.null(status) && isTRUE(status$busy)) {
    return(invisible(FALSE))
  }
  .jdv_state$res_polling <- TRUE
  on.exit(.jdv_state$res_polling <- FALSE, add = TRUE)
  current <- .jdv_resources_scan()
  .jdv_assert_active()
  if (
    !isTRUE(.jdv_state$res_subscribed) ||
      identical(.jdv_session_owner(), "none") ||
      identical(current, .jdv_state$res_baseline)
  ) {
    return(invisible(TRUE))
  }
  .jdv_resources_invalidate()
  .jdv_state$res_baseline <- current
  .jdv_resources_notify_changed()
  if (
    identical(.jdv_session_owner(), "transport") && .jdv_state$rpc_depth == 0L
  ) {
    .jdv_transport_flush()
  }
  invisible(TRUE)
}
