# Object views
#
# An object view shows a value as representations instead of a grid or a tree.
# The producer first decides which view to open (without generating anything),
# then builds the representations, checks them, and only then registers the
# view. The built-in representations never call a method defined for the value:
# they read the stored value, use deparse() for language objects, and describe
# the type of anything else.

# The text of all representations together, in UTF-8 bytes.
.jdv_object_text_limit <- 1024^2
# Each of the view/open notification and the response that opens the view.
.jdv_object_message_limit <- function() {
  min(2 * 1024^2, .jdv_max_message_bytes())
}
# The deparse() of a value stops after this many lines.
.jdv_object_deparse_lines <- 100000L

# Object views are snapshots: they cannot be refreshed, tracked, or described
# by a grid schema.
.jdv_object_unsupported <- function(entry, what) {
  if (identical(entry$mode, "object")) {
    query_error("unsupported", paste0("Object views cannot be ", what, "."))
  }
  invisible(NULL)
}

# Whether `display = "auto"` opens `x` as an object view. `x` is a value that
# would otherwise open as a tree. Only the type and the class attribute are
# read, so no method is called.
.jdv_object_auto <- function(x) {
  class_attribute <- attr(x, "class", exact = TRUE)
  switch(
    typeof(x),
    closure = ,
    builtin = ,
    special = ,
    symbol = TRUE,
    language = is.null(class_attribute) ||
      identical(class_attribute, "formula"),
    externalptr = ,
    weakref = ,
    bytecode = is.null(class_attribute),
    FALSE
  )
}

# Whether the current session opens `source` (a jdv_source() result) as an
# object view with `display = "auto"`.
.jdv_object_selected <- function(source) {
  identical(source$kind, "tree") &&
    "object" %in% .jdv_session_view_kinds() &&
    .jdv_object_auto(source$data)
}

.jdv_object_representation <- function(type, text, language = NULL) {
  metadata <- list()
  if (!is.null(language)) {
    metadata$language <- language
  }
  list(type = type, media_type = "text/plain", data = text, metadata = metadata)
}

# Lines of deparse(), bounded in count. `deparse()` does not dispatch on the
# class of the value and does not evaluate it.
.jdv_object_deparse <- function(x) {
  lines <- deparse(x, width.cutoff = 80L, nlines = .jdv_object_deparse_lines)
  paste(lines, collapse = "\n")
}

# The source text of a closure from the source reference kept in memory, or
# NULL when there is none. The source file is never read.
.jdv_object_srcref_text <- function(x) {
  srcref <- attr(x, "srcref", exact = TRUE)
  if (!is.integer(srcref) || length(srcref) < 6L || anyNA(srcref[1:6])) {
    return(NULL)
  }
  srcfile <- attr(srcref, "srcfile", exact = TRUE)
  if (!is.environment(srcfile)) {
    return(NULL)
  }
  lines <- get0("lines", envir = srcfile, inherits = FALSE)
  if (!is.character(lines) || anyNA(lines)) {
    return(NULL)
  }
  if (!isTRUE(get0("fixedNewlines", envir = srcfile, inherits = FALSE))) {
    lines <- unlist(strsplit(paste0(lines, "\n"), "\n", fixed = TRUE))
  }
  first <- srcref[[1L]]
  last <- srcref[[3L]]
  if (first < 1L || last < first || last > length(lines)) {
    return(NULL)
  }
  selected <- lines[first:last]
  count <- length(selected)
  selected[[count]] <- substr(selected[[count]], 1L, srcref[[6L]])
  selected[[1L]] <- substr(selected[[1L]], srcref[[5L]], nchar(selected[[1L]]))
  text <- paste(selected, collapse = "\n")
  if (!validUTF8(enc2utf8(text))) {
    return(NULL)
  }
  text
}

# A description of the type of `x` that calls no method: the type, and the
# class attribute, stored length, and dim attribute when they are cheap to
# read. A stored length is not the number of rows of a table or of a stream.
.jdv_object_type_text <- function(x) {
  lines <- paste0("type: ", typeof(x))
  class_attribute <- attr(x, "class", exact = TRUE)
  if (
    is.character(class_attribute) &&
      length(class_attribute) >= 1L &&
      length(class_attribute) <= 64L &&
      !anyNA(class_attribute) &&
      sum(nchar(class_attribute, type = "bytes")) <= 4096L
  ) {
    lines <- c(
      lines,
      paste0("class: ", paste(class_attribute, collapse = ", "))
    )
  }
  if (
    !is.object(x) &&
      typeof(x) %in%
        c(
          "logical",
          "integer",
          "double",
          "complex",
          "character",
          "raw",
          "list",
          "expression"
        )
  ) {
    lines <- c(lines, paste0("length: ", format(length(x), scientific = FALSE)))
  }
  dims <- attr(x, "dim", exact = TRUE)
  if (is.integer(dims) && length(dims) <= 32L && !anyNA(dims)) {
    lines <- c(lines, paste0("dim: ", paste(dims, collapse = " x ")))
  }
  paste(lines, collapse = "\n")
}

# The built-in representations of `x`, in the recommended order.
.jdv_object_builtin <- function(x) {
  source <- function(text) {
    .jdv_object_representation("jdv.source", text, language = "r")
  }
  text <- function(text) {
    .jdv_object_representation("jdv.text", text)
  }
  class_attribute <- attr(x, "class", exact = TRUE)
  switch(
    typeof(x),
    closure = list(source(
      .jdv_object_srcref_text(x) %||% .jdv_object_deparse(x)
    )),
    builtin = ,
    special = list(text(.jdv_object_deparse(x))),
    symbol = ,
    expression = list(source(.jdv_object_deparse(x))),
    language = if ("quosure" %in% class_attribute) {
      list(
        source(.jdv_object_deparse(.subset2(x, 2L))),
        text("The environment of this quosure is not shown.")
      )
    } else {
      list(source(.jdv_object_deparse(x)))
    },
    list(text(.jdv_object_type_text(x)))
  )
}

# Build the representations of `x`. A built-in representation that cannot be
# generated falls back to the description of the type.
.jdv_object_generate <- function(x) {
  tryCatch(
    .jdv_object_builtin(x),
    error = function(error) {
      list(.jdv_object_representation("jdv.text", .jdv_object_type_text(x)))
    }
  )
}

# Cut `text` to at most `bytes` UTF-8 bytes at a complete character, at the
# last line break when one is in the last quarter.
.jdv_object_cut <- function(text, bytes) {
  if (nchar(text, type = "bytes") <= bytes) {
    return(text)
  }
  raw <- charToRaw(text)[seq_len(max(0, bytes))]
  # Drop the continuation bytes of a character that does not fit.
  end <- length(raw)
  while (end > 0L && bitwAnd(as.integer(raw[[end]]), 0xC0L) == 0x80L) {
    end <- end - 1L
  }
  if (end > 0L && as.integer(raw[[end]]) >= 0xC0L) {
    end <- end - 1L
  }
  raw <- raw[seq_len(end)]
  newlines <- which(raw == as.raw(10L))
  if (length(newlines)) {
    last <- newlines[[length(newlines)]]
    if (last >= 0.75 * end) {
      raw <- raw[seq_len(last - 1L)]
    }
  }
  out <- rawToChar(raw)
  Encoding(out) <- "UTF-8"
  out
}

.jdv_object_truncate <- function(representation, bytes) {
  text <- representation$data
  cut <- .jdv_object_cut(text, bytes)
  if (!identical(cut, text)) {
    representation$data <- cut
    representation$metadata$truncated <- TRUE
  }
  representation
}

# Keep the text of all representations within the text limit, cutting the
# later ones first. The first representation is the required plain text one.
.jdv_object_fit_text <- function(representations, limit) {
  remaining <- limit
  for (index in seq_along(representations)) {
    representation <- .jdv_object_truncate(representations[[index]], remaining)
    representations[[index]] <- representation
    remaining <- max(0, remaining - nchar(representation$data, type = "bytes"))
  }
  representations
}

.jdv_object_wire <- function(representations) {
  jdv_json_array(lapply(representations, function(representation) {
    representation$metadata <- jdv_json_object(representation$metadata)
    jdv_json_object(representation)
  }))
}

.jdv_object_descriptor <- function(
  id,
  generation,
  title,
  parent,
  value,
  reason,
  representations
) {
  params <- list(
    view = id,
    kind = "object",
    access = "snapshot",
    encoding = "jdv-json",
    generation = generation,
    title = title,
    reason = reason,
    representations = .jdv_object_wire(representations),
    type = typeof(value)
  )
  class_attribute <- attr(value, "class", exact = TRUE)
  if (
    is.character(class_attribute) &&
      length(class_attribute) >= 1L &&
      length(class_attribute) <= 64L &&
      !anyNA(class_attribute) &&
      sum(nchar(class_attribute, type = "bytes")) <= 4096L
  ) {
    params$class <- jdv_json_array(as.list(class_attribute))
  }
  if (!is.null(parent)) {
    params$parent <- parent$id
  }
  list(method = "view/open", params = jdv_json_object(params))
}

# Encode the descriptor so that the view/open notification and the response
# that opens the view each fit the message limit. Optional representations of
# lower priority are dropped first, then the remaining text is cut. Only the
# text already generated is reused.
.jdv_object_encode <- function(
  id,
  generation,
  title,
  parent,
  value,
  reason,
  representations
) {
  limit <- .jdv_object_message_limit()
  # The response repeats the descriptor inside an envelope with an id of at
  # most 128 bytes and its warnings; keep room for them. A response that still
  # does not fit fails when it is encoded, before the view/open is sent.
  envelope <- 512
  representations <- .jdv_object_fit_text(
    representations,
    .jdv_object_text_limit
  )
  repeat {
    descriptor <- .jdv_object_descriptor(
      id,
      generation,
      title,
      parent,
      value,
      reason,
      representations
    )
    open <- .jdv_json_encode(descriptor, .Machine$integer.max)
    size <- nchar(open, type = "bytes")
    if (size + envelope <= limit) {
      return(list(open = open, descriptor = descriptor))
    }
    if (length(representations) > 1L) {
      representations <- representations[-length(representations)]
      next
    }
    text <- representations[[1L]]$data
    text_bytes <- nchar(text, type = "bytes")
    if (!text_bytes) {
      query_error(
        "limit_exceeded",
        "The object view does not fit the message limit."
      )
    }
    over <- size + envelope - limit
    target <- max(0, text_bytes - over - max(64, text_bytes %/% 8))
    shorter <- .jdv_object_truncate(representations[[1L]], target)
    if (!nzchar(shorter$data)) {
      query_error(
        "limit_exceeded",
        "The object view does not fit the message limit."
      )
    }
    representations[[1L]] <- shorter
  }
}
