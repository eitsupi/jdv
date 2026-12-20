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
# What is inspected before deparse() is called: the most nodes, the deepest
# nesting, and a rough bound on the bytes deparse() writes. These are not part
# of the protocol and may change.
.jdv_object_scan_limits <- c(100000, 256, 8 * 1024^2)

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
    # A class attribute that is not a plain character vector (for example an
    # ALTREP one) is not read and keeps the value a tree.
    language = is.null(class_attribute) ||
      (.jdv_object_plain(class_attribute, "character") &&
        length(class_attribute) == 1L &&
        identical(class_attribute, "formula")),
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

.jdv_object_representation <- function(
  type,
  text,
  language = NULL,
  truncated = FALSE
) {
  text <- .jdv_object_utf8(text)
  if (is.null(text)) {
    stop("The representation is not valid text.", call. = FALSE)
  }
  metadata <- list()
  if (!is.null(language)) {
    metadata$language <- language
  }
  if (truncated) {
    metadata$truncated <- TRUE
  }
  list(type = type, media_type = "text/plain", data = text, metadata = metadata)
}

# `text` as one UTF-8 string, or NULL when it is not a single string that can
# be converted without loss. Every representation is converted here, before
# its bytes are measured or cut.
.jdv_object_utf8 <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    return(NULL)
  }
  encoding <- Encoding(text)
  converted <- if (identical(encoding, "bytes")) {
    NA_character_
  } else if (identical(encoding, "UTF-8") || !nzchar(text)) {
    text
  } else if (identical(encoding, "latin1")) {
    iconv(text, "latin1", "UTF-8", sub = NA)
  } else if (isTRUE(l10n_info()[["UTF-8"]])) {
    text
  } else {
    iconv(text, "", "UTF-8", sub = NA)
  }
  if (is.na(converted) || !validUTF8(converted)) {
    return(NULL)
  }
  Encoding(converted) <- "UTF-8"
  converted
}

.jdv_object_altrep <- function(x) {
  isTRUE(.Call(C_jdv_tree_altrep, x))
}

# Whether `x` is a vector of `type` that can be read without calling any
# method: it has no attributes and is not ALTREP.
.jdv_object_plain <- function(x, type) {
  identical(typeof(x), type) && is.null(attributes(x)) && !.jdv_object_altrep(x)
}

# The class attribute of `x` when it is a short plain character vector, or
# NULL. Nothing is dispatched, on `x` or on the attribute.
.jdv_object_class <- function(x) {
  value <- attr(x, "class", exact = TRUE)
  if (
    !.jdv_object_plain(value, "character") ||
      length(value) < 1L ||
      length(value) > 64L ||
      anyNA(value) ||
      sum(nchar(value, type = "bytes")) > 4096L
  ) {
    return(NULL)
  }
  converted <- lapply(value, .jdv_object_utf8)
  if (any(vapply(converted, is.null, logical(1L)))) {
    return(NULL)
  }
  unlist(converted)
}

# Whether deparse() can show `x`: "ok", "altrep" when it holds a constant whose
# data an ALTREP class computes, or "limit" when it is too large or deep to
# inspect, or holds something that is not safe to inspect.
.jdv_object_scan <- function(x) {
  if (identical(typeof(x), "closure")) {
    # What deparse() prints of a closure: its formals, its body (the code even
    # when the function is compiled), and its attributes other than the source
    # reference. formals() and body() read them without dispatching, on every
    # R version.
    attributes <- attributes(x)
    attributes$srcref <- NULL
    x <- list(formals(x), body(x), attributes)
  }
  .Call(C_jdv_object_scan, x, as.numeric(.jdv_object_scan_limits))
}

# The deparsed code of `x`, bounded in lines, or the reason it is not shown
# when .jdv_object_scan() does not allow it.
# `deparse()` does not evaluate the value and does not dispatch on its class;
# `backtick` is given because its default calls mode(), which can dispatch on
# the value. One line more than the bound is requested so that a cut is
# noticed.
.jdv_object_deparse <- function(x) {
  status <- .jdv_object_scan(x)
  if (!identical(status, "ok")) {
    reason <- if (identical(status, "altrep")) {
      "Source omitted because the value contains an ALTREP object."
    } else {
      "Source omitted because the value could not be inspected safely within the inspection limits."
    }
    return(list(omitted = reason))
  }
  bound <- .jdv_object_deparse_lines
  lines <- deparse(
    x,
    width.cutoff = 80L,
    backtick = !identical(typeof(x), "symbol"),
    nlines = bound + 1L
  )
  truncated <- length(lines) > bound
  if (truncated) {
    lines <- lines[seq_len(bound)]
  }
  list(text = paste(lines, collapse = "\n"), truncated = truncated)
}

# Read a binding of `env` only when it is stored as a value: an active binding
# or a promise that has not been forced is not run. Returns the read status
# and the value.
.jdv_object_stored <- function(env, name) {
  .jdv_tree_binding_read(env, name)
}

# Bytes `from` to `to` of one line, or NULL when they do not start and end at a
# complete UTF-8 character.
.jdv_object_slice <- function(line, from, to) {
  raw <- charToRaw(line)
  if (from < 1L || to < from || to > length(raw)) {
    return(NULL)
  }
  continues <- function(byte) {
    bitwAnd(as.integer(byte), 0xC0L) == 0x80L
  }
  if (
    continues(raw[[from]]) || (to < length(raw) && continues(raw[[to + 1L]]))
  ) {
    return(NULL)
  }
  rawToChar(raw[from:to])
}

# The source text of a closure from the source reference kept in memory, or
# NULL when there is none or it cannot be read exactly. Only values already
# stored in the source file environment are read: the source file is never
# read, and active bindings and promises there are not run.
.jdv_object_srcref_text <- function(x) {
  srcref <- attr(x, "srcref", exact = TRUE)
  if (!identical(typeof(srcref), "integer") || .jdv_object_altrep(srcref)) {
    return(NULL)
  }
  srcfile <- attr(srcref, "srcfile", exact = TRUE)
  numbers <- unclass(srcref)
  attributes(numbers) <- NULL
  if (length(numbers) < 6L || anyNA(numbers[1:6]) || !is.environment(srcfile)) {
    return(NULL)
  }
  stored <- c("value", "forced")
  lines <- .jdv_object_stored(srcfile, "lines")
  fixed <- .jdv_object_stored(srcfile, "fixedNewlines")
  if (
    !lines$status %in% stored ||
      !.jdv_object_plain(lines$value, "character") ||
      !(identical(fixed$status, "unbound") ||
        (fixed$status %in% stored && .jdv_object_plain(fixed$value, "logical")))
  ) {
    return(NULL)
  }
  lines <- lines$value
  fixed <- fixed$value
  first <- numbers[[1L]]
  last <- numbers[[3L]]
  if (first < 1L || last < first) {
    return(NULL)
  }
  # srcfilecopy() always splits its lines; lines that may hold several lines
  # each are not split here, and the code is deparsed instead. So is code that
  # spans more lines than deparse() would show.
  if (
    !isTRUE(fixed) ||
      last > length(lines) ||
      last - first >= .jdv_object_deparse_lines
  ) {
    return(NULL)
  }
  selected <- lines[first:last]
  # Byte positions are those of the parsed text. They are used only for lines
  # known to be UTF-8: marked so, or in a UTF-8 locale, or ASCII.
  utf8_locale <- isTRUE(l10n_info()[["UTF-8"]])
  usable <- function(line) {
    !is.na(line) &&
      validUTF8(line) &&
      switch(
        Encoding(line),
        "UTF-8" = TRUE,
        unknown = utf8_locale ||
          !grepl("[^\\x01-\\x7f]", line, useBytes = TRUE),
        FALSE
      )
  }
  if (
    sum(nchar(selected, type = "bytes")) > 4 * .jdv_object_text_limit ||
      !all(vapply(selected, usable, logical(1L)))
  ) {
    return(NULL)
  }
  # Byte positions, not columns, since a tab or a wide character takes more
  # than one column.
  count <- length(selected)
  if (count == 1L) {
    pieces <- list(.jdv_object_slice(selected, numbers[[2L]], numbers[[4L]]))
  } else {
    head <- selected[[1L]]
    pieces <- c(
      list(.jdv_object_slice(head, numbers[[2L]], nchar(head, type = "bytes"))),
      as.list(selected[-c(1L, count)]),
      list(.jdv_object_slice(selected[[count]], 1L, numbers[[4L]]))
    )
  }
  if (any(vapply(pieces, is.null, logical(1L)))) {
    return(NULL)
  }
  # Mark each piece before joining them, so that none is converted from the
  # native encoding while it is joined.
  pieces <- vapply(
    pieces,
    function(piece) {
      Encoding(piece) <- "UTF-8"
      piece
    },
    character(1L),
    USE.NAMES = FALSE
  )
  text <- paste(pieces, collapse = "\n")
  Encoding(text) <- "UTF-8"
  text
}

# A description of the type of `x` that calls no method: the type, and the
# class attribute, stored length, and dim attribute when they can be read
# without running code. A stored length is not the number of rows of a table
# or of a stream.
.jdv_object_type_text <- function(x) {
  type <- typeof(x)
  lines <- paste0("type: ", type)
  class_attribute <- .jdv_object_class(x)
  if (!is.null(class_attribute)) {
    lines <- c(
      lines,
      paste0("class: ", paste(class_attribute, collapse = ", "))
    )
  }
  vector_types <- c(
    "logical",
    "integer",
    "double",
    "complex",
    "character",
    "raw",
    "list",
    "expression"
  )
  if (type %in% vector_types && !is.object(x) && !.jdv_object_altrep(x)) {
    lines <- c(lines, paste0("length: ", format(length(x), scientific = FALSE)))
  }
  dims <- attr(x, "dim", exact = TRUE)
  if (
    .jdv_object_plain(dims, "integer") && length(dims) <= 32L && !anyNA(dims)
  ) {
    lines <- c(lines, paste0("dim: ", paste(dims, collapse = " x ")))
  }
  paste(lines, collapse = "\n")
}

# The built-in representations of `x`, in the recommended order.
.jdv_object_builtin <- function(x) {
  text <- function(text, truncated = FALSE) {
    .jdv_object_representation("jdv.text", text, truncated = truncated)
  }
  # The code of `code` (`x` or the expression of a quosure) as the first
  # representation, followed by `extra`. Code that is not shown leaves one
  # plain text description of `x` and the reason.
  show <- function(deparsed, type = "jdv.source", extra = list()) {
    if (!is.null(deparsed$omitted)) {
      return(list(text(paste0(
        .jdv_object_type_text(x),
        "\n",
        deparsed$omitted
      ))))
    }
    first <- .jdv_object_representation(
      type,
      deparsed$text,
      language = if (identical(type, "jdv.source")) "r",
      truncated = deparsed$truncated
    )
    c(list(first), extra)
  }
  switch(
    typeof(x),
    closure = {
      kept <- .jdv_object_srcref_text(x)
      show(
        if (is.null(kept)) {
          .jdv_object_deparse(x)
        } else {
          list(text = kept, truncated = FALSE)
        }
      )
    },
    builtin = ,
    special = show(.jdv_object_deparse(x), type = "jdv.text"),
    symbol = ,
    expression = show(.jdv_object_deparse(x)),
    language = if ("quosure" %in% .jdv_object_class(x)) {
      show(
        .jdv_object_deparse(.subset2(x, 2L)),
        extra = list(text("The environment of this quosure is not shown."))
      )
    } else {
      show(.jdv_object_deparse(x))
    },
    list(text(.jdv_object_type_text(x)))
  )
}

# Build the representations of `x`. A built-in representation that cannot be
# generated falls back to the description of the type, and that to the type
# alone.
.jdv_object_generate <- function(x) {
  tryCatch(
    .jdv_object_builtin(x),
    error = function(error) {
      tryCatch(
        list(.jdv_object_representation("jdv.text", .jdv_object_type_text(x))),
        error = function(error) {
          list(.jdv_object_representation(
            "jdv.text",
            paste0("type: ", typeof(x))
          ))
        }
      )
    }
  )
}

# Cut `text` to at most `bytes` UTF-8 bytes at a complete character, at the
# last line break when one is in the last quarter.
.jdv_object_cut <- function(text, bytes, newline = TRUE) {
  if (nchar(text, type = "bytes") <= bytes) {
    return(text)
  }
  .jdv_object_cut_raw(charToRaw(text), bytes, newline)
}

# The UTF-8 bytes `raw` of a text longer than `bytes`, cut as .jdv_object_cut()
# does. Without `newline`, only complete characters are kept, so a longer cut
# never gives a shorter text.
.jdv_object_cut_raw <- function(raw, bytes, newline = TRUE) {
  end <- max(0L, as.integer(floor(bytes)))
  # When the first byte left out continues a character, leave out that whole
  # character.
  while (end > 0L && bitwAnd(as.integer(raw[[end + 1L]]), 0xC0L) == 0x80L) {
    end <- end - 1L
  }
  if (end > 0L) {
    # The byte that starts the character left out.
    end <- end - (bitwAnd(as.integer(raw[[end + 1L]]), 0xC0L) == 0x80L)
  }
  kept <- raw[seq_len(end)]
  if (newline) {
    newlines <- which(kept == as.raw(10L))
    if (length(newlines)) {
      last <- newlines[[length(newlines)]]
      if (last >= 0.75 * end && last > 1L) {
        kept <- kept[seq_len(last - 1L)]
      }
    }
  }
  out <- rawToChar(kept)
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

.jdv_object_too_large <- function() {
  query_error(
    "limit_exceeded",
    "The object view does not fit the message limit."
  )
}

# Keep the text of all representations within the text limit, cutting the
# later ones first. A representation whose text is cut away entirely is
# dropped; at least one must remain.
.jdv_object_fit_text <- function(representations, limit) {
  remaining <- limit
  kept <- list()
  for (representation in representations) {
    cut <- .jdv_object_truncate(representation, remaining)
    if (nzchar(representation$data) && !nzchar(cut$data)) {
      next
    }
    kept[[length(kept) + 1L]] <- cut
    remaining <- max(0, remaining - nchar(cut$data, type = "bytes"))
  }
  if (!length(kept)) {
    .jdv_object_too_large()
  }
  kept
}

.jdv_object_wire <- function(representations) {
  jdv_json_array(lapply(representations, function(representation) {
    representation$metadata <- jdv_json_object(representation$metadata)
    jdv_json_object(representation)
  }))
}

# What the descriptor says about the value: read once, when the view opens.
.jdv_object_facts <- function(x) {
  list(
    type = typeof(x),
    class = tryCatch(.jdv_object_class(x), error = function(error) NULL)
  )
}

.jdv_object_descriptor <- function(
  id,
  generation,
  title,
  parent,
  facts,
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
    type = facts$type
  )
  if (!is.null(facts$class)) {
    params$class <- jdv_json_array(as.list(facts$class))
  }
  if (!is.null(parent)) {
    params$parent <- parent$id
  }
  list(method = "view/open", params = jdv_json_object(params))
}

# Encode the descriptor so that the view/open notification, with `reserve`
# bytes to spare, fits the message limit. Optional representations of lower
# priority are dropped first, then the text of the first one is cut to the
# longest prefix that fits once encoded. Only the text already generated is
# reused. The response that opens the view repeats the descriptor in an
# envelope; the caller passes the difference in size as `reserve`.
.jdv_object_encode <- function(
  id,
  generation,
  title,
  parent,
  facts,
  reason,
  representations,
  reserve = 0
) {
  limit <- .jdv_object_message_limit() - reserve
  if (limit < 1) {
    .jdv_object_too_large()
  }
  representations <- .jdv_object_fit_text(
    representations,
    .jdv_object_text_limit
  )
  build <- function(representations) {
    descriptor <- .jdv_object_descriptor(
      id,
      generation,
      title,
      parent,
      facts,
      reason,
      representations
    )
    open <- tryCatch(
      .jdv_json_encode(descriptor, limit, work_limit = .jdv_page_work_bytes()),
      jdv_error_limit_exceeded = function(error) NULL
    )
    if (is.null(open)) {
      return(NULL)
    }
    list(
      open = open,
      descriptor = descriptor,
      representations = representations
    )
  }
  repeat {
    built <- build(representations)
    if (!is.null(built)) {
      return(built)
    }
    if (length(representations) == 1L) {
      break
    }
    representations <- representations[-length(representations)]
  }
  # The escaped size of text is not proportional to its bytes, so search for
  # the longest prefix of complete characters that fits. A longer prefix never
  # encodes shorter, which the search needs; a near line break is preferred
  # only once the prefix is found.
  first <- representations[[1L]]
  raw <- charToRaw(first$data)
  with_text <- function(text) {
    candidate <- representations
    candidate[[1L]]$data <- text
    candidate[[1L]]$metadata$truncated <- TRUE
    candidate
  }
  low <- 1
  high <- length(raw) - 1
  best <- NULL
  while (low <= high) {
    middle <- (low + high) %/% 2
    text <- .jdv_object_cut_raw(raw, middle, newline = FALSE)
    if (!nzchar(text)) {
      # Not even one character yet: a longer prefix may fit.
      low <- middle + 1
      next
    }
    built <- build(with_text(text))
    if (is.null(built)) {
      high <- middle - 1
    } else {
      best <- list(built = built, bytes = middle)
      low <- middle + 1
    }
  }
  if (is.null(best)) {
    .jdv_object_too_large()
  }
  # A shorter prefix fits as well.
  text <- .jdv_object_cut_raw(raw, best$bytes, newline = TRUE)
  if (nzchar(text)) {
    built <- build(with_text(text))
    if (!is.null(built)) {
      return(built)
    }
  }
  best$built
}

# Make the response that opens an object view fit the message limit as well
# as its view/open notification, rebuilding both from the representations
# when the response envelope (its id and warnings) is larger than that of the
# notification.
.jdv_object_response <- function(response, rebuild, open) {
  skeleton <- response
  skeleton$result <- jdv_json_object()
  bytes <- function(x) {
    nchar(.jdv_json_encode(x, .Machine$integer.max), type = "bytes")
  }
  reserve <- bytes(skeleton) -
    bytes(list(method = "view/open", params = jdv_json_object()))
  if (
    nchar(open, type = "bytes") + max(0, reserve) <= .jdv_object_message_limit()
  ) {
    return(list(response = response, open = open))
  }
  rebuilt <- rebuild(max(0, reserve))
  response$result <- rebuilt$descriptor$params
  list(response = response, open = rebuilt$open)
}
