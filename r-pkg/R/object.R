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

# Displays ---------------------------------------------------------------------
#
# A display names how a value is opened: "auto" lets the producer choose,
# "tree" forces a tree view, "object" opens an object view with the built-in
# representations, and "print" opens one with the output of the value's
# printing method.

.jdv_displays <- c("auto", "tree", "object", "print")

# The displays a session listed in its hello, computed when the hello is
# created: none unless the host accepts object views, and "print" only where
# printed output can be captured.
.jdv_session_displays_now <- function() {
  if (!"object" %in% .jdv_state$session_view_kinds) {
    return(NULL)
  }
  c("auto", "tree", "object", if (.jdv_object_print_supported()) "print")
}

# The `display` argument of jdv_view() and jdv_register() when it is given:
# exactly one of the names, as a plain string. Partial matching is not
# allowed, because "print" runs code. A classed value is refused rather than
# compared, since comparing it could dispatch on it. The result is the
# package's own name, without the argument's names or other attributes, so
# that later comparisons agree with the check.
.jdv_display_arg <- function(display) {
  if (
    !is.character(display) ||
      is.object(display) ||
      length(display) != 1L ||
      is.na(display)
  ) {
    position <- NA_integer_
  } else {
    position <- match(as.vector(display), .jdv_displays)
  }
  if (is.na(position)) {
    jdv_abort(
      "invalid_argument",
      "'display' must be one of \"auto\", \"tree\", \"object\", or \"print\"."
    )
  }
  .jdv_displays[[position]]
}

# The `display` parameter of a request: "auto" when it is omitted. A name that
# this producer does not define is `invalid_request`, and a defined one that
# the session did not list in its hello is `unsupported`, so a host can ask
# only for what the session offered.
.jdv_display_param <- function(params) {
  if (!"display" %in% names(params)) {
    return("auto")
  }
  display <- params$display
  if (
    !is.character(display) ||
      is.object(display) ||
      length(display) != 1L ||
      is.na(display) ||
      !display %in% .jdv_displays
  ) {
    query_error("invalid_request", "Invalid display.")
  }
  display <- .jdv_displays[[match(as.vector(display), .jdv_displays)]]
  if (!display %in% .jdv_state$session_displays) {
    query_error(
      "unsupported",
      paste0("This session does not offer display \"", display, "\".")
    )
  }
  display
}

# jdv_source(x), or NULL for display "object", which reads the original value
# without classifying it: jdv_source() dispatches on the value.
.jdv_display_source <- function(x, display) {
  if (identical(display, "object")) NULL else jdv_source(x)
}

# How a value opens with `display` in the current session: "object" or "print"
# for an object view, "tree" for a tree view, or "source" for the view that
# jdv_source() selects (a grid, a sequential grid, or a tree). `source` is
# .jdv_display_source(x, display). Raises `unsupported` before anything is
# generated when the display does not apply.
.jdv_display_view <- function(source, display) {
  objects <- "object" %in% .jdv_session_view_kinds()
  no_objects <- function() {
    query_error(
      "unsupported",
      paste0(
        "The viewer does not accept object views, so display \"",
        display,
        "\" cannot be used."
      )
    )
  }
  switch(
    display,
    auto = if (.jdv_object_selected(source)) "object" else "source",
    tree = {
      if (identical(source$kind, "grid")) {
        query_error(
          "unsupported",
          "A value that opens as a grid cannot be shown as a tree."
        )
      }
      "tree"
    },
    object = {
      if (!objects) {
        no_objects()
      }
      "object"
    },
    print = {
      if (!objects) {
        no_objects()
      }
      if (identical(source$access, "sequential")) {
        query_error("unsupported", "A sequential source cannot be printed.")
      }
      if (!.jdv_object_print_supported()) {
        query_error(
          "unsupported",
          "Printed output can be shown only in a UTF-8 session."
        )
      }
      "print"
    }
  )
}

# A printing method can run any code, including code that closes views or
# ends the session. Fails when the session that was current before the
# representations were generated has ended, so nothing is registered in a
# later session.
.jdv_display_check_session <- function(session) {
  if (
    !identical(.jdv_state$session_counter, session) ||
      identical(.jdv_session_owner(), "none")
  ) {
    query_error(
      "view_not_found",
      "The viewer session ended while the view was being opened."
    )
  }
  invisible(NULL)
}

# The representations of `x` for an object view opened as `view`.
.jdv_display_representations <- function(x, source, view) {
  if (identical(view, "print")) {
    .jdv_object_print(x, source)
  } else {
    .jdv_object_generate(x)
  }
}

# The classes that jdv_source() opens as sequential grids, with their
# packages' own subclasses.
.jdv_display_stream_classes <- function() {
  unlist(lapply(.jdv_source_foreign_tables, function(table) {
    c(table$classes, table$also)
  }))
}

# Fails because a value that opens as an object view cannot follow a variable.
# The message names the argument `what` (such as "'track = TRUE'") and the
# display, and suggests the display that would follow the variable: "auto"
# for a data frame or matrix, "tree" for another value that is not a stream.
# The class attribute is read as stored, without dispatching anything.
.jdv_display_untrackable <- function(x, source, display, what) {
  stream <- if (is.null(source)) {
    class_attribute <- attr(x, "class", exact = TRUE)
    is.character(class_attribute) &&
      any(class_attribute %in% .jdv_display_stream_classes())
  } else {
    identical(source$access, "sequential")
  }
  table <- !stream &&
    if (is.null(source)) {
      is.data.frame(x) || is.matrix(x)
    } else {
      identical(source$kind, "grid")
    }
  advice <- if (stream) {
    ""
  } else if (table) {
    "; use display = \"auto\" to follow the variable in a grid view"
  } else {
    "; use display = \"tree\" to follow the variable in a tree view"
  }
  jdv_abort(
    "invalid_argument",
    paste0(
      what,
      " cannot be used with display = \"",
      display,
      "\": the value opens as an object view, which does not follow a ",
      "variable",
      advice,
      "."
    )
  )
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
    error = function(error) .jdv_object_generate_type(x)
  )
}

# The description of the type of `x` as the only representation, or the type
# alone when that cannot be generated.
.jdv_object_generate_type <- function(x) {
  tryCatch(
    list(.jdv_object_representation("jdv.text", .jdv_object_type_text(x))),
    error = function(error) {
      list(.jdv_object_representation("jdv.text", paste0("type: ", typeof(x))))
    }
  )
}

# Printed output -------------------------------------------------------------
#
# `display = "print"` shows what print(), or methods::show() for an S4 object,
# writes to the output diversion. The output goes to a connection (see
# capture.c) that keeps only its first bytes, so a long output does not use
# memory in proportion to its length. The printing method itself is not
# limited: it runs to the end, and what it allocates, reads, or writes
# elsewhere is not bounded. The message stream, warnings, and options such as
# `width` and `max.print` are left as they are.

# Whether printed output can be captured now: the connection API this build
# was compiled against is the one it supports, and output is written in UTF-8.
# The locale is checked at each use because it can change during a session.
.jdv_object_print_supported <- function() {
  isTRUE(.Call(C_jdv_capture_available)) && isTRUE(l10n_info()[["UTF-8"]])
}

# Remove the output diversions above `depth`, ours and any a method added,
# but never one that was there before. Stops if a removal makes no progress.
.jdv_capture_unwind <- function(depth) {
  repeat {
    current <- sink.number()
    if (current <= depth) {
      break
    }
    sink()
    if (sink.number() >= current) {
      break
    }
  }
}

# The output diversion depth and the connection number messages go to.
.jdv_capture_depths <- function() {
  c(output = sink.number(), messages = sink.number(type = "message"))
}

# Send messages back to `original`, the connection they went to before
# printing (NULL for standard error), if it is still the connection with that
# number; a method may have closed it and opened another one that took its
# number. Otherwise messages go to standard error.
.jdv_capture_restore_messages <- function(number, original) {
  current <- if (!is.null(original)) {
    tryCatch(getConnection(number), error = function(error) NULL)
  }
  if (
    !is.null(current) &&
      identical(attr(current, "conn_id"), attr(original, "conn_id"))
  ) {
    sink(current, type = "message")
  } else {
    sink(type = "message")
  }
}

# Open the capture connection and divert output to it.
.jdv_capture_divert <- function(connection) {
  open(connection, "w")
  sink(connection)
}

# Flush the active output diversion, which writes nothing.
.jdv_capture_probe <- function() {
  flush(stdout())
}

# Whether the capture connection still exists. After it is destroyed, its
# number may belong to another connection, which must not be touched.
.jdv_capture_alive <- function(capture) {
  isTRUE(.Call(C_jdv_capture_alive, capture[[2L]]))
}

# Evaluate `expr` once with its output diverted to a new capture holding at
# most `capacity` bytes. Returns list(bytes, overflow, failed). The caller's
# output diversions are restored on error and interrupt as long as the method
# keeps those that were there when it started. A change to the output
# destination that is detected is an error; not every change can be detected,
# and output sent elsewhere is not recovered.
.jdv_capture_output <- function(expr, capacity = .jdv_object_text_limit) {
  if (isTRUE(.jdv_state$printing)) {
    query_error(
      "producer_error",
      "A value cannot be printed while another is being printed."
    )
  }
  .jdv_state$printing <- TRUE
  # Registered first so that it runs last, whatever fails before or after.
  on.exit(.jdv_state$printing <- FALSE, add = TRUE)
  capture <- NULL
  installed <- FALSE
  depths <- NULL
  original_messages <- NULL
  on.exit(
    suspendInterrupts({
      # Each step is attempted even if an earlier one fails, and none of them
      # replaces the condition that is unwinding.
      if (installed) {
        try(.jdv_capture_unwind(depths[["output"]]), silent = TRUE)
      }
      if (!is.null(capture)) {
        if (.jdv_capture_alive(capture)) {
          # A method that sent messages to the capture leaves it in use, and
          # R does not close a connection in use.
          try(
            {
              messages <- sink.number(type = "message")
              if (
                messages != depths[["messages"]] &&
                  messages == as.integer(capture[[1L]])
              ) {
                .jdv_capture_restore_messages(
                  depths[["messages"]],
                  original_messages
                )
              }
            },
            silent = TRUE
          )
          if (.jdv_capture_alive(capture)) {
            try(close(capture[[1L]]), silent = TRUE)
          }
        }
        .Call(C_jdv_capture_release, capture[[2L]])
      }
    }),
    add = TRUE,
    after = FALSE
  )
  depths <- .jdv_capture_depths()
  if (depths[["messages"]] != 2L) {
    original_messages <- getConnection(depths[["messages"]])
  }
  suspendInterrupts({
    capture <- .Call(C_jdv_capture_new, capacity)
    # Marked before diverting: the cleanup removes only diversions above the
    # starting depth, so it is safe even if diverting failed part way.
    installed <- TRUE
    .jdv_capture_divert(capture[[1L]])
  })
  force(expr)
  intact <- suspendInterrupts({
    # stdout() is the number of the active diversion; a number alone does not
    # identify a connection, so the flush below confirms it.
    intact <- identical(.jdv_capture_depths(), depths + c(1L, 0L)) &&
      .jdv_capture_alive(capture) &&
      as.integer(stdout()) == as.integer(capture[[1L]])
    if (intact) {
      # flush(stdout()) writes nothing and reaches only the active diversion.
      .Call(C_jdv_capture_arm, capture[[2L]])
      .jdv_capture_probe()
      intact <- isTRUE(.Call(C_jdv_capture_check, capture[[2L]]))
    }
    if (intact) {
      sink()
      installed <- FALSE
      intact <- identical(.jdv_capture_depths(), depths)
    }
    intact
  })
  if (!intact) {
    query_error(
      "producer_error",
      "The output destination changed while the value was printed."
    )
  }
  .Call(C_jdv_capture_take, capture[[2L]])
}

# The UTF-8 bytes `raw` without a character cut off at its end.
.jdv_object_complete_utf8 <- function(raw) {
  n <- length(raw)
  start <- n
  # Step back over at most three continuation bytes to the lead byte.
  while (
    start > 0L &&
      start > n - 3L &&
      bitwAnd(as.integer(raw[[start]]), 0xC0L) == 0x80L
  ) {
    start <- start - 1L
  }
  if (start < 1L) {
    return(raw)
  }
  lead <- as.integer(raw[[start]])
  size <- if (lead < 0x80L) {
    1L
  } else if (bitwAnd(lead, 0xE0L) == 0xC0L) {
    2L
  } else if (bitwAnd(lead, 0xF0L) == 0xE0L) {
    3L
  } else if (bitwAnd(lead, 0xF8L) == 0xF0L) {
    4L
  } else {
    1L
  }
  if (start + size - 1L > n) raw[seq_len(start - 1L)] else raw
}

# The representations of `x` for `display = "print"`: the output of print(),
# or of methods::show() for an S4 object, run once. `source` is the result of
# jdv_source(x); a sequential source is not printed, so that no stream is
# read. A failure of the method is `producer_error`, with no fallback to
# another display.
.jdv_object_print <- function(x, source) {
  if (identical(source$access, "sequential")) {
    query_error("unsupported", "A sequential source cannot be printed.")
  }
  if (!.jdv_object_print_supported()) {
    query_error(
      "unsupported",
      "Printed output can be shown only in a UTF-8 session."
    )
  }
  captured <- tryCatch(
    # A few bytes beyond the text limit, so that output that overflows is
    # still longer than the limit once an incomplete last character is
    # removed, and is cut like other text: at a near line break.
    .jdv_capture_output(
      if (isS4(x)) methods::show(x) else print(x),
      capacity = .jdv_object_text_limit + 4
    ),
    # Any failure, including a jdv error raised inside the method, fails the
    # print; the capture's own errors already say why.
    error = function(error) {
      if (inherits(error, "jdv_error_producer_error")) {
        stop(error)
      }
      query_error(
        "producer_error",
        paste0("The value could not be printed: ", conditionMessage(error))
      )
    }
  )
  if (isTRUE(captured[[3L]])) {
    query_error("producer_error", "The printed output could not be captured.")
  }
  overflow <- isTRUE(captured[[2L]])
  bytes <- captured[[1L]]
  if (overflow) {
    bytes <- .jdv_object_complete_utf8(bytes)
  }
  text <- if (any(bytes == as.raw(0L))) NA_character_ else rawToChar(bytes)
  if (!is.na(text) && validUTF8(text)) {
    Encoding(text) <- "UTF-8"
  } else {
    text <- NA_character_
  }
  if (is.na(text)) {
    # Output that is not valid UTF-8 is replaced by the type, as for the
    # built-in representations.
    return(.jdv_object_generate_type(x))
  }
  if (overflow && !nzchar(text)) {
    .jdv_object_too_large()
  }
  representation <- .jdv_object_truncate(
    .jdv_object_representation("jdv.text", text, truncated = overflow),
    .jdv_object_text_limit
  )
  list(representation)
}

# Representations -------------------------------------------------------------

# Check `representations` against the rules for object view descriptors
# before a view is registered, whichever way they were generated.
.jdv_object_validate <- function(representations) {
  invalid <- function(why) {
    query_error(
      "producer_error",
      paste0("The object view has an invalid representation: ", why, ".")
    )
  }
  ascii <- function(x, min, max, pattern) {
    is.character(x) &&
      length(x) == 1L &&
      !is.na(x) &&
      Encoding(x) != "bytes" &&
      validUTF8(x) &&
      nchar(x, type = "bytes") >= min &&
      nchar(x, type = "bytes") <= max &&
      grepl(pattern, x, perl = TRUE)
  }
  if (!is.list(representations) || !length(representations)) {
    invalid("there is none")
  }
  keys <- character()
  plain <- FALSE
  for (representation in representations) {
    if (
      !is.list(representation) ||
        is.null(names(representation)) ||
        anyDuplicated(names(representation)) ||
        !all(c("type", "media_type", "data") %in% names(representation)) ||
        !all(
          names(representation) %in% c("type", "media_type", "data", "metadata")
        )
    ) {
      invalid("its fields are not type, media_type, data, and metadata")
    }
    type <- representation[["type"]]
    component <- "[a-z0-9][a-z0-9_-]*"
    if (
      !ascii(type, 1L, 128L, paste0("^", component, "(\\.", component, ")+\\z"))
    ) {
      invalid("its type is not valid")
    }
    if (startsWith(type, "jdv.") && !type %in% c("jdv.source", "jdv.text")) {
      invalid("its type is reserved")
    }
    media_type <- representation[["media_type"]]
    token <- "[a-z0-9][a-z0-9!#$&^_.+-]*"
    if (!ascii(media_type, 3L, 255L, paste0("^", token, "/", token, "\\z"))) {
      invalid("its media type is not valid")
    }
    if (identical(media_type, "text/plain")) {
      data <- representation[["data"]]
      if (
        !is.character(data) ||
          length(data) != 1L ||
          is.na(data) ||
          !identical(Encoding(data), "UTF-8") && !.jdv_object_ascii(data)
      ) {
        invalid("its text is not a UTF-8 string")
      }
      if (!validUTF8(data)) {
        invalid("its text is not a UTF-8 string")
      }
      plain <- TRUE
    }
    metadata <- representation[["metadata"]]
    if (!is.null(metadata)) {
      if (
        !is.list(metadata) ||
          length(metadata) && anyDuplicated(names(metadata)) ||
          length(metadata) &&
            (is.null(names(metadata)) || anyNA(names(metadata)))
      ) {
        invalid("its metadata is not an object")
      }
      if (
        !is.null(metadata[["language"]]) &&
          !ascii(metadata[["language"]], 1L, 64L, "^[!-~]+\\z")
      ) {
        invalid("its language is not valid")
      }
      if (
        !is.null(metadata[["truncated"]]) &&
          !(is.logical(metadata[["truncated"]]) &&
            length(metadata[["truncated"]]) == 1L &&
            !is.na(metadata[["truncated"]]))
      ) {
        invalid("its truncated flag is not a Boolean")
      }
    }
    key <- paste(type, media_type)
    if (key %in% keys) {
      invalid("two have the same type and media type")
    }
    keys <- c(keys, key)
  }
  if (!plain) {
    invalid("none is plain text")
  }
  invisible(representations)
}

.jdv_object_ascii <- function(x) {
  !any(charToRaw(x) > as.raw(0x7FL))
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
