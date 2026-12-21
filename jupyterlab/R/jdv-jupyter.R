# A thin, explicit adapter between jdv and a JupyterLab frontend, through
# the xeus-r kernel's comms as hera exposes them.
#
# Source this file in an R notebook running on the xeus-r kernel:
#
#   source("jdv-jupyter.R")
#   View(mtcars)
#
# It defines jdv_jupyter_view(), jdv_jupyter_status() and View() in the
# environment it is sourced into. View() there masks utils::View() for
# unqualified calls only; utils::View() itself is left untouched.
#
# The comm binding (target "jdv.comm", binding version 1) carries jdv v1
# messages unchanged: every comm message has `data = {"jdv": "<one jdv v1 JSON
# message>"}`, and a binary response carries its body as the single buffer of
# the message. The binding adds no fields to jdv messages. See README.md.
#
# One view is open at a time. Opening a new one, closing the comm from either
# side, or failing to deliver a response ends the jdv session, so a stale view
# is never served again.
#
# The adapter only ends the jdv session it started itself. When another host
# owns jdv's session in this R process (jdv_view()'s viewer connection, or
# another embedding host), View() signals an error of class
# `jdv_jupyter_in_use` and leaves that session and its views alone.
#
# Sourcing this file again first closes the viewer of the previous copy and
# ends its session, then replaces the functions. Functions saved from the
# previous copy, such as `my_view <- View`, keep working on their own state
# but no longer share it with the new copy: call the new View() instead.

if (
  is.list(get0("jdv_jupyter", inherits = FALSE)) &&
    is.function(jdv_jupyter$close)
) {
  jdv_jupyter$close()
}

local({
  if (!requireNamespace("hera", quietly = TRUE)) {
    stop("The jdv JupyterLab adapter requires the hera package.", call. = FALSE)
  }
  if (!hera::xeusr_has_capability("comm")) {
    stop(
      "The jdv JupyterLab adapter requires a xeus-r kernel that provides comms.",
      call. = FALSE
    )
  }
})

jdv_jupyter <- local({
  target <- "jdv.comm"
  binding_version <- 1L

  # The comm of the current view, kept here so that it is not garbage
  # collected: a collected comm disappears without telling the frontend.
  active <- NULL
  # Whether the frontend has answered on the current comm, and how the last
  # comm ended. A comm that the frontend closes before sending anything most
  # likely reached a frontend without the jdv extension.
  answered <- FALSE
  ended <- NULL
  # The id of the jdv session this adapter started, from jdv_connection().
  session <- NULL

  # Ends the session of `comm`. The jdv session is released even when closing
  # the comm fails.
  finish <- function(comm, reason, close = TRUE) {
    if (!identical(active, comm)) {
      return(invisible(FALSE))
    }
    active <<- NULL
    ended <<- reason
    on.exit(release())
    if (close) {
      tryCatch(comm$close(), error = function(error) NULL)
    }
    invisible(TRUE)
  }

  # Ends the jdv session that this adapter started, if it is still the
  # current one. A later session, started by another host after this one
  # ended, is left alone.
  release <- function() {
    ours <- session
    session <<- NULL
    current <- jdv::jdv_connection()
    if (
      !is.null(ours) &&
        identical(current$owner, "embedded") &&
        identical(current$session, ours)
    ) {
      jdv::jdv_disconnect()
    }
    invisible(NULL)
  }

  send <- function(comm, header, body = NULL) {
    comm$send(
      data = list(jdv = enc2utf8(header)),
      buffers = if (is.null(body)) list() else list(body)
    )
  }

  # Sends the pending notifications. The hello of an embedded session asks for
  # wake notifications; a comm cannot deliver them while a cell runs, so the
  # binding turns them off.
  drain <- function(comm) {
    for (header in jdv::jdv_notifications()) {
      message <- jsonlite::fromJSON(header, simplifyVector = FALSE)
      if (identical(message$method, "hello")) {
        message$params$wake <- FALSE
        header <- as.character(jsonlite::toJSON(
          message,
          auto_unbox = TRUE,
          digits = NA,
          null = "null"
        ))
      }
      send(comm, header)
    }
  }

  # Answers one request. A failure to deliver ends the session rather than
  # retrying: a stream/next page has already been consumed, and sending it
  # twice, or skipping it, would show the wrong rows.
  answer <- function(comm, request) {
    if (!identical(active, comm)) {
      return(invisible(NULL))
    }
    answered <<- TRUE
    if (!is.character(request) || length(request) != 1L || is.na(request)) {
      return(finish(comm, "invalid_message"))
    }
    delivered <- tryCatch(
      {
        response <- jdv::jdv_rpc_response(request)
        drain(comm)
        if (!is.null(response)) {
          send(comm, response$header, response$body)
        }
        TRUE
      },
      error = function(error) FALSE
    )
    if (!delivered) {
      finish(comm, "delivery_failed")
    }
    invisible(NULL)
  }

  view <- function(x, title = deparse1(substitute(x))) {
    if (!is.null(active)) {
      finish(active, "replaced")
    }
    owner <- jdv::jdv_connection()$owner
    if (!identical(owner, "none")) {
      stop(errorCondition(
        paste0(
          "Another jdv host owns this R session (owner: ",
          owner,
          "). ",
          "Close its views, or call jdv::jdv_disconnect() to end it, ",
          "before using View() in JupyterLab."
        ),
        class = "jdv_jupyter_in_use",
        call = NULL
      ))
    }

    # From here on, the embedded session is this adapter's: release it if the
    # viewer can't be opened.
    opened <- FALSE
    comm <- NULL
    on.exit(
      if (!opened) {
        if (is.null(comm)) release() else finish(comm, "open_failed")
      }
    )
    jdv::jdv_register(x, title = title, mode = "paged")
    session <<- jdv::jdv_connection()$session
    comm <- hera::comm_new(target, description = "jdv viewer")
    active <<- comm
    answered <<- FALSE
    ended <<- NULL

    comm$on_close(function(message) {
      finish(
        comm,
        if (answered) "closed" else "closed_unanswered",
        close = FALSE
      )
    })
    comm$on_message(function(message) answer(comm, message$content$data$jdv))
    comm$open(data = list(version = binding_version))
    drain(comm)
    opened <- TRUE
    invisible(NULL)
  }

  status <- function() {
    if (!is.null(active)) {
      return(if (answered) "open" else "waiting")
    }
    if (identical(ended, "closed_unanswered")) {
      message(
        "The frontend closed the viewer without answering. Is the jdv ",
        "JupyterLab extension installed and enabled?"
      )
    }
    if (is.null(ended)) "none" else ended
  }

  close <- function() {
    if (!is.null(active)) {
      finish(active, "reloaded")
    }
    invisible(NULL)
  }

  list(view = view, status = status, close = close)
})

# Show a data frame or an Arrow stream in the jdv JupyterLab viewer
jdv_jupyter_view <- jdv_jupyter$view

# The state of the current viewer: "none", "waiting", "open", or how the last
# one ended
jdv_jupyter_status <- jdv_jupyter$status

View <- function(x, title = deparse1(substitute(x))) {
  jdv_jupyter_view(x, title)
}
