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

  finish <- function(comm, reason, close = TRUE) {
    if (!identical(active, comm)) {
      return(invisible(FALSE))
    }
    active <<- NULL
    ended <<- reason
    if (close) {
      tryCatch(comm$close(), xeusr_comm_closed = function(error) NULL)
    }
    jdv::jdv_disconnect()
    invisible(TRUE)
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
    jdv::jdv_disconnect()

    jdv::jdv_register(x, title = title, mode = "paged")
    comm <- hera::comm_new(target, description = "jdv viewer")
    active <<- comm
    answered <<- FALSE
    ended <<- NULL
    opened <- FALSE
    on.exit(if (!opened) finish(comm, "open_failed"))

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

  list(view = view, status = status)
})

# Show a data frame or an Arrow stream in the jdv JupyterLab viewer
jdv_jupyter_view <- jdv_jupyter$view

# The state of the current viewer: "none", "waiting", "open", or how the last
# one ended
jdv_jupyter_status <- jdv_jupyter$status

View <- function(x, title = deparse1(substitute(x))) {
  jdv_jupyter_view(x, title)
}
