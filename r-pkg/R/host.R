# Host view kinds
#
# A host declares the view kinds it displays before a session starts, together
# with the address the producer connects to or when an embedding host starts
# its session. The declaration holds for that session only.

# Every host that the R producer works with displays grids and trees.
.jdv_required_view_kinds <- c("grid", "tree")

# The view kinds this producer can send.
.jdv_implemented_view_kinds <- function() {
  c("grid", "tree", "object")
}

# The displays a host can ask for in a session that accepts object views.
.jdv_object_displays <- c("auto", "tree", "object")

# Validate the `host` argument of jdv_connect() or jdv_session_start(). Returns
# the declared view kinds, or NULL when the host declares none.
.jdv_host_argument <- function(host) {
  if (is.null(host)) {
    return(NULL)
  }
  host_names <- names(host)
  if (
    !is.list(host) ||
      is.object(host) ||
      (length(host) &&
        (is.null(host_names) ||
          anyNA(host_names) ||
          !all(nzchar(host_names)) ||
          anyDuplicated(host_names)))
  ) {
    jdv_abort(
      "invalid_argument",
      "'host' must be NULL or a list with unique member names."
    )
  }
  kinds <- host[["view_kinds", exact = TRUE]]
  if (is.null(kinds)) {
    return(NULL)
  }
  if (!is.character(kinds) || anyNA(kinds) || !all(nzchar(kinds))) {
    jdv_abort(
      "invalid_argument",
      "'host$view_kinds' must be a character vector of non-empty strings."
    )
  }
  kinds <- unique(kinds)
  if (!all(.jdv_required_view_kinds %in% kinds)) {
    jdv_abort(
      "invalid_argument",
      "'host$view_kinds' must include \"grid\" and \"tree\"."
    )
  }
  kinds
}

# The view kinds declared in the discovery file record that `address` came
# from. A TCP port can later be taken by another host, so a declaration next to
# a TCP address is ignored entirely. A missing or malformed declaration
# declares nothing; a well-formed one without grid and tree is an error.
.jdv_discovery_view_kinds <- function(discovery, address) {
  if (startsWith(address, "tcp://")) {
    return(NULL)
  }
  host <- discovery[["host", exact = TRUE]]
  if (!inherits(host, "jdv_json_object")) {
    return(NULL)
  }
  kinds <- host[["view_kinds", exact = TRUE]]
  if (
    !is.list(kinds) ||
      inherits(kinds, "jdv_json_object") ||
      !all(vapply(
        kinds,
        function(kind) {
          is.character(kind) &&
            length(kind) == 1L &&
            !is.na(kind) &&
            nzchar(kind)
        },
        logical(1L)
      ))
  ) {
    return(NULL)
  }
  kinds <- unique(as.character(unlist(kinds)))
  if (!all(.jdv_required_view_kinds %in% kinds)) {
    jdv_abort(
      "connect_failed",
      paste0(
        "The viewer discovery file declares view kinds without ",
        "\"grid\" and \"tree\"."
      )
    )
  }
  kinds
}

# The kinds a session may send: those the host declared and this producer
# implements, in the producer's order. NULL when the host declared none.
.jdv_accepted_view_kinds <- function(declared) {
  if (is.null(declared)) {
    return(NULL)
  }
  kinds <- .jdv_implemented_view_kinds()
  kinds[kinds %in% declared]
}

# The view kinds the current session accepts, or NULL when no session is
# active or its host declared none. A transport that is disconnected but not
# yet cleaned up still owns the session, but accepts nothing.
.jdv_session_view_kinds <- function() {
  owner <- .jdv_session_owner()
  if (identical(owner, "none")) {
    return(NULL)
  }
  if (identical(owner, "transport")) {
    status <- .jdv_transport_status()
    if (
      is.null(status) ||
        !isTRUE(status$connected) ||
        isTRUE(status$pending_cleanup)
    ) {
      return(NULL)
    }
  }
  .jdv_state$session_view_kinds
}

.jdv_session_clear_view_kinds <- function() {
  .jdv_state$session_view_kinds <- NULL
  .jdv_state$session_declared_view_kinds <- NULL
  invisible(NULL)
}

# Whether two declarations are the same: both absent, or the same set of kinds.
.jdv_same_view_kinds <- function(a, b) {
  if (is.null(a) || is.null(b)) {
    return(is.null(a) && is.null(b))
  }
  setequal(a, b)
}

#' Start an embedded session
#'
#' An embedding host that drives [jdv_rpc()] itself can start its session
#' explicitly, before it registers any view, to declare what it displays. The
#' call queues `hello` once; later [jdv_register()] calls use the session, and
#' [jdv_notifications()] returns its messages. Without this call, the session
#' starts with the first [jdv_register()] and declares nothing.
#'
#' @param host Optional declaration of what the host accepts, a named list. Its
#'   `view_kinds` member is a character vector of the view kinds the host
#'   displays, such as `c("grid", "tree", "object")`; it must include `"grid"`
#'   and `"tree"`, and unknown kinds and members are ignored. See the Host view
#'   kinds part of [jdv_spec].
#' @return
#' The state of the session, as returned by [jdv_connection()], invisibly.
#' @details
#' The declaration holds for the session the call starts. It cannot be changed
#' while that session is active: calling [jdv_session_start()] again with the
#' same declaration changes nothing, and with another one is an error. The
#' declaration ends with the session, when [jdv_disconnect()] ends it or a
#' notification overflow does. It is an error to call [jdv_session_start()]
#' while the built-in viewer connection owns the session.
#' @examples
#' jdv_session_start(host = list(view_kinds = c("grid", "tree")))
#' jdv_notifications()
#' jdv_disconnect()
#' @export
jdv_session_start <- function(host = NULL) {
  .jdv_assert_active()
  view_kinds <- .jdv_host_argument(host)
  .jdv_transport_housekeeping()
  .jdv_assert_active()
  owner <- .jdv_session_owner()
  if (identical(owner, "transport")) {
    jdv_abort(
      "in_use",
      paste0(
        "The viewer connection owns the session; ",
        "call jdv_disconnect() before starting an embedded session."
      )
    )
  }
  if (identical(owner, "embedded")) {
    if (
      !.jdv_same_view_kinds(view_kinds, .jdv_state$session_declared_view_kinds)
    ) {
      jdv_abort(
        "in_use",
        paste0(
          "An embedded session with other host view kinds is active; ",
          "call jdv_disconnect() before declaring different ones."
        )
      )
    }
    return(invisible(.jdv_connection_state()))
  }
  .jdv_session_ensure(view_kinds)
  invisible(.jdv_connection_state())
}
