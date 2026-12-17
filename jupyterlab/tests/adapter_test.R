# Tests of the R adapter, R/jdv-jupyter.R, with hera's mock kernel playing the
# frontend. Run them with `pixi run test-adapter` from jupyterlab/.

adapter <- file.path("R", "jdv-jupyter.R")
stopifnot(file.exists(adapter))

# Runs `code` with a fresh copy of the adapter in `env`, and a mock kernel.
with_adapter <- function(name, code) {
  kernel <- hera::local_mock_kernel()
  env <- new.env()
  source(adapter, local = env)
  on.exit(
    {
      env$jdv_jupyter$close()
      jdv::jdv_disconnect()
    },
    add = TRUE
  )
  code(kernel, env)
  cat("ok -", name, "\n")
}

owner <- function() {
  jdv::jdv_connection()$owner
}

messages <- function(kernel, comm) {
  sent <- kernel$sent(comm)
  lapply(sent, function(message) {
    list(
      type = message$type,
      jdv = if (!is.null(message$data$jdv)) {
        jsonlite::fromJSON(message$data$jdv, simplifyVector = FALSE)
      },
      buffers = message$buffers
    )
  })
}

request <- function(kernel, comm, id, method, params) {
  kernel$frontend_send(
    comm,
    list(
      jdv = as.character(jsonlite::toJSON(
        list(id = id, method = method, params = params),
        auto_unbox = TRUE
      ))
    )
  )
  utils::tail(messages(kernel, comm), 1L)[[1L]]
}

with_adapter(
  "a view opens a comm, answers, and ends on close",
  function(kernel, env) {
    env$View(data.frame(value = 1:3), "values")
    comm <- kernel$comms("jdv.comm")[[1L]]
    sent <- messages(kernel, comm)
    stopifnot(
      identical(sent[[1L]]$type, "open"),
      identical(kernel$sent(comm)[[1L]]$data$version, 1L),
      identical(sent[[2L]]$jdv$method, "hello"),
      identical(sent[[2L]]$jdv$params$wake, FALSE),
      identical(sent[[3L]]$jdv$method, "view/open"),
      identical(env$jdv_jupyter_status(), "waiting")
    )
    view <- sent[[3L]]$jdv$params
    rows <- request(
      kernel,
      comm,
      "r1",
      "grid/rows",
      list(
        view = view$view,
        generation = view$generation,
        offset = 0L,
        limit = 2L
      )
    )
    stopifnot(
      identical(rows$jdv$id, "r1"),
      identical(rows$jdv$result$limit, 2L),
      identical(env$jdv_jupyter_status(), "open")
    )
    kernel$frontend_close(comm)
    stopifnot(
      identical(owner(), "none"),
      identical(env$jdv_jupyter_status(), "closed")
    )
  }
)

with_adapter(
  "an Arrow page is the single buffer of its message",
  function(kernel, env) {
    env$View(nanoarrow::as_nanoarrow_array_stream(data.frame(value = 1:3)), "s")
    comm <- kernel$comms("jdv.comm")[[1L]]
    view <- messages(kernel, comm)[[3L]]$jdv$params
    page <- request(
      kernel,
      comm,
      "n1",
      "stream/next",
      list(view = view$view, generation = view$generation, max_rows = 2L)
    )
    stopifnot(
      length(page$buffers) == 1L,
      length(page$buffers[[1L]]) == page$jdv$result$transfer$byte_length,
      identical(page$jdv$result$rows_fetched, 2L)
    )
  }
)

with_adapter("a session of another host is left alone", function(kernel, env) {
  other <- jdv::jdv_register(data.frame(other = 1:2))
  error <- tryCatch(env$View(data.frame(value = 1)), error = identity)
  stopifnot(
    inherits(error, "jdv_jupyter_in_use"),
    identical(owner(), "embedded"),
    length(kernel$comms("jdv.comm")) == 0L
  )
  # The other host's view still answers.
  response <- jdv::jdv_rpc(sprintf(
    '{"id":1,"method":"view/schema","params":{"view":"%s","generation":1}}',
    other$id
  ))
  stopifnot(is.null(jsonlite::fromJSON(response)$error))
})

with_adapter(
  "a failure to create the comm releases the session",
  function(kernel, env) {
    # A kernel without comms: hera::comm_new() fails after jdv_register().
    local({
      hera::local_mock_kernel(
        capabilities = setdiff(hera::xeusr_capabilities()$capability, "comm")
      )
      error <- tryCatch(env$View(data.frame(value = 1)), error = identity)
      stopifnot(inherits(error, "error"))
    })
    stopifnot(
      identical(owner(), "none"),
      identical(env$jdv_jupyter_status(), "none")
    )
  }
)

with_adapter(
  "an error closing the comm still releases the session",
  function(kernel, env) {
    env$View(data.frame(value = 1))
    comm <- kernel$comms("jdv.comm")[[1L]]
    comm$close <- function(...) {
      stop("the kernel is gone")
    }
    env$jdv_jupyter$close()
    stopifnot(
      identical(owner(), "none"),
      identical(env$jdv_jupyter_status(), "reloaded")
    )
  }
)

with_adapter("a new view replaces the previous one", function(kernel, env) {
  env$View(data.frame(value = 1), "first")
  env$View(data.frame(value = 2), "second")
  comms <- kernel$comms("jdv.comm")
  stopifnot(
    length(comms) == 2L,
    identical(utils::tail(kernel$sent(comms[[1L]]), 1L)[[1L]]$type, "close"),
    identical(env$jdv_jupyter_status(), "waiting"),
    identical(owner(), "embedded")
  )
})

with_adapter(
  "sourcing again closes the previous viewer",
  function(kernel, env) {
    env$View(data.frame(value = 1))
    comm <- kernel$comms("jdv.comm")[[1L]]
    source(adapter, local = env)
    stopifnot(
      identical(utils::tail(kernel$sent(comm), 1L)[[1L]]$type, "close"),
      identical(owner(), "none")
    )
    env$View(data.frame(value = 2))
    stopifnot(identical(env$jdv_jupyter_status(), "waiting"))
  }
)

with_adapter(
  "a later session of another host survives a replaced view",
  function(kernel, env) {
    env$View(data.frame(value = 1))
    # The adapter's session ends without it, and another host starts one.
    jdv::jdv_disconnect()
    other <- jdv::jdv_register(data.frame(other = 1:2))
    later <- jdv::jdv_connection()$session
    error <- tryCatch(env$View(data.frame(value = 2)), error = identity)
    stopifnot(
      inherits(error, "jdv_jupyter_in_use"),
      identical(jdv::jdv_connection()$session, later),
      identical(env$jdv_jupyter_status(), "replaced")
    )
    response <- jdv::jdv_rpc(sprintf(
      '{"id":1,"method":"view/schema","params":{"view":"%s","generation":1}}',
      other$id
    ))
    stopifnot(is.null(jsonlite::fromJSON(response)$error))
  }
)
