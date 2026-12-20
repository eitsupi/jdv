local({
  initial_session <- save_notification_session()
  on.exit(restore_notification_session(initial_session), add = TRUE)

  discovery_record <- function(json, address = "unix:///tmp/jdv-host") {
    .jdv_json_parse(
      sprintf('{"socketPath":"%s",%s}', address, json),
      limit = 65536
    )
  }

  test_that("a host argument declares view kinds that include grid and tree", {
    expect_null(.jdv_host_argument(NULL))
    expect_null(.jdv_host_argument(list()))
    expect_null(.jdv_host_argument(list(other = 1)))
    expect_identical(
      .jdv_host_argument(list(view_kinds = c("tree", "grid", "grid"))),
      c("tree", "grid")
    )
    # Unknown kinds and members are kept or ignored, not rejected.
    expect_identical(
      .jdv_host_argument(list(
        view_kinds = c("grid", "tree", "future"),
        later = TRUE
      )),
      c("grid", "tree", "future")
    )
    # A partial member name does not count as `view_kinds`.
    expect_null(.jdv_host_argument(list(view = c("grid", "tree"))))
    for (host in list(
      "grid",
      list(c("grid", "tree")),
      list(view_kinds = 1),
      list(view_kinds = c("grid", NA)),
      list(view_kinds = c("grid", "")),
      list(view_kinds = c("grid", "tree"), view_kinds = "object"),
      structure(list(view_kinds = c("grid", "tree")), class = "host")
    )) {
      expect_error(
        .jdv_host_argument(host),
        class = "jdv_error_invalid_argument"
      )
    }
    expect_error(
      .jdv_host_argument(list(view_kinds = c("grid", "object"))),
      "must include",
      class = "jdv_error_invalid_argument"
    )
  })

  test_that("the discovery file declares view kinds next to its address", {
    expect_identical(
      .jdv_discovery_view_kinds(
        discovery_record('"host":{"view_kinds":["grid","tree","object"]}'),
        "unix:///tmp/jdv-host"
      ),
      c("grid", "tree", "object")
    )
    # Missing or malformed declarations declare nothing.
    for (json in c(
      '"other":1',
      '"host":null',
      '"host":["grid","tree"]',
      '"host":{}',
      '"host":{"view_kinds":"grid"}',
      '"host":{"view_kinds":{"grid":true}}',
      '"host":{"view_kinds":["grid",1]}',
      '"host":{"view_kinds":["grid",""]}'
    )) {
      expect_null(
        .jdv_discovery_view_kinds(discovery_record(json), "unix:///tmp/x"),
        label = json
      )
    }
    # A well-formed declaration without grid and tree is incompatible.
    for (json in c(
      '"host":{"view_kinds":[]}',
      '"host":{"view_kinds":["grid","object"]}'
    )) {
      expect_error(
        .jdv_discovery_view_kinds(discovery_record(json), "unix:///tmp/x"),
        class = "jdv_error_connect_failed"
      )
    }
    # Next to a TCP address the whole declaration is ignored, even an
    # incompatible one.
    for (json in c(
      '"host":{"view_kinds":["grid","tree","object"]}',
      '"host":{"view_kinds":["grid"]}'
    )) {
      expect_null(.jdv_discovery_view_kinds(
        discovery_record(json, "tcp://127.0.0.1:43123"),
        "tcp://127.0.0.1:43123"
      ))
    }
  })

  test_that("only the discovery file carries a declaration with its address", {
    old_options <- options(jdv.address = NULL, jdv.discovery_path = NULL)
    old_env <- Sys.getenv("JDV_ADDRESS", unset = NA_character_)
    on.exit(
      {
        options(old_options)
        if (is.na(old_env)) {
          Sys.unsetenv("JDV_ADDRESS")
        } else {
          Sys.setenv(JDV_ADDRESS = old_env)
        }
      },
      add = TRUE
    )
    Sys.unsetenv("JDV_ADDRESS")
    discovery_file <- tempfile("jdv-discovery-", fileext = ".json")
    on.exit(unlink(discovery_file), add = TRUE)
    writeLines(
      paste0(
        '{"socketPath":"unix:///tmp/jdv-host",',
        '"host":{"view_kinds":["grid","tree","object"]}}'
      ),
      discovery_file
    )
    options(jdv.discovery_path = discovery_file)
    expect_identical(
      .jdv_resolve_endpoint(),
      list(
        address = "unix:///tmp/jdv-host",
        view_kinds = c("grid", "tree", "object")
      )
    )
    Sys.setenv(JDV_ADDRESS = "unix:///tmp/jdv-env")
    expect_identical(
      .jdv_resolve_endpoint(),
      list(address = "unix:///tmp/jdv-env", view_kinds = NULL)
    )
    options(jdv.address = "unix:///tmp/jdv-option")
    expect_identical(
      .jdv_resolve_endpoint(),
      list(address = "unix:///tmp/jdv-option", view_kinds = NULL)
    )
  })

  test_that("a session accepts the declared kinds that the producer sends", {
    expect_null(.jdv_accepted_view_kinds(NULL))
    expect_identical(
      .jdv_accepted_view_kinds(c("tree", "future", "grid")),
      c("grid", "tree")
    )
  })

  test_that("jdv_session_start() starts an embedded session once", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    expect_null(.jdv_session_view_kinds())
    state <- jdv_session_start(
      host = list(view_kinds = c("grid", "tree", "object"))
    )
    expect_identical(state$owner, "embedded")
    expect_identical(.jdv_session_view_kinds(), c("grid", "tree", "object"))
    session <- state$session

    # The same declaration changes nothing; another one is an error.
    expect_identical(
      jdv_session_start(host = list(view_kinds = c("grid", "tree", "object"))),
      state
    )
    expect_error(
      jdv_session_start(),
      "jdv_disconnect\\(\\)",
      class = "jdv_error_in_use"
    )
    expect_error(
      jdv_session_start(host = list(view_kinds = c("grid", "tree"))),
      class = "jdv_error_in_use"
    )

    # Registration uses the session and its single hello.
    jdv_register(mtcars)
    messages <- lapply(jdv_notifications(), .jdv_json_parse, limit = 1e6)
    methods <- vapply(messages, function(message) message$method, "")
    expect_identical(methods, c("hello", "view/open"))
    expect_identical(messages[[1L]]$params$session, session)
    expect_identical(jdv_connection()$session, session)

    # The declaration ends with the session.
    jdv_disconnect()
    expect_null(.jdv_session_view_kinds())
    jdv_register(mtcars)
    expect_null(.jdv_session_view_kinds())
    expect_false(identical(jdv_connection()$session, session))
  })

  test_that("jdv_session_start() without a declaration accepts no new kind", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    jdv_session_start()
    expect_null(.jdv_session_view_kinds())
    expect_length(jdv_notifications(), 1L)
    expect_identical(jdv_session_start()$owner, "embedded")
  })

  test_that("an invalid declaration starts no session", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    expect_error(
      jdv_session_start(host = list(view_kinds = "object")),
      class = "jdv_error_invalid_argument"
    )
    expect_identical(jdv_connection()$owner, "none")
    expect_identical(jdv_notifications(), character())
  })

  test_that("a failed session start leaves no session or declaration", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    kinds <- list(view_kinds = c("grid", "tree", "object"))
    old <- options(jdv.transport.queue_messages = 0)
    expect_error(jdv_session_start(host = kinds))
    options(old)
    expect_identical(.jdv_session_owner(), "none")
    expect_null(.jdv_session_view_kinds())
    expect_null(.jdv_state$session_declared_view_kinds)
    expect_identical(jdv_notifications(), character())
    jdv_session_start(host = kinds)
    messages <- jdv_notifications()
    expect_length(messages, 1L)
    expect_identical(.jdv_json_parse(messages, limit = 1e6)$method, "hello")
  })

  test_that("declarations compare as sets of kinds", {
    jdv_disconnect()
    on.exit(jdv_disconnect(), add = TRUE)
    jdv_session_start(host = list(view_kinds = c("grid", "tree", "object")))
    # The declaration keeps kinds this layer does not send yet.
    expect_identical(
      .jdv_state$session_declared_view_kinds,
      c("grid", "tree", "object")
    )
    expect_identical(
      jdv_session_start(
        host = list(view_kinds = c("object", "tree", "grid", "tree"))
      )$owner,
      "embedded"
    )
    expect_true(.jdv_same_view_kinds(NULL, NULL))
    expect_false(.jdv_same_view_kinds(NULL, c("grid", "tree")))
    expect_false(.jdv_same_view_kinds(
      c("grid", "tree"),
      c("grid", "tree", "x")
    ))
  })

  test_that("a transport waiting for cleanup accepts no view kind", {
    state <- .jdv_state
    saved <- mget(
      c("transport", "session_view_kinds", "session_declared_view_kinds"),
      envir = state
    )
    on.exit(list2env(saved, envir = state), add = TRUE)
    state$transport <- TRUE
    state$session_view_kinds <- c("grid", "tree")
    local_mocked_bindings(
      .jdv_transport_status = function() {
        list(connected = TRUE, pending_cleanup = FALSE)
      }
    )
    expect_identical(.jdv_session_view_kinds(), c("grid", "tree"))
    local_mocked_bindings(
      .jdv_transport_status = function() {
        list(connected = FALSE, pending_cleanup = TRUE)
      }
    )
    expect_null(.jdv_session_view_kinds())
    local_mocked_bindings(.jdv_transport_status = function() NULL)
    expect_null(.jdv_session_view_kinds())
  })

  test_that("the discovery file names its address exactly once", {
    old_options <- options(jdv.address = NULL, jdv.discovery_path = NULL)
    old_env <- Sys.getenv("JDV_ADDRESS", unset = NA_character_)
    on.exit(
      {
        options(old_options)
        if (!is.na(old_env)) Sys.setenv(JDV_ADDRESS = old_env)
      },
      add = TRUE
    )
    Sys.unsetenv("JDV_ADDRESS")
    discovery_file <- tempfile("jdv-discovery-", fileext = ".json")
    on.exit(unlink(discovery_file), add = TRUE)
    options(jdv.discovery_path = discovery_file)
    host <- '"host":{"view_kinds":["grid","tree","object"]}'
    for (json in c(
      paste0('{"socketPathOld":"unix:///tmp/a",', host, "}"),
      paste0(
        '{"socketPath":"unix:///tmp/a","socketPath":"unix:///tmp/b",',
        host,
        "}"
      ),
      '["unix:///tmp/a"]'
    )) {
      writeLines(json, discovery_file)
      expect_error(
        .jdv_resolve_endpoint(),
        class = "jdv_error_connect_failed",
        label = json
      )
    }
    # The parser rejects repeated members, so a repeated host is no
    # declaration next to a valid address either.
    writeLines(
      paste0('{"socketPath":"unix:///tmp/a",', host, ",", host, "}"),
      discovery_file
    )
    expect_error(.jdv_resolve_endpoint(), class = "jdv_error_connect_failed")
  })

  test_that("jdv_connect() takes a declaration only with an explicit address", {
    expect_error(
      jdv_connect(host = list(view_kinds = c("grid", "tree"))),
      "explicit 'address'",
      class = "jdv_error_invalid_argument"
    )
    expect_error(
      jdv_connect("unix:///tmp/jdv-host", host = list(view_kinds = "grid")),
      class = "jdv_error_invalid_argument"
    )
    expect_identical(jdv_connection()$owner, "none")
  })
})
