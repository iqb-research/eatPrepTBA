snapshot_test_profile <- function(vocabulary = "https://example.org/vocabulary/") {
  list(groups = list(list(entries = list(
    list(id = "topic", label = list(list(lang = "de", value = "Thema")),
         type = "VOCABULARY", parameters = list(url = vocabulary, allowMultipleValues = TRUE)),
    list(id = "notes", type = "TEXT")
  ))))
}

snapshot_test_document <- function(label = "Formen", notation = "A") {
  list(hasTopConcept = list(list(
    id = "https://example.org/vocabulary/forms", prefLabel = list(de = label), notation = notation
  )))
}

snapshot_test_units <- function(profile = "https://example.org/profile.json") {
  out <- tibble::tibble(ws_id = 1L, unit_id = 1L)
  attr(out, "ws_settings") <- tibble::tibble(
    ws_id = c(1L, 2L), item_md_profile = c(profile, "https://unused.example/profile"),
    unit_md_profile = c(profile, "https://unused.example/profile")
  )
  out
}

test_that("profile definitions retain identities and fields without concepts", {
  profile <- snapshot_test_profile()
  profile$groups[[1L]]$groups <- list(list(entries = list(
    list(id = "other", label = "Thema", type = "number")
  )))
  fields <- parse_metadata_fields(profile)
  expect_identical(fields$profile_entry_id, c("topic", "notes", "other"))
  expect_identical(fields$profile_name, c("Thema", "notes", "Thema"))
  expect_identical(fields$multiple, c(TRUE, FALSE, FALSE))
  expect_identical(fields$vocabulary_url, c("https://example.org/vocabulary", NA_character_, NA_character_))
  expect_identical(parse_metadata_fields(list(groups = list())), empty_metadata_fields())
  expect_error(parse_metadata_fields(list(unrelated = 1)), class = "metadata_invalid")
  profile$groups[[1L]]$entries[[2L]]$id <- "topic"
  expect_error(parse_metadata_fields(profile), "must be unique", class = "metadata_invalid")
})

test_that("vocabulary trees deduplicate shared concepts without concealing conflicts", {
  leaf <- list(id = "leaf", notation = list("A", "B"), prefLabel = list(de = "Formen"))
  tree <- list(hasTopConcept = list(
    list(id = "parent", prefLabel = list(en = "Parent"), narrower = list(leaf)),
    list(id = "leaf", prefLabel = list(de = "Formen"), notation = "C")
  ))
  result <- parse_metadata_vocabulary(tree)
  expect_identical(result$id, c("parent", "leaf"))
  expect_identical(result$label, c("Parent", "Formen"))
  expect_identical(result$notations[[2L]], c("A", "B", "C"))
  expect_identical(parse_metadata_vocabulary(list(hasTopConcept = list())), empty_metadata_vocabulary())
  tree$hasTopConcept[[2L]]$prefLabel$de <- "Andere Formen"
  expect_error(parse_metadata_vocabulary(tree), "Conflicting labels", class = "metadata_invalid")
  expect_error(parse_metadata_vocabulary(list()), class = "metadata_invalid")
  expect_error(parse_metadata_vocabulary(list(hasTopConcept = list(list(prefLabel = list(de = "No ID"))))),
               "needs an id", class = "metadata_invalid")
})

test_that("one complete snapshot downloads shared resources only once", {
  units <- snapshot_test_units()
  calls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    calls <<- c(calls, url)
    body <- if (endsWith(url, "profile.json")) snapshot_test_profile() else snapshot_test_document()
    httr2::response_json(body = body, url = url)
  })
  snapshot <- load_metadata_snapshot(units, strict = TRUE)
  expect_identical(calls, c("https://example.org/profile.json", "https://example.org/vocabulary/index.json"))
  expect_true(metadata_snapshot_compatible(snapshot, units))
  expect_identical(snapshot$version, 1L)
  expect_true(snapshot$complete)
  expect_false(snapshot$stale)
  expect_identical(snapshot$vocabularies[[1L]]$notations, list("A"))
  expect_identical(unserialize(serialize(snapshot, NULL)), snapshot)
})

test_that("snapshot fallback is atomic, explicit and leaves the previous snapshot unchanged", {
  units <- snapshot_test_units()
  unavailable <- FALSE
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    if (endsWith(url, "profile.json")) {
      profile <- snapshot_test_profile()
      if (unavailable) profile$groups[[1L]]$entries[[1L]]$label <- "Neues Feldlabel"
      return(httr2::response_json(body = profile, url = url))
    }
    if (unavailable) return(httr2::response(status_code = 503L, url = url))
    httr2::response_json(body = snapshot_test_document(), url = url)
  })
  previous <- load_metadata_snapshot(units, strict = TRUE)
  original <- serialize(previous, NULL)
  unavailable <- TRUE
  expect_warning(fallback <- load_metadata_snapshot(units, previous = previous, strict = TRUE),
                 "complete snapshot", class = "metadata_snapshot_stale")
  expected <- previous
  expected$stale <- TRUE
  expect_identical(fallback, expected)
  expect_identical(serialize(previous, NULL), original)
  expect_error(load_metadata_snapshot(units, strict = TRUE),
               "No complete compatible", class = "metadata_snapshot_unavailable")
  expect_warning(empty <- load_metadata_snapshot(units), class = "metadata_snapshot_unavailable")
  expect_null(empty)
})

test_that("new dependencies cannot be hidden behind an incompatible old snapshot", {
  units <- snapshot_test_units()
  profile <- snapshot_test_profile()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    if (endsWith(url, "profile.json")) return(httr2::response_json(body = profile, url = url))
    if (grepl("/new/", url, fixed = TRUE)) return(httr2::response(status_code = 503L, url = url))
    httr2::response_json(body = snapshot_test_document(), url = url)
  })
  previous <- load_metadata_snapshot(units, strict = TRUE)
  profile$groups[[1L]]$entries[[1L]]$parameters$url <- "https://example.org/new"
  expect_error(load_metadata_snapshot(units, previous = previous, strict = TRUE),
               class = "metadata_snapshot_unavailable")
  changed <- snapshot_test_units("https://example.org/another-profile.json")
  expect_false(metadata_snapshot_compatible(previous, changed))
  expect_false(metadata_snapshot_compatible(NULL, units))
  previous$complete <- FALSE
  expect_false(metadata_snapshot_compatible(previous, units))
})

test_that("malformed metadata is distinguished from unavailable resources", {
  units <- snapshot_test_units()
  httr2::local_mocked_responses(function(req) httr2::response(
    url = httr2::req_get_url(req),
    headers = list("Content-Type" = "application/json"), body = charToRaw("{broken")
  ))
  expect_error(load_metadata_snapshot(units, strict = TRUE), class = "metadata_snapshot_invalid")
  httr2::local_mocked_responses(function(req) httr2::response_json(body = list(unrelated = TRUE)))
  expect_error(load_metadata_snapshot(units, strict = TRUE), "groups or entries", class = "metadata_snapshot_invalid")
})

test_that("JSON profiles served as text/plain remain readable", {
  httr2::local_mocked_responses(function(req) httr2::response(
    headers = list("Content-Type" = "text/plain"),
    body = charToRaw('{"entries":[{"id":"title","type":"text"}]}')
  ))
  expect_identical(read_metadata_fields("https://raw.githubusercontent.com/example/profile.json")$profile_entry_id, "title")
})

test_that("inferred IQB resources and normalized URLs share the profile download context", {
  units <- snapshot_test_units()
  units$unit_profiles <- list(tibble::tibble(value_id = "https://w3id.org/iqb/v51/im/forms"))
  units$items_profiles <- units$unit_profiles
  calls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    calls <<- c(calls, url)
    body <- if (endsWith(url, "profile.json")) {
      snapshot_test_profile("https://w3id.org/iqb/v51/im/index.json")
    } else snapshot_test_document()
    httr2::response_json(body = body, url = url)
  })
  snapshot <- load_metadata_snapshot(units, strict = TRUE)
  expect_identical(calls, c("https://example.org/profile.json", "https://w3id.org/iqb/v51/im/index.json"))
  expect_true(metadata_snapshot_compatible(snapshot, units))
})

test_that("bounded retries support short outages and reject long Retry-After", {
  attempts <- 0L
  waits <- numeric()
  response <- httr2::response_json(body = list(ok = TRUE))
  testthat::local_mocked_bindings(
    req_perform1 = function(...) {
      attempts <<- attempts + 1L
      if (attempts == 1L) response else httr2::response_json(body = list(ok = TRUE))
    },
    sys_sleep = function(seconds, ...) {
      if (seconds > 0) waits <<- c(waits, seconds)
    }, .package = "httr2"
  )
  response <- httr2::response(status_code = 503L, headers = list("Retry-After" = "1"))
  expect_identical(read_metadata_json("https://example.org/test")$ok, TRUE)
  expect_identical(attempts, 2L)
  expect_identical(waits, 1)
  attempts <- 0L
  waits <- numeric()
  response <- httr2::response(status_code = 429L, headers = list("Retry-After" = "3600"))
  expect_error(read_metadata_json("https://example.org/test"), class = "metadata_unavailable")
  expect_identical(attempts, 1L)
  expect_length(waits, 0L)
  expect_equal(metadata_retry_after(httr2::response(headers = list(
    "Retry-After" = "Wed, 01 Jan 2020 00:00:01 GMT", "Date" = "Wed, 01 Jan 2020 00:00:00 GMT"
  ))), 1)
})

test_that("text-only and empty profiles do not require a vocabulary", {
  httr2::local_mocked_responses(function(req) httr2::response_json(body = list(
    entries = list(list(id = "title", label = "Titel", type = "text"))
  )))
  units <- snapshot_test_units()
  snapshot <- load_metadata_snapshot(units, strict = TRUE)
  expect_length(snapshot$vocabularies, 0L)
  expect_true(metadata_snapshot_compatible(snapshot, units))
  profile <- get_metadata_profile("https://example.org/profile.json")
  expect_identical(profile$profile_entry_id, "title")
  expect_true(is.na(profile$data[[1L]]$value_id))
})

test_that("new fields at an unchanged profile URL invalidate an old fallback", {
  units <- snapshot_test_units()
  units$unit_profiles <- list(tibble::tibble(
    profile_id = "https://example.org/profile.json", profile_entry_id = "new-field",
    profile_name = "Thema", value_id = "https://example.org/vocabulary/forms"
  ))
  previous <- new_metadata_snapshot(
    profiles = list("https://example.org/profile.json" = parse_metadata_fields(snapshot_test_profile())),
    vocabularies = list("https://example.org/vocabulary" = parse_metadata_vocabulary(snapshot_test_document()))
  )
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 503L))
  expect_true(metadata_snapshot_compatible(previous, units))
  expect_false(metadata_snapshot_compatible(previous, units, require_fields = TRUE))
  expect_error(load_metadata_snapshot(units, previous = previous, strict = TRUE),
               class = "metadata_snapshot_unavailable")
  units$unit_profiles[[1L]]$profile_entry_id <- NA_character_
  expect_true(metadata_snapshot_compatible(previous, units, require_fields = TRUE))
})

test_that("a configured publication URL takes precedence over an inferred IQB URL", {
  units <- snapshot_test_units()
  units$unit_profiles <- list(tibble::tibble(
    profile_id = "https://example.org/profile.json", profile_entry_id = "topic",
    profile_name = "Thema", value_id = "https://w3id.org/iqb/v51/im/forms"
  ))
  calls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    calls <<- c(calls, url)
    if (grepl("w3id", url, fixed = TRUE)) stop("Unexpected inferred lookup")
    body <- if (endsWith(url, "profile.json")) snapshot_test_profile() else {
      vocabulary <- snapshot_test_document()
      vocabulary$hasTopConcept[[1L]]$id <- "https://w3id.org/iqb/v51/im/forms"
      vocabulary
    }
    httr2::response_json(body = body)
  })
  snapshot <- load_metadata_snapshot(units, strict = TRUE)
  expect_identical(calls, c("https://example.org/profile.json", "https://example.org/vocabulary/index.json"))
  expect_true(metadata_snapshot_compatible(snapshot, units, require_fields = TRUE))
})

test_that("hidden and retired profiles cannot add failing snapshot dependencies", {
  units <- snapshot_test_units()
  units$unit_profiles <- list(tibble::tibble(
    profile_id = c("https://example.org/profile.json", "https://example.org/retired.json"),
    profile_entry_id = c("topic", "retired"), profile_name = c("Thema", "Retired"),
    profile_order = c(0L, -1L), profile_is_current = c(FALSE, TRUE),
    value_id = c("https://example.org/vocabulary/forms", "https://w3id.org/iqb/v999/retired/dead")
  ))
  calls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    calls <<- c(calls, url)
    if (grepl("retired", url, fixed = TRUE)) stop("Unexpected retired lookup")
    httr2::response_json(body = if (endsWith(url, "profile.json")) snapshot_test_profile() else snapshot_test_document())
  })
  snapshot <- load_metadata_snapshot(units, strict = TRUE)
  expect_length(calls, 2L)
  expect_true(metadata_snapshot_compatible(snapshot, units, require_fields = TRUE))
  # A visible stored old profile is still superseded by the configured profile.
  units$unit_profiles[[1L]]$profile_order <- 0L
  expect_true(metadata_snapshot_compatible(snapshot, units, require_fields = TRUE))
})

# Exercise actual curl transport as well as deterministic mocked response tests.
# The server binds only for this test and is always stopped by the parent.
with_metadata_http_server <- function(code) {
  testthat::skip_if_not_installed("callr")
  ready <- tempfile("metadata-http-ready-", fileext = ".rds")
  requests <- tempfile("metadata-http-requests-", fileext = ".rds")
  failing <- tempfile("metadata-http-fail-")
  server <- callr::r_bg(function(ready, requests, failing) {
    listener <- NULL
    for (port in sample(20000:60000, 50L)) {
      listener <- tryCatch(serverSocket(port), error = function(cnd) NULL)
      if (!is.null(listener)) break
    }
    if (is.null(listener)) stop("No free local test port")
    on.exit(close(listener), add = TRUE)
    saveRDS(port, ready)
    received <- character()
    resource_attempts <- 0L
    repeat {
      connection <- socketAccept(listener, blocking = TRUE, open = "r+b", timeout = 5)
      tryCatch({
        request <- readLines(connection, n = 1L, warn = FALSE)
        if (!length(request)) next
        path <- strsplit(request, " ", fixed = TRUE)[[1L]][2L]
        repeat {
          header <- readLines(connection, n = 1L, warn = FALSE)
          if (!length(header) || !nzchar(header)) break
        }
        received <- c(received, path)
        saveRDS(received, requests)
        status <- "200 OK"
        headers <- "Content-Type: application/json\r\n"
        body <- '{"ok":true}'
        if (path == "/redirect") {
          status <- "302 Found"
          headers <- "Location: /resource\r\n"
          body <- ""
        } else if (path == "/resource") {
          resource_attempts <- resource_attempts + 1L
          if (resource_attempts == 1L) {
            status <- "503 Service Unavailable"
            headers <- "Retry-After: 0\r\n"
          }
        } else if (path == "/slow") {
          Sys.sleep(0.5)
        } else if (path == "/profile.json") {
          body <- paste0('{"entries":[{"id":"topic","label":"Thema","type":"vocabulary",',
                         '"parameters":{"url":"http://127.0.0.1:', port, '/vocabulary"}}]}')
        } else if (path == "/vocabulary/index.json") {
          if (file.exists(failing)) {
            status <- "503 Service Unavailable"
            headers <- "Retry-After: 0\r\n"
          }
          body <- '{"hasTopConcept":[{"id":"concept","prefLabel":{"de":"Formen"},"notation":["A"]}]}'
        }
        response <- paste0("HTTP/1.1 ", status, "\r\n", headers,
                            "Content-Length: ", nchar(body, type = "bytes"),
                            "\r\nConnection: close\r\n\r\n", body)
        writeBin(charToRaw(response), connection)
      }, error = function(cnd) NULL, finally = close(connection))
    }
  }, args = list(ready, requests, failing), supervise = TRUE)
  on.exit({
    if (server$is_alive()) server$kill()
    unlink(c(ready, requests, failing))
  }, add = TRUE)
  deadline <- Sys.time() + 15
  while ((!file.exists(ready) || file.info(ready)$size == 0) && server$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.05)
  }
  if (!file.exists(ready) || file.info(ready)$size == 0) stop("Local metadata test server did not start")
  port <- readRDS(ready)
  code(list(url = paste0("http://127.0.0.1:", port), failing = failing,
            requests = function() readRDS(requests)))
}

test_that("HTTP redirects and transient responses use bounded real transport retries", {
  with_metadata_http_server(function(server) {
    expect_true(read_metadata_json(paste0(server$url, "/redirect"), timeout = 1)$ok)
    expect_identical(server$requests(), c("/redirect", "/resource", "/redirect", "/resource"))
    expect_error(read_metadata_json(paste0(server$url, "/slow"), timeout = 0.1),
                 class = "metadata_unavailable")
  })
})

test_that("a real HTTP failure leaves a complete prior snapshot intact", {
  with_metadata_http_server(function(server) {
    units <- snapshot_test_units(paste0(server$url, "/profile.json"))
    previous <- load_metadata_snapshot(units, strict = TRUE)
    original <- serialize(previous, NULL)
    file.create(server$failing)
    expect_warning(fallback <- load_metadata_snapshot(units, previous = previous, strict = TRUE),
                   class = "metadata_snapshot_stale")
    expect_true(fallback$stale)
    expect_identical(fallback$vocabularies, previous$vocabularies)
    expect_identical(serialize(previous, NULL), original)
    expect_error(load_metadata_snapshot(units, strict = TRUE), class = "metadata_snapshot_unavailable")
  })
})
