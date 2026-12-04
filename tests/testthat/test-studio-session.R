studio_session_token <- function(sid, issued_at = 1L) {
  claims <- jsonlite::toJSON(
    list(sub = 99L, sid = sid, rid = 1L, iat = issued_at, exp = 2147483647L),
    auto_unbox = TRUE, null = "null"
  )
  payload <- gsub("\\s", "", jsonlite::base64_enc(charToRaw(claims)))
  payload <- sub("=+$", "", chartr("+/", "-_", payload))
  paste("eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9", payload, "c2ln", sep = ".")
}

mock_studio_sessions <- function(.env = parent.frame()) {
  state <- new.env(parent = emptyenv())
  state$username <- "first-user"
  state$password <- "mock-password-never-retained"
  state$refresh_token <- "mock-refresh-token-never-retained"
  state$access_token <- studio_session_token("94080050-56cf-4ba3-a538-f7a2841eebb4")
  state$login_status <- 200L
  state$logout_status <- 201L
  state$requests <- list()

  testthat::local_mocked_bindings(
    get_credentials = function(...) list(name = state$username, password = state$password),
    .package = "eatPrepTBA", .env = .env
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      state$requests[[length(state$requests) + 1L]] <- req
      endpoint <- sub("^.*/api/", "", req$url)
      status <- switch(endpoint, login = state$login_status, logout = state$logout_status, 200L)
      body <- switch(
        endpoint,
        login = list(accessToken = state$access_token, refreshToken = state$refresh_token),
        `auth-data` = list(userId = 99L, userName = state$username,
                           userLongName = "Studio Test User", workspaces = list()),
        logout = list(),
        stop("Unexpected Studio request")
      )
      headers <- list(`content-type` = "application/json")
      if (status >= 300L && status < 400L) {
        headers$location <- paste0("https://studio-session-redirect.example/api/", endpoint)
      }
      response <- httr2::response(
        status_code = status,
        url = req$url,
        headers = headers,
        body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      )
      httr2::resp_check_status(response)
      response
    },
    .package = "httr2", .env = .env
  )
  state
}

studio_session_requests <- function(state, endpoint) {
  Filter(function(req) endsWith(req$url, paste0("/api/", endpoint)), state$requests)
}

studio_session_login_ids <- function(state) {
  lapply(studio_session_requests(state, "login"), function(req) req$body$data$sessionId)
}

test_that("Studio returns the session ID only to the same instance and account", {
  state <- mock_studio_sessions()
  sid <- "94080050-56cf-4ba3-a538-f7a2841eebb4"
  url <- "https://studio-session-reuse.example"
  login_studio(url, app_version = "23.0.1")
  login_studio(paste0(url, "/"), app_version = "23.0.1")
  login_studio(paste0(url, "/other-instance"), app_version = "23.0.1")
  login_studio(paste0(url, "/other-instance%2F"), app_version = "23.0.1")
  login_studio("https://studio-session-other-host.example", app_version = "23.0.1")

  state$username <- "second-user"
  login_studio(url, app_version = "23.0.1")
  state$username <- "first-user"
  login_studio(url, app_version = "23.0.1")

  expect_identical(studio_session_login_ids(state), list(NULL, sid, NULL, NULL, NULL, NULL, sid))
})

test_that("Studio login does not follow a redirect with a cached session ID", {
  state <- mock_studio_sessions()
  sid <- "94080050-56cf-4ba3-a538-f7a2841eebb4"
  url <- "https://studio-session-login-redirect.example"
  login_studio(url, app_version = "23.0.1")
  state$login_status <- 307L

  expect_error(login_studio(url, app_version = "23.0.1"),
               class = "eatPrepTBA_studio_session_redirect")
  requests <- studio_session_requests(state, "login")
  expect_length(requests, 2L)
  expect_false(requests[[2L]]$options$followlocation)
  expect_identical(studio_session_login_ids(state), list(NULL, sid))
})

test_that("Studio logout uses the access token and removes the matching cached session", {
  state <- mock_studio_sessions()
  sid <- "94080050-56cf-4ba3-a538-f7a2841eebb4"
  url <- "https://studio-session-logout.example"
  version <- "21.0.0"
  login_studio(url, app_version = version)
  state$access_token <- studio_session_token(sid, issued_at = 2L)
  login <- login_studio(url, app_version = version)

  expect_message(
    result <- withVisible(logout_studio(login)),
    "IQB Studio logout was successful.", fixed = TRUE
  )
  expect_identical(result, list(value = TRUE, visible = FALSE))
  requests <- studio_session_requests(state, "logout")
  expect_length(requests, 1L)
  request <- requests[[1]]
  expect_identical(request$method, "POST")
  expect_identical(request$url, paste0(url, "/api/logout"))
  headers <- httr2::req_get_headers(request, redacted = "reveal")
  expect_equal(headers[["Authorization"]], paste("Bearer", state$access_token))
  expect_identical(request$headers[["app-version"]], version)
  expect_null(request$body)

  login_studio(url, app_version = version)
  expect_identical(studio_session_login_ids(state), list(NULL, sid, NULL))
  serialized_login <- serialize(login, NULL)
  expect_length(grepRaw(state$password, serialized_login, fixed = TRUE), 0L)
  expect_length(grepRaw(state$refresh_token, serialized_login, fixed = TRUE), 0L)
})

test_that("Studio keeps the replacement session when an older login is logged out", {
  state <- mock_studio_sessions()
  sid <- "94080050-56cf-4ba3-a538-f7a2841eebb4"
  replacement_sid <- "90f32b6f-4ccc-4e31-b449-a4b558edcddb"
  url <- "https://studio-session-replacement.example"
  version <- "23.0.0-beta.1"
  previous_token <- state$access_token
  previous_login <- login_studio(url, app_version = version)

  state$access_token <- studio_session_token(replacement_sid)
  login_studio(url, app_version = version)
  logout_studio(previous_login)
  login_studio(url, app_version = version)

  request <- studio_session_requests(state, "logout")[[1]]
  headers <- httr2::req_get_headers(request, redacted = "reveal")
  expect_equal(headers[["Authorization"]], paste("Bearer", previous_token))
  expect_identical(studio_session_login_ids(state), list(NULL, sid, replacement_sid))
})

test_that("rejected Studio logout keeps the session available for another login", {
  state <- mock_studio_sessions()
  sid <- "94080050-56cf-4ba3-a538-f7a2841eebb4"
  url <- "https://studio-session-rejected.example"
  version <- "23.0.1"
  login <- login_studio(url, app_version = version)

  state$logout_status <- 401L
  error <- expect_error(logout_studio(login), class = "eatPrepTBA_studio_logout_unauthorized")
  expect_false(grepl(state$access_token, conditionMessage(error), fixed = TRUE))
  expect_length(studio_session_requests(state, "logout"), 1L)
  expect_length(studio_session_requests(state, "login"), 1L)

  state$logout_status <- 503L
  expect_error(logout_studio(login), class = "httr2_http_503")
  expect_length(studio_session_requests(state, "logout"), 2L)
  expect_length(studio_session_requests(state, "login"), 1L)

  state$logout_status <- 302L
  expect_error(logout_studio(login))
  requests <- studio_session_requests(state, "logout")
  expect_length(requests, 3L)
  expect_false(requests[[3]]$options$followlocation)

  login_studio(url, app_version = version)
  expect_identical(studio_session_login_ids(state), list(NULL, sid))
})

test_that("Studio rejects logout locally when the endpoint may affect other sessions", {
  state <- mock_studio_sessions()
  url <- "https://studio-session-unsupported.example"
  expect_error(
    logout_studio(fake_studio_login(app_version = "23.0.1")),
    class = "eatPrepTBA_studio_logout_unsupported"
  )
  for (version in c("16.0.0", "21.0.0-beta.1")) {
    legacy <- login_studio(url, app_version = version)
    expect_error(logout_studio(legacy), class = "eatPrepTBA_studio_logout_unsupported")
  }

  for (token in c("not-a-jwt", studio_session_token(NULL), studio_session_token("invalid-sid"))) {
    state$access_token <- token
    login <- login_studio(url, app_version = "23.0.1")
    expect_error(logout_studio(login), class = "eatPrepTBA_studio_logout_unsupported")
  }

  state$access_token <- studio_session_token("94080050-56cf-4ba3-a538-f7a2841eebb4")
  login <- login_studio(url, app_version = "23.0.1")
  login@base_req <- generate_base_req("studio", url,
                                      paste("Bearer", studio_session_token(NULL)), "23.0.1")
  expect_error(logout_studio(login), class = "eatPrepTBA_studio_logout_unsupported")

  expect_identical(studio_session_login_ids(state), rep(list(NULL), 6L))
  expect_length(studio_session_requests(state, "logout"), 0L)
})
