#' End an IQB Studio Lite session
#'
#' @param login A [LoginStudio-class] object returned by [login_studio()].
#' @return Invisibly returns `TRUE` after Studio confirms the logout.
#' @details
#' Requires Studio Lite 21.0.0 or later and a valid access token for a known
#' session. All objects using that Studio session lose access when it ends.
#' The refresh token is discarded at login. If Studio rejects an expired access
#' token, log in again and pass the new login object to `logout_studio()`.
#' The session ID is kept in memory so Studio can resume the session on login.
#' @seealso [login_studio()]
#' @export
logout_studio <- function(login) {
  checkmate::assert_class(login, "LoginStudio")
  session_key <- attr(login, "studio_session_key", exact = TRUE)
  unsupported <- function() {
    cli::cli_abort(
      "Logout requires a session from {.fun login_studio} on Studio Lite 21.0.0 or later.",
      class = "eatPrepTBA_studio_logout_unsupported"
    )
  }

  # Older versions may end every session of the account with this request.
  if (is.null(session_key) || !studio_supports_session_logout(login@app_version)) {
    unsupported()
  }

  request <- login@base_req(method = "POST", endpoint = "logout")
  authorization <- httr2::req_get_headers(request, redacted = "reveal")[["Authorization"]]
  if (!checkmate::test_string(authorization) || !startsWith(authorization, "Bearer ")) {
    unsupported()
  }
  session_id <- studio_access_token_session_id(sub("^Bearer ", "", authorization))
  if (is.null(session_id)) {
    unsupported()
  }

  response <- tryCatch(
    request %>%
      httr2::req_options(followlocation = FALSE) %>%
      httr2::req_perform(),
    httr2_http_401 = function(cnd) {
      cli::cli_abort(
        c(
          "Studio rejected the access token (HTTP 401). Logout could not be confirmed.",
          "i" = "Log in again and call {.fun logout_studio} with the new login object."
        ),
        class = "eatPrepTBA_studio_logout_unauthorized",
        status = 401L
      )
    }
  )
  status <- httr2::resp_status(response)
  if (status < 200L || status >= 300L) {
    cli::cli_abort(
      "Studio did not confirm the logout (HTTP {status}).",
      class = "eatPrepTBA_studio_logout_failed",
      status = status
    )
  }

  if (identical(studio_session_ids[[session_key]], session_id)) {
    rm(list = session_key, envir = studio_session_ids)
  }

  cli::cli_alert_success("IQB Studio logout was successful.")
  invisible(TRUE)
}
