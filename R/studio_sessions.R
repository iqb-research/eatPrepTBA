studio_session_ids <- new.env(parent = emptyenv())

studio_supports_session_logout <- function(app_version) {
  if (!checkmate::test_string(app_version) ||
      !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+(?:[-+][0-9A-Za-z.+-]+)?\\z", app_version, perl = TRUE)) {
    return(FALSE)
  }

  version <- numeric_version(sub("[-+].*$", "", app_version), strict = FALSE)
  isTRUE(version > "21.0.0") ||
    (isTRUE(version == "21.0.0") && !grepl("^[0-9.]+-", app_version))
}

studio_access_token_session_id <- function(access_token) {
  jwt_pattern <- "^[A-Za-z0-9_-]+(?:\\.[A-Za-z0-9_-]+){2}\\z"
  if (!checkmate::test_string(access_token) || !grepl(jwt_pattern, access_token, perl = TRUE)) {
    return(NULL)
  }

  payload <- strsplit(access_token, ".", fixed = TRUE)[[1L]][[2L]]
  payload <- chartr("-_", "+/", payload)
  padding <- (4L - nchar(payload) %% 4L) %% 4L
  payload <- paste0(payload, strrep("=", padding))
  claims <- tryCatch(
    jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(payload)), simplifyVector = FALSE),
    error = function(cnd) NULL,
    warning = function(cnd) NULL
  )

  # The decoded claim is only a session hint. Studio still authenticates the JWT.
  session_id <- if (is.list(claims)) claims[["sid"]]
  uuid_pattern <- "^[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}\\z"
  if (checkmate::test_string(session_id) && grepl(uuid_pattern, session_id, perl = TRUE)) {
    return(session_id)
  }
  NULL
}
