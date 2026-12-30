# The lock API is session-specific. Do not follow a redirect with a write
# request or mistake a login page for a successful update.
studio_setting_request <- function(login, method, endpoint, body = NULL) {
  req <- login@base_req(method = method, endpoint = endpoint)
  if (!is.null(body)) req <- httr2::req_body_json(req, body, auto_unbox = TRUE)
  resp <- httr2::req_perform(httr2::req_options(req, followlocation = FALSE))
  status <- httr2::resp_status(resp)
  expected <- if (method == "POST") 201L else 200L
  if (status != expected) {
    rlang::abort(paste("Unexpected Studio response, HTTP", status), status = status)
  }
  resp
}

studio_own_locks <- function(login) {
  resp <- studio_setting_request(login, "GET", "my-unit-locks")
  ids <- httr2::resp_body_json(resp)
  if (!is.list(ids) || !is.null(names(ids)) ||
      !all(vapply(ids, checkmate::test_integerish, logical(1), len = 1, lower = 1, any.missing = FALSE))) {
    rlang::abort("Expected an array of unit IDs from my-unit-locks.", status = 200L)
  }
  vapply(ids, as.numeric, numeric(1))
}

studio_change_settings <- function(workspace, ids, body) {
  login <- workspace@login
  ws_id <- workspace@ws_id
  # 23.0.1 is the last known release without a lock guard. A development
  # build can identify itself by the same version and return 423 instead.
  version <- numeric_version(login@app_version, strict = FALSE)
  legacy <- isTRUE(version <= "23.0.1")
  owned <- NULL
  results <- tibble::tibble(
    ws_id = ws_id, unit_id = ids, step = NA_character_, status = NA_integer_,
    result = "pending", message = "", matches = NA, release = "not_needed",
    release_status = NA_integer_
  )
  first_error <- NULL
  status_of <- function(error) if (is.null(error$status)) NA_integer_ else error$status
  uncertain <- function(status) {
    is.na(status) || status < 400L || status == 408L || (status >= 500L && status != 521L)
  }

  change_one <- function(i) {
    id <- ids[[i]]
    body$id <- id
    path <- c("workspaces", ws_id, "units", id)
    lock <- c(path, "lock")
    properties <- c(path, "properties")
    patch <- function() studio_setting_request(login, "PATCH", properties, body)

    release <- function() {
      tryCatch({
        response <- studio_setting_request(login, "DELETE", lock)
        results$release_status[i] <<- httr2::resp_status(response)
        results$release[i] <<- "released"
      }, error = function(e) {
        status <- status_of(e)
        results$release_status[i] <<- status
        results$release[i] <<- "failed"
        if (uncertain(status)) {
          held <- tryCatch(id %in% studio_own_locks(login), error = function(e) NA)
          if (is.na(held)) results$release[i] <<- "uncertain"
          if (isFALSE(held)) results$release[i] <<- "released"
        }
        advice <- if (results$release[i] == "released") {
          paste("Lost release response for unit", id, "but the lock is gone.", conditionMessage(e))
        } else {
          paste("Could not confirm lock release for unit", id, conditionMessage(e),
                "Check the session locks and use logout_studio() when safe.")
        }
        results$message[i] <<- trimws(paste(results$message[i], advice))
        if (is.null(first_error)) first_error <<- e
        if (results$result[i] == "pending") message(advice) # interrupted
      })
    }

    tryCatch({
      if (legacy) {
        results$step[i] <<- "patch"
        response <- tryCatch(patch(), httr2_http_423 = function(e) {
          # Only the Studio guard's rejection is proof the PATCH never ran.
          detail <- tryCatch(httr2::resp_body_json(e$resp)$custom, error = function(e) NULL)
          if (!is.list(detail) || !isTRUE(detail$unitId == id)) stop(e)
          legacy <<- FALSE
          if (!is.null(detail$userId) || isFALSE(detail$ownSession)) stop(e)
          NULL
        })
      }
      if (!legacy) {
        if (is.null(owned)) {
          results$step[i] <<- "locks"
          owned <<- studio_own_locks(login)
        }
        if (id %in% owned) {
          results$release[i] <<- "retained"
        } else {
          results$step[i] <<- "lock"
          response <- studio_setting_request(login, "POST", lock)
          grant <- tryCatch(httr2::resp_body_json(response), error = function(e) NULL)
          if (!is.list(grant) || !isTRUE(grant$unitId == id) || !isTRUE(grant$ownSession)) {
            rlang::abort("Studio did not confirm this session's lock.", status = 201L)
          }
          on.exit(release(), add = TRUE)
        }
        results$step[i] <<- "patch"
        response <- patch()
      }
      results$status[i] <<- httr2::resp_status(response)
      results$result[i] <<- "saved"
      response
    }, error = function(e) {
      if (is.null(first_error)) first_error <<- e
      status <- status_of(e)
      step <- results$step[i]
      results$status[i] <<- status
      results$message[i] <<- conditionMessage(e)
      results$result[i] <<- if (isTRUE(status == 423L)) "locked" else "failed"
      # A missing response does not imply a failed mutation. Inspect what is
      # now stored, without sending a second write.
      if (step != "locks" && uncertain(status)) {
        results$result[i] <<- "uncertain"
        if (!legacy) {
          held <- tryCatch(id %in% studio_own_locks(login), error = function(e) NA)
          if (step == "lock" && isTRUE(held)) release()
          if (step == "lock" && is.na(held)) {
            results$release[i] <<- "uncertain"
            results$message[i] <<- paste(results$message[i],
              "Check the session locks and use logout_studio() when safe.")
          }
        }
        if (step == "patch") {
          results$matches[i] <<- tryCatch({
            current <- httr2::resp_body_json(studio_setting_request(login, "GET", properties))
            all(vapply(names(body), function(k) isTRUE(current[[k]] == body[[k]]), logical(1)))
          }, error = function(e) NA)
        }
      }
      NULL
    })
  }

  for (i in seq_along(ids)) {
    response <- change_one(i)
    if (results$step[i] == "locks" || results$status[i] %in% c(401L, 521L) ||
        results$result[i] == "uncertain" || results$release[i] %in% c("failed", "uncertain")) break
  }
  if (is.null(first_error)) return(response)

  failed <- which(results$result != "pending" & (results$result != "saved" | results$message != ""))
  i <- failed[[1]]
  status <- status_of(first_error)
  conflict <- results$step[i] == "patch" && isTRUE(results$status[i] == 409L) && !is.null(body$key)
  message <- if (conflict) {
    paste0("Unit key '", body$key, "' is already in use in workspace ", ws_id,
           " (unit ", ids[i], "; HTTP 409). None of the settings in this request were changed.")
  } else if (all(results$result[failed] == "saved")) {
    paste("Settings were saved but lock release required attention for unit(s)",
          paste(ids[failed], collapse = ", "), "in workspace", ws_id)
  } else {
    paste("Settings could not be changed or verified for unit(s)", paste(ids[failed], collapse = ", "),
          "in workspace", ws_id, paste0("(", results$step[i], ")."))
  }
  pending <- ids[results$result == "pending"]
  if (length(pending)) message <- paste(message, "Units not attempted:", paste(pending, collapse = ", "))
  if (521L %in% c(results$status, results$release_status)) {
    message <- paste(message, "Please log in again with the current Studio version.")
  }
  rlang::abort(
    paste(message, paste(unique(results$message[failed]), collapse = " ")),
    class = c(if (conflict) "eatPrepTBA_unit_key_conflict", "eatPrepTBA_unit_settings_error"),
    ws_id = ws_id, unit_id = ids[i], unit_key = body$key, status = status,
    results = results, parent = first_error
  )
}
