# Serializable, atomic snapshots: no requests, credentials or mutable environments.
new_metadata_snapshot <- function(profiles = list(), vocabularies = list()) {
  list(version = 1L, complete = TRUE, profiles = profiles, vocabularies = vocabularies,
       fetched_at = Sys.time(), stale = FALSE)
}

metadata_retry_after <- function(response) {
  header <- httr2::resp_header(response, "Retry-After")
  if (is.null(header)) return(NA_real_)
  delay <- suppressWarnings(as.numeric(header))
  if (is.na(delay)) {
    dates <- c(header, httr2::resp_header(response, "Date", default = NA_character_))
    dates <- lubridate::parse_date_time(
      sub(" (GMT|UTC)$", "", trimws(dates)),
      orders = c("%a, %d %b %Y %H:%M:%S", "%A, %d-%b-%y %H:%M:%S", "%a %b %d %H:%M:%S %Y"),
      exact = TRUE, quiet = TRUE, locale = "C"
    )
    reference <- if (is.na(dates[2L])) Sys.time() else dates[2L]
    delay <- as.numeric(difftime(dates[1L], reference, units = "secs"))
  }
  max(0, delay)
}

read_metadata_json <- function(url, timeout = 10) {
  checkmate::assert_character(url, len = 1L, any.missing = FALSE, min.chars = 1L)
  checkmate::assert_number(timeout, lower = 0.001, finite = TRUE)
  # At most two transfers and one wait <= timeout: the default transport
  # budget is 30 seconds per resource, including redirects. A snapshot with
  # P distinct profiles and V distinct vocabularies has at most 2 * (P + V)
  # attempts and a transport/wait budget of 30 * (P + V) seconds.
  request <- httr2::request(url) %>%
    httr2::req_timeout(timeout) %>%
    httr2::req_retry(
      max_tries = 2L, max_seconds = ceiling(3 * timeout), retry_on_failure = TRUE,
      backoff = function(tries) min(1, timeout),
      is_transient = function(response) {
        delay <- metadata_retry_after(response)
        httr2::resp_status(response) %in% c(429L, 503L) && (is.na(delay) || delay <= timeout)
      },
      after = metadata_retry_after
    )
  response <- tryCatch(httr2::req_perform(request), error = function(cnd) {
    if (!inherits(cnd, "httr2_error")) stop(cnd)
    rlang::abort(paste0("Could not retrieve metadata resource: ", url),
                 class = "metadata_unavailable", resource = url, parent = cnd)
  })
  # GitHub raw profile URLs legitimately serve JSON with a text/plain type.
  # Parse the body and validate its structure instead of rejecting that MIME type.
  tryCatch(httr2::resp_body_json(response, simplifyVector = FALSE, check_type = FALSE), error = function(cnd) {
    metadata_invalid(paste0("Invalid JSON in metadata resource: ", url), resource = url, parent = cnd)
  })
}

metadata_profile_urls <- function(units, settings) {
  if (is.null(settings) || !nrow(units)) return(character())
  if ("ws_id" %in% names(settings) && "ws_id" %in% names(units)) {
    settings <- settings[settings$ws_id %in% units$ws_id, , drop = FALSE]
  }
  urls <- unlist(lapply(intersect(c("unit_md_profile", "item_md_profile"), names(settings)),
                         function(column) as.character(settings[[column]])), use.names = FALSE)
  unique(urls[!is.na(urls) & nzchar(trimws(urls))])
}

metadata_active_rows <- function(profile, expected = NA_character_) {
  if (!is.data.frame(profile) || !nrow(profile)) return(profile)
  profile[[".snapshot_profile"]] <- expected
  profile[[".snapshot_group"]] <- 1L
  profile <- filter_current_metadata_profiles(
    profile, md_profile = ".snapshot_profile", group_cols = c(".snapshot_group", "item_no")
  )
  profile[c(".snapshot_profile", ".snapshot_group")] <- NULL
  profile
}

metadata_inferred_vocabulary_urls <- function(units, definitions = list(),
                                               settings = attr(units, "ws_settings")) {
  ids <- character()
  scopes <- c(unit_profiles = "unit_md_profile", items_profiles = "item_md_profile")
  for (scope in intersect(names(scopes), names(units))) {
    for (i in seq_len(nrow(units))) {
      profile <- units[[scope]][[i]]
      if (!is.data.frame(profile) || !nrow(profile)) next
      expected_profile <- NA_character_
      if (is.data.frame(settings) && all(c("ws_id", scopes[[scope]]) %in% names(settings)) &&
          "ws_id" %in% names(units)) {
        expected <- unique(stats::na.omit(as.character(settings[[scopes[[scope]]]][settings$ws_id %in% units$ws_id[i]])))
        if (length(expected) == 1L) expected_profile <- expected
      }
      n <- nrow(profile)
      needed <- rep(TRUE, n)
      profile_id <- rlang::`%||%`(profile[["profile_id"]], rep(NA_character_, n))
      profile_id[is.na(profile_id)] <- expected_profile
      for (url in unique(profile_id[!is.na(profile_id)])) {
        fields <- definitions[[url]]
        if (!is.data.frame(fields)) next
        rows <- which(profile_id == url)
        entry_id <- rlang::`%||%`(profile[["profile_entry_id"]], rep(NA_character_, n))
        matched <- match(entry_id[rows], fields$profile_entry_id)
        legacy <- which(is.na(entry_id[rows]))
        if (length(legacy) && "profile_name" %in% names(profile)) {
          unique_names <- !duplicated(fields$profile_name) & !duplicated(fields$profile_name, fromLast = TRUE)
          name_match <- match(profile$profile_name[rows[legacy]], fields$profile_name)
          name_match[!unique_names[name_match] %in% TRUE] <- NA_integer_
          matched[legacy] <- name_match
        }
        covered <- !is.na(matched) & !is.na(fields$vocabulary_url[matched])
        needed[rows[covered]] <- FALSE
      }
      # Fields with explicit vocabulary resources cannot introduce an inferred
      # dependency. Only filter active profiles when uncovered IDs remain, but
      # retain all rows for that filter: covered rows can establish the active
      # profile and thereby exclude a retired uncovered one.
      needed <- needed & !is.na(profile[["value_id"]])
      if (!any(needed)) next
      profile[[".snapshot_inferred"]] <- needed
      active <- metadata_active_rows(profile, expected_profile)
      ids <- c(ids, as.character(active[["value_id"]][active[[".snapshot_inferred"]]]))
    }
  }
  urls <- metadata_vocabulary_url(ids)
  unique(urls[!is.na(urls)])
}

metadata_snapshot_compatible <- function(snapshot, units, settings = attr(units, "ws_settings"),
                                         required_vocabulary_urls = character(), require_fields = FALSE) {
  if (!is.list(snapshot) || !identical(snapshot$version, 1L) || !isTRUE(snapshot$complete) ||
      !is.list(snapshot$profiles) || !is.list(snapshot$vocabularies)) return(FALSE)
  profiles <- metadata_profile_urls(units, settings)
  if (!all(profiles %in% names(snapshot$profiles))) return(FALSE)
  fields <- snapshot$profiles[profiles]
  required_fields <- names(empty_metadata_fields())
  if (any(!vapply(fields, function(x) is.data.frame(x) && all(required_fields %in% names(x)) &&
                    !anyNA(x$profile_entry_id) && !anyDuplicated(x$profile_entry_id), logical(1)))) return(FALSE)
  urls <- unique(c(metadata_inferred_vocabulary_urls(units, snapshot$profiles, settings), required_vocabulary_urls,
                   unlist(lapply(fields, function(x) x$vocabulary_url), use.names = FALSE)))
  urls <- canonical_vocabulary_url(urls)
  urls <- urls[!is.na(urls)]
  if (!all(urls %in% names(snapshot$vocabularies))) return(FALSE)
  valid <- all(vapply(snapshot$vocabularies[urls], function(x) {
    is.data.frame(x) && all(c("id", "label", "notations") %in% names(x)) &&
      !anyNA(x$id) && !anyDuplicated(x$id) && is.list(x$notations)
  }, logical(1)))
  valid && (!require_fields || metadata_snapshot_fields_compatible(snapshot, units, settings))
}

# A previous profile may use the same URL but predate newly selected fields.
# Resource coverage alone does not make that older snapshot a valid fallback.
metadata_snapshot_fields_compatible <- function(snapshot, units, settings) {
  if (is.null(settings)) return(TRUE)
  scopes <- c(unit_profiles = "unit_md_profile", items_profiles = "item_md_profile")
  for (scope in intersect(names(scopes), names(units))) {
    setting <- scopes[[scope]]
    if (!setting %in% names(settings)) next
    for (i in seq_len(nrow(units))) {
      ws <- if ("ws_id" %in% names(settings) && "ws_id" %in% names(units)) {
        settings[settings$ws_id %in% units$ws_id[i], , drop = FALSE]
      } else settings
      urls <- unique(stats::na.omit(as.character(ws[[setting]])))
      if (!length(urls)) next
      if (length(urls) != 1L) return(FALSE)
      rows <- units[[scope]][[i]]
      if (!is.data.frame(rows) || !nrow(rows)) next
      rows <- metadata_active_rows(rows, urls)
      fields <- snapshot$profiles[[urls]]
      for (j in seq_len(nrow(rows))) {
        id <- if ("profile_entry_id" %in% names(rows)) rows$profile_entry_id[j] else NA_character_
        name <- if ("profile_name" %in% names(rows)) rows$profile_name[j] else NA_character_
        if (!is.na(id)) {
          if (!id %in% fields$profile_entry_id) return(FALSE)
        } else if (!is.na(name)) {
          if (sum(fields$profile_name == name) != 1L) return(FALSE)
        } else if ("value_id" %in% names(rows) && !is.na(rows$value_id[j])) {
          return(FALSE)
        }
      }
    }
  }
  TRUE
}

load_metadata_snapshot <- function(units, settings = attr(units, "ws_settings"),
                                   previous = NULL, strict = FALSE) {
  urls <- metadata_profile_urls(units, settings)
  required_vocabs <- character()
  failure <- NULL
  snapshot <- tryCatch({
    profiles <- stats::setNames(vector("list", length(urls)), urls)
    for (url in urls) {
      profiles[[url]] <- read_metadata_fields(url)
      required_vocabs <- unique(c(required_vocabs, stats::na.omit(profiles[[url]]$vocabulary_url)))
    }
    required_vocabs <- unique(c(required_vocabs, metadata_inferred_vocabulary_urls(units, profiles, settings)))
    vocabularies <- stats::setNames(lapply(required_vocabs, read_metadata_vocabulary), required_vocabs)
    new_metadata_snapshot(profiles, vocabularies)
  }, error = function(cnd) {
    if (!inherits(cnd, c("metadata_unavailable", "metadata_invalid"))) stop(cnd)
    failure <<- cnd
    NULL
  })
  if (!is.null(snapshot)) return(snapshot)
  if (metadata_snapshot_compatible(previous, units, settings, required_vocabs, require_fields = TRUE)) {
    fallback <- previous
    fallback$stale <- TRUE
    rlang::warn(paste0("Metadata could not be refreshed; using the complete snapshot from ",
                        format(previous$fetched_at, tz = "UTC", usetz = TRUE), ". ", conditionMessage(failure)),
                 class = "metadata_snapshot_stale", parent = failure)
    return(fallback)
  }
  message <- paste0(conditionMessage(failure),
                     ". No complete compatible metadata snapshot is available. Retry when the resource is available.")
  error_class <- if (inherits(failure, "metadata_invalid")) "metadata_snapshot_invalid" else "metadata_snapshot_unavailable"
  if (strict) rlang::abort(message, class = error_class, parent = failure)
  rlang::warn(message, class = error_class, parent = failure)
  NULL
}
