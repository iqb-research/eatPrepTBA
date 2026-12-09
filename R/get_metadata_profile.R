#' Get a unit with resources
#'
#' @param url JSON file for the Skohub metadata profile.
#'
#' @description
#' This function only returns the unit information and coding scheme for a single unit. To retrieve multiple units, use [get_units()].
#'
#' @return A tibble.
#'
#' @keywords internal
get_metadata_profile <- function(url) {
  # input validation
  checkmate::assert_character(url, len = 1)

  str_replacements <- "[-:/ \\*]+"
  str_removals <- "[\\(\\)]"

  profile <- jsonlite::read_json(url)

  profile_prepared <-
    profile %>%
    get_deepest_elements("entries") %>%
    purrr::list_flatten() %>%
    purrr::map(function(x) unlist(x) %>% as.list() %>% tibble::as_tibble()) %>%
    dplyr::bind_rows() %>%
    dplyr::mutate(
      profile_name = stringr::str_replace_all(label.value, str_replacements, "_") %>%
        stringr::str_remove_all(str_removals)
    )

  profile_read <-
    profile_prepared %>%
    dplyr::select(profile_name,
                  profile_id = id,
                  profile_label = label.value,
                  profile_url = parameters.url,
                  profile_type = type,
                  multiple = parameters.allowMultipleValues) %>%
    dplyr::mutate(
      profile = {
        urls <- unique(profile_url)
        purrr::map(urls, prepare_profile_list)[match(profile_url, urls)]
      }
    ) %>%
    tidyr::unnest(profile)

  labels <- as.character(profile_read$prefLabel.de)
  primary <- rlang::`%||%`(profile_read[["notation"]], rep(NA_character_, length(labels)))
  notations <- rlang::`%||%`(profile_read[["notations"]], as.list(primary))
  displayed <- matching_vocabulary_notation(labels, notations)
  profile_read$notation <- dplyr::coalesce(displayed, dplyr::na_if(trim_vocabulary_text(primary), ""))
  prepend <- is.na(displayed) & !is.na(profile_read$notation) & !is.na(labels) & nzchar(trim_vocabulary_text(labels))
  labels[prepend] <- paste0("{", profile_read$notation[prepend], "} ", labels[prepend])
  profile_read$prefLabel.de <- labels

  profile_read %>%
    dplyr::select(
      profile_name,
      profile_label,
      value_id = id,
      value_label = prefLabel.de,
      value_notation = "notation",
      profile_type,
      multiple
    ) %>%
    tidyr::nest(
      data = -c(profile_name, profile_label, profile_type, multiple)
    ) %>%
    dplyr::mutate(
      data = purrr::map(data, function(x) x %>% dplyr::mutate(value_label = factor(value_label, levels = unique(value_label)))),
      multiple = ifelse(is.na(multiple), FALSE, multiple) %>% as.logical()
    )
}

matching_vocabulary_notation <- function(text, notations) {
  matched <- rep(NA_character_, length(text))
  count <- lengths(notations)
  single <- which(count == 1L)
  if (length(single) > 0L) {
    codes <- trim_vocabulary_text(unlist(notations[single], use.names = FALSE))
    found <- has_vocabulary_notation(text[single], codes)
    matched[single[found]] <- codes[found]
  }

  multiple <- which(count > 1L)
  matched[multiple] <- purrr::map2_chr(text[multiple], notations[multiple], function(label, codes) {
    codes <- trim_vocabulary_text(codes)
    matches <- codes[has_vocabulary_notation(label, codes)]
    if (length(matches) == 0L) NA_character_ else matches[[which.max(nchar(matches))]]
  })
  matched
}

narrow_profile_list <- function(x) {
  rows <- list()
  add_rows <- function(concepts) {
    for (concept in concepts) {
      notations <- trim_vocabulary_text(as.character(unlist(concept[["notation"]], use.names = FALSE)))
      notations <- unique(notations[!is.na(notations) & nzchar(notations)])
      rows[[length(rows) + 1L]] <<- list(
        id = purrr::pluck(concept, "id", .default = NA_character_),
        prefLabel.de = purrr::pluck(concept, "prefLabel", "de",
                                   .default = purrr::pluck(concept, "prefLabel.de", .default = NA_character_)),
        notation = notations[1L],
        notations = list(notations)
      )
      if (length(concept[["narrower"]]) > 0L) {
        add_rows(concept[["narrower"]])
      }
    }
  }
  add_rows(x)
  dplyr::bind_rows(tibble::tibble(
    id = character(), prefLabel.de = character(), notation = character(), notations = list()
  ), rows)
}

deduplicate_vocabulary_concepts <- function(vocabulary) {
  ids <- vocabulary$id
  repeated <- ids[!is.na(ids) & nzchar(ids) & duplicated(ids)]
  if (length(repeated) == 0L) {
    return(vocabulary)
  }

  duplicates <- which(ids %in% repeated)
  keep <- rep(TRUE, nrow(vocabulary))
  for (rows in split(duplicates, ids[duplicates])) {
    first <- rows[1L]
    # A concept can have several parents. Keep its first position and first available label.
    labels <- vocabulary$prefLabel.de[rows]
    labeled <- which(!is.na(labels) & nzchar(trim_vocabulary_text(labels)))
    if (length(labeled) > 0L) {
      vocabulary$prefLabel.de[first] <- labels[labeled[1L]]
    }
    notations <- unique(as.character(unlist(vocabulary$notations[rows], use.names = FALSE)))
    vocabulary$notation[first] <- notations[1L]
    vocabulary$notations[[first]] <- notations
    keep[rows[-1L]] <- FALSE
  }
  vocabulary[keep, ]
}

prepare_profile_list <- function(url, timeout = NULL) {
  if (!is.na(url)) {
    request <- httr2::request(url) %>%
      httr2::req_url_path_append("index.json")
    if (!is.null(timeout)) {
      retry_after <- function(response) {
        value <- httr2::resp_header(response, "Retry-After")
        if (is.null(value)) {
          return(NA_real_)
        }

        delay <- suppressWarnings(as.numeric(value))
        if (is.na(delay)) {
          dates <- c(value, httr2::resp_header(response, "Date", default = NA_character_))
          dates <- lubridate::parse_date_time(
            sub(" (GMT|UTC)$", "", trimws(dates)),
            orders = c("%a, %d %b %Y %H:%M:%S", "%A, %d-%b-%y %H:%M:%S", "%a %b %d %H:%M:%S %Y"),
            exact = TRUE, quiet = TRUE, locale = "C"
          )
          # A response can omit Date, so measure the wait from the local clock in that case.
          reference <- dplyr::coalesce(dates[2L], Sys.time())
          delay <- as.numeric(difftime(dates[1L], reference, units = "secs"))
        }
        pmax(0, delay)
      }
      request <- request %>%
        httr2::req_timeout(timeout) %>%
        httr2::req_retry(
          max_tries = 2L,
          retry_on_failure = TRUE,
          is_transient = function(response) {
            if (!httr2::resp_status(response) %in% c(429L, 503L)) {
              return(FALSE)
            }
            # Let the caller handle the failure if the server requests a longer wait.
            delay <- retry_after(response)
            is.na(delay) || delay <= timeout
          },
          after = retry_after
        )
    }

    request %>%
      httr2::req_perform() %>%
      httr2::resp_body_json() %>%
      purrr::pluck("hasTopConcept") %>%
      narrow_profile_list() %>%
      deduplicate_vocabulary_concepts()
  } else {
    tibble::tibble(id = NA_character_, prefLabel.de = NA_character_, notation = NA_character_, notations = list(character()))
  }
}
