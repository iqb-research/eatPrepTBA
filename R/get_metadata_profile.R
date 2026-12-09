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
      profile = purrr::map(profile_url, prepare_profile_list)
    ) %>%
    tidyr::unnest(profile)

  # Merge notation
  if (tibble::has_name(profile_read, "notation")) {
    profile_read <-
      profile_read %>%
      dplyr::mutate(
        notation = dplyr::na_if(trim_vocabulary_text(notation), ""),
        prefLabel.de = dplyr::case_when(
          is.na(notation) | is.na(prefLabel.de) | trimws(prefLabel.de) %in% "" |
            has_vocabulary_notation(prefLabel.de, notation) ~ prefLabel.de,
          .default = as.character(stringr::str_glue("{{{notation}}} {prefLabel.de}"))
        )
      )
  } else {
    profile_read <- dplyr::mutate(profile_read, notation = NA_character_)
  }

  profile_read %>%
    dplyr::select(
      profile_name,
      profile_label,
      value_id = id,
      value_label = prefLabel.de,
      value_notation = notation,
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

narrow_profile_list <- function(x) {
  purrr::map(x, function(x) {
    if (!is.null(x$notation)) {
      notation <- trim_vocabulary_text(as.character(unlist(x$notation, use.names = FALSE)))
      x$notation <- notation[!is.na(notation) & nzchar(notation)][1L]
    }

    out <-
      purrr::discard(x, names(x) == "narrower") %>%
      unlist() %>%
      tibble::enframe() %>%
      tidyr::pivot_wider()

    if ("narrower" %in% names(x)) {
      add_narrow <-
        x %>%
        purrr::pluck("narrower") %>%
        narrow_profile_list()

      out <- dplyr::bind_rows(out, add_narrow)
    }
    return(out)
  }) %>%
    purrr::reduce(dplyr::bind_rows, .init = tibble::tibble(id = character(), prefLabel.de = character()))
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
      narrow_profile_list()
  } else {
    tibble::tibble(id = NA)
  }
}
