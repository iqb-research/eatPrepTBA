is_educational_standard_field <- function(profile_name) {
  pattern <- stringr::regex("(^|_)(Bildungsstandards?|educational_standards?)(_|$)", ignore_case = TRUE)
  !is.na(profile_name) & stringr::str_detect(profile_name, pattern)
}

educational_standard_number <- function(text) {
  number <- stringr::str_extract(
    trimws(text),
    "^(?:\\{[[:alnum:]._-]+\\}|[0-9]+(?:\\.[0-9]+)*[[:alpha:]]?)(?=[.:]?(?:\\s|$))"
  )
  stringr::str_remove_all(number, "[{}]")
}

has_standard_number <- function(text, number) {
  first_word <- stringr::str_extract(trimws(text), "^\\S+")
  without_punctuation <- stringr::str_remove(first_word, "[.:]$")
  bracketed <- paste0("{", number, "}")
  !is.na(first_word) & !is.na(number) &
    (first_word == number | without_punctuation == number | without_punctuation == bracketed)
}

read_educational_standard_vocabulary <- function(url) {
  tryCatch({
    vocabulary <- prepare_profile_list(url, timeout = 10)
    labels <- rep_len(as.character(vocabulary[["prefLabel.de"]]), nrow(vocabulary))
    notation <- rep_len(as.character(vocabulary[["notation"]]), nrow(vocabulary))

    tibble::tibble(
      id = as.character(vocabulary[["id"]]),
      label = dplyr::na_if(trimws(labels), ""),
      number = dplyr::coalesce(dplyr::na_if(trimws(notation), ""), educational_standard_number(labels))
    )
  }, error = function(cnd) {
    cli::cli_alert_warning("Could not retrieve educational standard numbers from {.url {url}}.")
    NULL
  })
}

add_educational_standard_numbers <- function(units) {
  columns <- intersect(c("unit_profiles", "items_profiles"), names(units))
  profiles <- unlist(units[columns], recursive = FALSE, use.names = FALSE)
  value_ids <- unique(unlist(lapply(profiles, function(profile) {
    profile$value_id[is_educational_standard_field(profile$profile_name)]
  }), use.names = FALSE))

  if (length(value_ids) == 0L) {
    return(units)
  }

  # IQB concept IDs extend the vocabulary's persistent URL by one path segment.
  vocabulary_urls <- stringr::str_match(
    value_ids,
    "^(https://w3id\\.org/iqb/v[0-9]+/[[:alnum:]_-]+)/[[:alnum:]_-]+$"
  )[, 2L]
  vocabulary_urls <- unique(vocabulary_urls[!is.na(vocabulary_urls)])
  vocabulary <- dplyr::bind_rows(lapply(vocabulary_urls, read_educational_standard_vocabulary))

  if (nrow(vocabulary) == 0L) {
    return(units)
  }

  for (column in columns) {
    units[[column]] <- lapply(units[[column]], function(profile) {
      matches <- match(profile$value_id, vocabulary$id)
      number <- vocabulary$number[matches]
      rows <- which(is_educational_standard_field(profile$profile_name) & !is.na(number))
      if (length(rows) == 0L) {
        return(profile)
      }

      label <- vocabulary$label[matches[rows]]
      text <- profile$value_text[rows]
      text[trimws(text) %in% ""] <- NA_character_
      text <- dplyr::coalesce(text, label)
      number <- number[rows]

      # Use the vocabulary label when a saved prefix disagrees with its ID.
      saved_number <- educational_standard_number(text)
      wrong_number <- !is.na(saved_number) & saved_number != number & !is.na(label) &
        !startsWith(trimws(text), label)
      text[wrong_number] <- label[wrong_number]

      unnumbered <- !has_standard_number(text, number)
      text[unnumbered] <- dplyr::if_else(is.na(text[unnumbered]), number[unnumbered],
                                        paste(number[unnumbered], trimws(text[unnumbered])))
      profile$value_text[rows] <- text
      profile
    })
  }

  units
}
