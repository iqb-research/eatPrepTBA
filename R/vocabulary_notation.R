is_educational_standard_field <- function(profile_name) {
  pattern <- stringr::regex("(^|_)(Bildungsstandards?|educational_standards?)(_|$)", ignore_case = TRUE)
  !is.na(profile_name) & stringr::str_detect(profile_name, pattern)
}

# Keep a separator before label text distinct from punctuation inside a code.
vocabulary_notation_boundary <- "(?::(?![0-9])|\\.(?=\\s|$)|(?=\\s|$))"

vocabulary_number_prefix <- function(text, extended = TRUE) {
  decimal <- "[0-9]+(?:\\.[0-9]+)*[[:alpha:]]?"
  formats <- c("\\{[^{}]+\\}", decimal)
  if (extended) {
    roman <- paste0(
      "(?=[IVXLCDM])M{0,3}(?:CM|CD|D?C{0,3})",
      "(?:XC|XL|L?X{0,3})(?:IX|IV|V?I{0,3})"
    )
    formats <- c(formats, paste0("[A-Z]+\\s*", decimal), roman)
  }
  stringr::str_extract(
    trimws(text),
    paste0("^(?:", paste(formats, collapse = "|"), ")", vocabulary_notation_boundary)
  )
}

vocabulary_label_number <- function(text) {
  prefix <- stringr::str_remove(vocabulary_number_prefix(text, extended = FALSE), "[.:]$")
  stringr::str_remove_all(prefix, "[{}]")
}

vocabulary_label_without_number <- function(text) {
  text <- trimws(text)
  trimws(substring(text, nchar(vocabulary_number_prefix(text)) + 1L))
}

has_vocabulary_notation <- function(text, notation) {
  text <- trimws(text)
  notation <- trimws(notation)
  has_prefix <- function(prefix) {
    rest <- substring(text, nchar(prefix) + 1L)
    startsWith(text, prefix) & stringr::str_detect(rest, paste0("^", vocabulary_notation_boundary))
  }

  !is.na(text) & !is.na(notation) & notation != "" &
    (has_prefix(notation) | has_prefix(paste0("{", notation, "}")))
}

read_vocabulary_notations <- function(url) {
  tryCatch({
    vocabulary <- prepare_profile_list(url, timeout = 10)
    labels <- rep_len(as.character(vocabulary[["prefLabel.de"]]), nrow(vocabulary))
    notation <- rep_len(as.character(vocabulary[["notation"]]), nrow(vocabulary))

    tibble::tibble(
      id = as.character(vocabulary[["id"]]),
      label = dplyr::na_if(trimws(labels), ""),
      notation = dplyr::na_if(trimws(notation), ""),
      label_number = vocabulary_label_number(labels)
    ) %>%
      dplyr::filter(!is.na(id), nzchar(id))
  }, error = function(cnd) {
    cli::cli_alert_warning("Could not retrieve vocabulary notations from {.url {url}}.")
    NULL
  })
}

add_vocabulary_notations <- function(units) {
  columns <- intersect(c("unit_profiles", "items_profiles"), names(units))
  profiles <- unlist(units[columns], recursive = FALSE, use.names = FALSE)
  value_ids <- unique(unlist(lapply(profiles, `[[`, "value_id"), use.names = FALSE))

  if (length(value_ids) == 0L) {
    return(units)
  }

  # IQB concept IDs extend the vocabulary's persistent URL by one path segment.
  vocabulary_urls <- stringr::str_match(
    value_ids,
    "^(https://w3id\\.org/iqb/v[0-9]+/[[:alnum:]_-]+)/[[:alnum:]_-][[:alnum:]._-]*$"
  )[, 2L]
  vocabulary_urls <- unique(vocabulary_urls[!is.na(vocabulary_urls)])
  vocabulary <- dplyr::bind_rows(lapply(vocabulary_urls, read_vocabulary_notations))

  if (nrow(vocabulary) == 0L) {
    return(units)
  }

  for (column in columns) {
    units[[column]] <- lapply(units[[column]], function(profile) {
      matches <- match(profile$value_id, vocabulary$id)
      notation <- vocabulary$notation[matches]
      legacy <- is_educational_standard_field(profile$profile_name)
      # Some older standards have a number in the label but no SKOS notation.
      notation[legacy] <- dplyr::coalesce(notation[legacy], vocabulary$label_number[matches[legacy]])
      rows <- which(!is.na(notation))
      if (length(rows) == 0L) {
        return(profile)
      }

      label <- vocabulary$label[matches[rows]]
      text <- profile$value_text[rows]
      text[trimws(text) %in% ""] <- NA_character_
      text <- dplyr::coalesce(text, label)
      notation <- notation[rows]

      # A saved title may omit the field name shown in the vocabulary label.
      # Older standards can also contain a text copied from another selection.
      title <- vocabulary_label_without_number(text)
      field <- stringr::str_replace_all(profile$profile_name[rows], "_", " ")
      same_title <- title == label | (!is.na(field) & paste(field, title) == label)
      legacy_mismatch <- legacy[rows] & !is.na(vocabulary_label_number(notation)) &
        !is.na(vocabulary_label_number(text)) &
        !startsWith(trimws(text), label)
      wrong_number <- !is.na(title) & !is.na(label) & !has_vocabulary_notation(text, notation) &
        (same_title | legacy_mismatch)
      text[wrong_number] <- label[wrong_number]

      unnumbered <- !has_vocabulary_notation(text, notation)
      text[unnumbered] <- dplyr::if_else(is.na(text[unnumbered]), notation[unnumbered],
                                        paste(notation[unnumbered], trimws(text[unnumbered])))
      profile$value_text[rows] <- text
      profile
    })
  }

  units
}
