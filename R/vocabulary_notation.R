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

vocabulary_prefix_code <- function(prefix) {
  stringr::str_remove_all(stringr::str_remove(prefix, "[.:]$"), "[{}]")
}

vocabulary_label_number <- function(text) {
  vocabulary_prefix_code(vocabulary_number_prefix(text, extended = FALSE))
}

vocabulary_label_without_number <- function(text, prefix = vocabulary_number_prefix(text)) {
  text <- trimws(text)
  trimws(substring(text, nchar(prefix) + 1L))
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

remove_vocabulary_notation <- function(text, notation) {
  text <- trimws(text)
  matched <- which(has_vocabulary_notation(text, notation))
  prefix <- notation[matched]
  braced <- startsWith(text[matched], paste0("{", prefix, "}"))
  remainder <- substring(text[matched], nchar(prefix) + 2L * braced + 1L)
  text[matched] <- trimws(sub("^[.:]", "", remainder))
  text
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
  vocabulary <- dplyr::bind_rows(
    lapply(stats::setNames(vocabulary_urls, vocabulary_urls), read_vocabulary_notations),
    .id = "vocabulary_url"
  )

  if (nrow(vocabulary) == 0L) {
    return(units)
  }

  published <- !is.na(vocabulary$notation)
  published_codes <- paste(vocabulary$vocabulary_url[published], vocabulary$notation[published], sep = "\n")
  published_titles <- remove_vocabulary_notation(vocabulary$label[published], vocabulary$notation[published])
  titled <- !is.na(published_titles)
  published_values <- paste(published_codes[titled], published_titles[titled], sep = "\n")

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

      # Check the remainder as well, since cached values may already have the current code prepended.
      has_current <- has_vocabulary_notation(text, notation)
      saved <- remove_vocabulary_notation(text, notation)
      saved_prefix <- vocabulary_number_prefix(saved)
      saved_code <- vocabulary_prefix_code(saved_prefix)
      title <- vocabulary_label_without_number(saved, saved_prefix)
      label_title <- remove_vocabulary_notation(label, notation)
      field <- stringr::str_replace_all(profile$profile_name[rows], "_", " ")
      field_title <- paste(field, title)
      same_title <- title == label_title | (!is.na(field) & field_title == label_title)
      unnumbered_title <- saved == label_title | (!is.na(field) & paste(field, saved) == label_title)
      candidate <- paste(vocabulary$vocabulary_url[matches[rows]], saved_code, sep = "\n")
      other_code <- !is.na(saved_code) & saved_code != notation
      copied_title <- other_code & (
        paste(candidate, title, sep = "\n") %in% published_values |
          (!is.na(field) & paste(candidate, field_title, sep = "\n") %in% published_values)
      )
      braced <- startsWith(saved_prefix, "{")
      colon <- endsWith(saved_prefix, ":")
      marked <- braced | colon
      known_stale <- other_code & candidate %in% published_codes
      code_only <- known_stale & marked & title == ""
      duplicate <- has_current & marked & saved_code == notation
      same_title <- same_title & (!has_current | duplicate)
      title_start <- paste0(label_title, " ")
      extended_title <- !is.na(label_title) & nzchar(label_title) &
        (startsWith(title, title_start) | (!is.na(field) & startsWith(field_title, title_start)))
      legacy_mismatch <- legacy[rows] & !has_current & !is.na(vocabulary_label_number(notation)) &
        !is.na(vocabulary_label_number(text)) & !startsWith(trimws(text), label)

      # A plain leading number may be part of the title. Require matching title evidence or an explicit marker.
      text <- dplyr::case_when(
        unnumbered_title ~ text,
        same_title | copied_title | code_only | legacy_mismatch ~ dplyr::coalesce(label, dplyr::na_if(title, "")),
        known_stale & (braced | (colon & extended_title)) ~ title,
        .default = text
      )

      unnumbered <- !has_vocabulary_notation(text, notation)
      text[unnumbered] <- dplyr::if_else(is.na(text[unnumbered]), notation[unnumbered],
                                        paste(notation[unnumbered], trimws(text[unnumbered])))
      profile$value_text[rows] <- text
      profile
    })
  }

  units
}
