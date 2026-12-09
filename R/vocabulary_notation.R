is_educational_standard_field <- function(profile_name) {
  pattern <- stringr::regex("(^|_)(Bildungsstandards?|educational_standards?)(_|$)", ignore_case = TRUE)
  !is.na(profile_name) & stringr::str_detect(profile_name, pattern)
}

trim_vocabulary_text <- function(text) {
  trimws(text, whitespace = "[\\h\\v]")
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
    trim_vocabulary_text(text),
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
  text <- trim_vocabulary_text(text)
  trim_vocabulary_text(substring(text, nchar(prefix) + 1L))
}

has_vocabulary_notation <- function(text, notation) {
  text <- trim_vocabulary_text(text)
  notation <- trim_vocabulary_text(notation)
  has_prefix <- function(prefix) {
    rest <- substring(text, nchar(prefix) + 1L)
    startsWith(text, prefix) & stringr::str_detect(rest, paste0("^", vocabulary_notation_boundary))
  }

  !is.na(text) & !is.na(notation) & notation != "" &
    (has_prefix(notation) | has_prefix(paste0("{", notation, "}")))
}

remove_vocabulary_notation <- function(text, notation) {
  text <- trim_vocabulary_text(text)
  notation <- trim_vocabulary_text(notation)
  matched <- which(has_vocabulary_notation(text, notation))
  prefix <- notation[matched]
  braced <- startsWith(text[matched], paste0("{", prefix, "}"))
  remainder <- substring(text[matched], nchar(prefix) + 2L * braced + 1L)
  text[matched] <- trim_vocabulary_text(sub("^[.:]", "", remainder))
  text
}

read_vocabulary_notations <- function(url) {
  tryCatch({
    vocabulary <- prepare_profile_list(url, timeout = 10)
    labels <- rep_len(as.character(vocabulary[["prefLabel.de"]]), nrow(vocabulary))
    notation <- rep_len(as.character(vocabulary[["notation"]]), nrow(vocabulary))

    tibble::tibble(
      id = as.character(vocabulary[["id"]]),
      label = dplyr::na_if(trim_vocabulary_text(labels), ""),
      notation = dplyr::na_if(trim_vocabulary_text(notation), ""),
      label_number = vocabulary_label_number(labels)
    ) %>%
      dplyr::filter(!is.na(id), nzchar(id))
  }, error = function(cnd) {
    cli::cli_alert_warning("Could not retrieve vocabulary notations from {.url {url}}.")
    NULL
  })
}

vocabulary_annotation_flags <- function(profile) {
  annotations <- profile[["value_is_annotation"]]
  if (is.null(annotations)) {
    return(rep(NA, length(profile[["value_id"]])))
  }
  annotations
}

vocabulary_annotation_labels <- function(profile) {
  rlang::`%||%`(profile[["value_annotation_label"]], rep(NA_character_, length(profile[["value_id"]])))
}

vocabulary_value_ids <- function(profile) {
  ids <- profile[["value_id"]]
  can_resolve <- vocabulary_annotation_flags(profile) %in% FALSE | !is.na(vocabulary_annotation_labels(profile))
  ids[!can_resolve] <- NA_character_
  ids
}

repair_vocabulary_text <- function(text, label, notation, field, legacy,
                                   vocabulary_url, published_codes, published_values) {
  text[trim_vocabulary_text(text) %in% ""] <- NA_character_
  text <- dplyr::coalesce(text, label)
  label_title <- remove_vocabulary_notation(label, notation)
  title_start <- paste0(label_title, " ")
  has_field_heading <- !is.na(field) & startsWith(label_title, paste0(field, " "))

  repeat {
    # Cached values may already have the current code followed by a stale one.
    has_current <- has_vocabulary_notation(text, notation)
    saved <- remove_vocabulary_notation(text, notation)
    saved_prefix <- vocabulary_number_prefix(saved)
    saved_code <- vocabulary_prefix_code(saved_prefix)
    title <- vocabulary_label_without_number(saved, saved_prefix)
    field_title <- paste(field, title)
    same_title <- title == label_title | (!is.na(field) & field_title == label_title)
    unnumbered_title <- saved == label_title | (!is.na(field) & paste(field, saved) == label_title)
    candidate <- paste(vocabulary_url, saved_code, sep = "\n")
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
    # A published code before the field heading is evidence of a stale prefix.
    # A number before an ordinary title can be part of the text (e.g. "4 Farben").
    stale_before_heading <- known_stale & has_field_heading
    same_title <- same_title & (!has_current | marked | stale_before_heading)
    extended_title <- !is.na(label_title) & nzchar(label_title) &
      (startsWith(title, title_start) | (!is.na(field) & startsWith(field_title, title_start)))
    legacy_mismatch <- legacy & !has_current & !is.na(vocabulary_label_number(notation)) &
      !is.na(vocabulary_label_number(text)) & !startsWith(trim_vocabulary_text(text), label)

    # Stripping an explicit stale prefix can reveal another one. Recheck until the text stabilizes.
    repaired <- dplyr::case_when(
      unnumbered_title ~ text,
      same_title | copied_title | code_only | legacy_mismatch ~ dplyr::coalesce(label, dplyr::na_if(title, "")),
      (known_stale & braced) | (other_code & (colon | stale_before_heading) & extended_title) ~ title,
      .default = text
    )
    unnumbered <- !has_vocabulary_notation(repaired, notation)
    repaired[unnumbered] <- dplyr::if_else(is.na(repaired[unnumbered]), notation[unnumbered],
                                          paste(notation[unnumbered], trim_vocabulary_text(repaired[unnumbered])))
    if (identical(repaired, text)) {
      return(repaired)
    }
    text <- repaired
  }
}

add_vocabulary_notations <- function(units) {
  columns <- intersect(c("unit_profiles", "items_profiles"), names(units))
  profiles <- unlist(units[columns], recursive = FALSE, use.names = FALSE)
  value_ids <- unique(unlist(lapply(profiles, vocabulary_value_ids), use.names = FALSE))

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
      matches <- match(vocabulary_value_ids(profile), vocabulary$id)
      notation <- vocabulary$notation[matches]
      annotation_labels <- vocabulary_annotation_labels(profile)
      checked <- !is.na(annotation_labels) & !is.na(matches)
      if (any(checked)) {
        confirmed <- which(checked & trim_vocabulary_text(profile$value_text) == notation)
        profile$value_text[confirmed] <- annotation_labels[confirmed]
        profile$value_is_annotation[confirmed] <- FALSE
        profile$value_annotation_label[checked] <- NA_character_
      }

      legacy <- is_educational_standard_field(profile$profile_name)
      # Some older standards have a number in the label but no SKOS notation.
      notation[legacy] <- dplyr::coalesce(notation[legacy], vocabulary$label_number[matches[legacy]])
      rows <- which(!is.na(notation) & vocabulary_annotation_flags(profile) %in% FALSE)
      if (length(rows) == 0L) {
        return(profile)
      }

      if (!tibble::has_name(profile, "value_resolved_notation")) {
        profile$value_resolved_notation <- NA_character_
      }
      matched <- matches[rows]
      labels <- vocabulary$label[matched]
      text <- profile$value_text[rows]
      previous_notation <- profile$value_resolved_notation[rows]
      current_notation <- notation[rows]
      # Use the previously resolved code when a vocabulary renumbers a concept.
      longer_current_prefix <- has_vocabulary_notation(text, current_notation) &
        nchar(current_notation) > nchar(previous_notation)
      renumbered <- which(previous_notation != current_notation & has_vocabulary_notation(text, previous_notation) &
                            !longer_current_prefix & !((trim_vocabulary_text(text) == labels) %in% TRUE))
      text[renumbered] <- remove_vocabulary_notation(text[renumbered], previous_notation[renumbered])
      profile$value_text[rows] <- repair_vocabulary_text(
        text = text,
        label = labels,
        notation = current_notation,
        field = stringr::str_replace_all(profile$profile_name[rows], "_", " "),
        legacy = legacy[rows],
        vocabulary_url = vocabulary$vocabulary_url[matched],
        published_codes = published_codes,
        published_values = published_values
      )
      profile$value_resolved_notation[rows] <- current_notation
      profile
    })
  }

  units
}
