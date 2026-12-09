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

has_marked_vocabulary_notation <- function(text, notation) {
  text <- trim_vocabulary_text(text)
  notation <- trim_vocabulary_text(notation)
  separator <- substring(text, nchar(notation) + 1L, nchar(notation) + 1L)
  has_vocabulary_notation(text, notation) &
    (startsWith(text, paste0("{", notation, "}")) | separator %in% c(":", "."))
}

read_vocabulary_notations <- function(url) {
  tryCatch({
    vocabulary <- prepare_profile_list(url, timeout = 10)
    labels <- rep_len(as.character(vocabulary[["prefLabel.de"]]), nrow(vocabulary))
    notation <- rep_len(as.character(vocabulary[["notation"]]), nrow(vocabulary))
    notation <- dplyr::na_if(trim_vocabulary_text(notation), "")

    tibble::tibble(
      id = as.character(vocabulary[["id"]]),
      label = dplyr::na_if(trim_vocabulary_text(labels), ""),
      notation = notation,
      notations = rlang::`%||%`(vocabulary[["notations"]], as.list(notation)),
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
  flags <- vocabulary_annotation_flags(profile)
  can_resolve <- !is.na(flags) & (!flags | !is.na(vocabulary_annotation_labels(profile)))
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

  vocabulary <- vocabulary %>%
    dplyr::mutate(
      label_notation = matching_vocabulary_notation(.data$label, .data$notations),
      title = remove_vocabulary_notation(.data$label, .data$label_notation)
    )
  published_aliases <- vocabulary %>%
    tidyr::unnest_longer("notations", values_to = "code") %>%
    dplyr::filter(!is.na(.data$code))
  published_codes <- paste(published_aliases$vocabulary_url, published_aliases$code, sep = "\n")
  titled <- !is.na(published_aliases$title)
  published_values <- paste(published_codes[titled], published_aliases$title[titled], sep = "\n")

  for (column in columns) {
    units[[column]] <- lapply(units[[column]], resolve_profile_notations, vocabulary = vocabulary,
                              published_codes = published_codes, published_values = published_values)
  }
  units
}

resolve_profile_notations <- function(profile, vocabulary, published_codes, published_values) {
  matches <- match(vocabulary_value_ids(profile), vocabulary$id)
  if (all(is.na(matches))) {
    return(profile)
  }

  notation <- dplyr::coalesce(vocabulary$label_notation[matches], vocabulary$notation[matches])
  codes <- vocabulary$notations[matches]
  legacy <- is_educational_standard_field(profile$profile_name)
  # Some older standards have a number in the label but no SKOS notation.
  uses_label_number <- legacy & is.na(notation)
  notation[uses_label_number] <- vocabulary$label_number[matches[uses_label_number]]
  codes[uses_label_number] <- as.list(notation[uses_label_number])

  annotation_labels <- vocabulary_annotation_labels(profile)
  checked <- !is.na(annotation_labels) & !is.na(matches)
  if (any(checked)) {
    annotation <- trim_vocabulary_text(dplyr::coalesce(
      rlang::`%||%`(profile[["value_raw_annotation"]], NA_character_), profile$value_text
    ))
    confirmed <- checked & ((annotation == notation) %in% TRUE)
    multiple_codes <- which(checked & !is.na(annotation) & lengths(codes) > 1L)
    confirmed[multiple_codes] <- purrr::map2_lgl(annotation[multiple_codes], codes[multiple_codes], `%in%`)

    # A marked saved display for the same concept can establish the former code.
    # A plain display plus a number remains compatible with a manual note.
    saved_title <- remove_vocabulary_notation(
      rlang::`%||%`(profile[["value_saved_label"]], NA_character_), annotation
    )
    display_title <- remove_vocabulary_notation(annotation_labels, annotation)
    old_code <- paste(vocabulary$vocabulary_url[matches], annotation, sep = "\n")
    code_prefix <- vocabulary_prefix_code(vocabulary_number_prefix(annotation))
    looks_like_code <- code_prefix == annotation |
      stringr::str_detect(annotation, "^[[:upper:]](?:[[:upper:][:digit:]]|[-_. ][[:upper:][:digit:]])*$")
    stale <- which(checked & !confirmed & !is.na(notation) &
                     looks_like_code &
                     has_marked_vocabulary_notation(annotation_labels, annotation) &
                     display_title == saved_title & display_title == vocabulary$title[matches] &
                     !old_code %in% published_codes)

    notation[confirmed] <- annotation[confirmed]
    profile$value_text[confirmed] <- annotation_labels[confirmed]
    profile$value_text[stale] <- display_title[stale]
    resolved <- c(which(confirmed), stale)
    profile$value_is_annotation[resolved] <- FALSE
    # Unconfirmed displays may match a notation added in a later vocabulary revision.
    profile$value_annotation_label[resolved] <- NA_character_
  }

  rows <- which(!is.na(notation) & vocabulary_annotation_flags(profile) %in% FALSE)
  if (length(rows) == 0L) {
    return(profile)
  }

  if (!tibble::has_name(profile, "value_resolved_notation")) {
    profile$value_resolved_notation <- NA_character_
  }
  matched <- matches[rows]
  text <- profile$value_text[rows]
  previous_notation <- profile$value_resolved_notation[rows]
  displayed_notation <- matching_vocabulary_notation(text, codes[rows])
  current_notation <- dplyr::coalesce(displayed_notation, notation[rows])
  # Use the previously resolved code when a vocabulary renumbers a concept.
  longer_current_prefix <- has_vocabulary_notation(text, current_notation) &
    nchar(current_notation) > nchar(previous_notation)
  renumbered <- which(previous_notation != current_notation & has_vocabulary_notation(text, previous_notation) &
                        !longer_current_prefix & !((trim_vocabulary_text(text) == vocabulary$label[matched]) %in% TRUE))
  text[renumbered] <- remove_vocabulary_notation(text[renumbered], previous_notation[renumbered])
  current_notation[renumbered] <- dplyr::coalesce(
    matching_vocabulary_notation(text[renumbered], codes[rows[renumbered]]), current_notation[renumbered]
  )
  labels <- vocabulary$label[matched]
  other_label_notation <- which(vocabulary$label_notation[matched] != current_notation)
  labels[other_label_notation] <- vocabulary$title[matched[other_label_notation]]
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
}
