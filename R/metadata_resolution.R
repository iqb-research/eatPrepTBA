# Pure metadata interpretation. Network access and snapshot selection live in
# metadata_snapshot.R; generated display text is never used as new evidence.
metadata_text <- function(x) {
  x <- trimws(as.character(x), whitespace = "[\\h\\v]")
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

metadata_vocabulary_url <- function(id) {
  stringr::str_match(
    id,
    "^(https://w3id\\.org/iqb/v[0-9]+/[[:alnum:]_-]+)/[[:alnum:]_-][[:alnum:]._-]*$"
  )[, 2L]
}

metadata_has_notation <- function(text, notation) {
  text <- metadata_text(text)
  notation <- metadata_text(notation)
  n <- max(length(text), length(notation))
  if (!n) return(logical())
  text <- rep_len(text, n)
  notation <- rep_len(notation, n)
  found <- rep(FALSE, n)
  valid <- which(!is.na(text) & !is.na(notation))
  for (i in valid) {
    prefixes <- c(notation[[i]], paste0("{", notation[[i]], "}"))
    found[[i]] <- any(vapply(prefixes, function(prefix) {
      startsWith(text[[i]], prefix) &&
        grepl("^(?:$|[\\h\\v]|:(?![0-9])|\\.(?=[\\h\\v]|$))",
              substring(text[[i]], nchar(prefix) + 1L), perl = TRUE)
    }, logical(1)))
  }
  found
}

metadata_remove_notation <- function(text, notation) {
  text <- metadata_text(text)
  notation <- rep_len(metadata_text(notation), length(text))
  matched <- which(metadata_has_notation(text, notation))
  for (i in matched) {
    braced <- startsWith(text[[i]], paste0("{", notation[[i]], "}"))
    remainder <- substring(text[[i]], nchar(notation[[i]]) + 2L * braced + 1L)
    text[[i]] <- metadata_text(sub("^[.:]", "", remainder))
  }
  text
}

metadata_matching_notation <- function(text, codes) {
  codes <- sort(unique(stats::na.omit(metadata_text(codes))), method = "radix")
  matches <- codes[metadata_has_notation(text, codes)]
  if (!length(matches)) return(NA_character_)
  matches[[which.max(nchar(matches))]]
}

metadata_compose_value <- function(label, notation) {
  label <- metadata_text(label)
  notation <- metadata_text(notation)
  n <- max(length(label), length(notation))
  if (!n) return(character())
  label <- rep_len(label, n)
  notation <- rep_len(notation, n)
  dplyr::case_when(
    is.na(notation) ~ label,
    is.na(label) ~ notation,
    .default = paste(notation, label)
  )
}

format_metadata_value <- function(label, notation) {
  metadata_compose_value(metadata_remove_notation(label, notation), notation)
}

metadata_concept_values <- function(labels, notations, fields = NA_character_,
                                    annotations = NA_character_, displays = NA_character_) {
  n <- length(labels)
  if (!n) return(tibble::tibble(value_text = character(), value_notation = character()))
  fields <- rep_len(fields, n)
  annotations <- rep_len(metadata_text(annotations), n)
  displays <- rep_len(displays, n)
  notations <- rep_len(notations, n)
  selected <- vapply(seq_len(n), function(i) {
    codes <- sort(unique(stats::na.omit(metadata_text(notations[[i]]))), method = "radix")
    if (!length(codes)) {
      # Only the published label of an educational-standard field provides
      # this legacy fallback. A leading number in an ordinary title is text.
      return(if (is_educational_standard_field(fields[[i]])) {
        educational_standard_number(labels[[i]])
      } else NA_character_)
    }
    if (!is.na(annotations[[i]]) && annotations[[i]] %in% codes) return(annotations[[i]])
    from_display <- metadata_matching_notation(displays[[i]], codes)
    if (!is.na(from_display)) return(from_display)
    from_label <- metadata_matching_notation(labels[[i]], codes)
    if (!is.na(from_label)) return(from_label)
    codes[[1L]]
  }, character(1))
  # A label may display an alias other than the one selected for this row.
  label_codes <- vapply(seq_len(n), function(i) {
    metadata_matching_notation(labels[[i]], c(notations[[i]], selected[[i]]))
  }, character(1))
  titles <- metadata_remove_notation(labels, label_codes)
  tibble::tibble(value_text = metadata_compose_value(titles, selected), value_notation = selected)
}

normalize_metadata_rows <- function(profile) {
  if (!is.data.frame(profile)) return(profile)
  n <- nrow(profile)
  defaults <- list(
    profile_id = NA_character_, profile_entry_id = NA_character_,
    value_id = NA_character_, value_text = NA_character_, value_index = NA_integer_,
    value_saved_label = NA_character_, value_raw_annotation = NA_character_,
    value_saved_display = NA_character_, value_annotation = NA_character_,
    annotation_status = "none", value_notation = NA_character_, value_status = "unresolved"
  )
  for (field in names(defaults)) {
    if (!field %in% names(profile)) profile[[field]] <- rep(defaults[[field]], n)
  }
  if (!"value_source" %in% names(profile)) profile$value_source <- vector("list", n)
  missing_source <- which(vapply(profile$value_source, function(source) {
    !length(source) || (is.atomic(source) && length(source) == 1L && is.na(source))
  }, logical(1)))
  if (length(missing_source)) {
    # Old exported tables can lack both raw data and field identities. Preserve
    # what they actually contain, without pretending a display is a raw label.
    # bind_rows() can combine old and current rows, leaving NULL sources only
    # on the old rows. Adapt those rows individually and retain known sources.
    missing_display <- missing_source[is.na(profile$value_saved_display[missing_source])]
    profile$value_saved_display[missing_display] <- profile$value_text[missing_display]
    profile$value_source[missing_source] <- lapply(missing_source, function(i) list(
      origin = "legacy_cache", display = profile$value_saved_display[[i]],
      label = profile$value_saved_label[[i]], annotation = profile$value_raw_annotation[[i]]
    ))
  }
  profile
}

metadata_saved_values <- function(profile) {
  display <- metadata_text(profile$value_saved_display)
  label <- metadata_text(profile$value_saved_label)
  annotation <- metadata_text(profile$value_raw_annotation)
  text <- dplyr::coalesce(display, label)
  annotation_only <- !is.na(annotation) & (display == annotation) %in% TRUE &
    !((label == annotation) %in% TRUE)
  text[annotation_only] <- label[annotation_only]
  # Marked displays establish their saved formatting, not that an annotation
  # was a human note or a currently published code.
  marked <- which(!is.na(display) & !is.na(label) & !is.na(annotation) &
                    metadata_has_notation(display, annotation) &
                    (startsWith(display, paste0("{", annotation, "}")) |
                       startsWith(display, paste0(annotation, ":")) |
                       startsWith(display, paste0(annotation, "."))))
  if (length(marked)) {
    same_title <- metadata_remove_notation(display[marked], annotation[marked]) == label[marked]
    confirmed_display <- marked[which(same_title)]
    text[confirmed_display] <- format_metadata_value(label[confirmed_display], annotation[confirmed_display])
  }
  text
}

resolve_metadata_profiles <- function(units, snapshot) {
  columns <- intersect(c("unit_profiles", "items_profiles"), names(units))
  vocabularies <- rlang::`%||%`(snapshot$vocabularies, list())
  definitions <- rlang::`%||%`(snapshot$profiles, list())
  resource_urls <- unique(c(names(vocabularies), unlist(lapply(definitions, function(fields) {
    if (is.data.frame(fields)) fields$vocabulary_url else NULL
  }), use.names = FALSE)))
  # Normalize distinct resources once; query values and fragments are not paths.
  canonical_urls <- stats::setNames(canonical_vocabulary_url(resource_urls), resource_urls)
  loaded_urls <- unname(canonical_urls[names(vocabularies)])
  vocabulary <- dplyr::bind_rows(vocabularies, .id = ".vocabulary_url")
  concept_index <- if (nrow(vocabulary)) {
    vocabulary$.vocabulary_url <- unname(canonical_urls[vocabulary$.vocabulary_url])
    split(seq_len(nrow(vocabulary)), vocabulary$id)
  } else list()
  # Repeated selections share formatting work only within this fixed snapshot.
  # Original values and resolution statuses remain specific to each source row.
  concept_values <- new.env(hash = TRUE, parent = emptyenv())
  settings <- attr(units, "ws_settings")
  for (column in columns) {
    md_profile <- if (column == "unit_profiles") "unit_md_profile" else "item_md_profile"
    units[[column]] <- lapply(seq_along(units[[column]]), function(unit_row) {
      profile <- normalize_metadata_rows(units[[column]][[unit_row]])
      if (!is.data.frame(profile) || !nrow(profile)) return(profile)
      n <- nrow(profile)
      field_url <- rep(NA_character_, n)
      expected_profile <- NA_character_
      if (is.data.frame(settings) && all(c("ws_id", md_profile) %in% names(settings)) &&
          "ws_id" %in% names(units)) {
        expected <- unique(as.character(settings[[md_profile]][settings$ws_id == units$ws_id[[unit_row]]]))
        expected <- expected[!is.na(expected)]
        if (length(expected) == 1L) expected_profile <- expected
      }
      profiles_to_match <- dplyr::coalesce(profile$profile_id, expected_profile)
      for (url in unique(profiles_to_match[!is.na(profiles_to_match)])) {
        fields <- definitions[[url]]
        if (!is.data.frame(fields)) next
        rows <- which(profiles_to_match == url)
        matched <- match(profile$profile_entry_id[rows], fields$profile_entry_id)
        # Older tables have no field ID. A unique name is the only permitted
        # compatibility lookup; collisions must remain unresolved.
        legacy <- which(is.na(profile$profile_entry_id[rows]))
        if (length(legacy) && "profile_name" %in% names(fields)) {
          unique_names <- !duplicated(fields$profile_name) & !duplicated(fields$profile_name, fromLast = TRUE)
          name_match <- match(profile$profile_name[rows[legacy]], fields$profile_name)
          name_match[!unique_names[name_match] %in% TRUE] <- NA_integer_
          matched[legacy] <- name_match
        }
        found <- which(!is.na(matched))
        if (!length(found)) next
        at <- rows[found]
        field_at <- matched[found]
        profile$profile_entry_id[at] <- fields$profile_entry_id[field_at]
        profile$profile_name[at] <- fields$profile_name[field_at]
        field_url[at] <- unname(canonical_urls[fields$vocabulary_url[field_at]])
      }
      selected <- which(!is.na(profile$value_id) & nzchar(profile$value_id))
      if (!length(selected)) return(profile)
      saved_values <- metadata_saved_values(profile)
      profile$value_text[selected] <- saved_values[selected]
      profile$value_notation[selected] <- NA_character_
      profile$value_annotation[selected] <- profile$value_raw_annotation[selected]
      profile$annotation_status[selected] <- ifelse(
        is.na(metadata_text(profile$value_raw_annotation[selected])), "none", "ambiguous"
      )
      profile$value_status[selected] <- "unavailable"
      for (i in selected) {
        candidates <- concept_index[[profile$value_id[[i]]]]
        url <- field_url[[i]]
        if (!is.na(url)) {
          candidates <- candidates[vocabulary$.vocabulary_url[candidates] == url]
        }
        available <- if (!is.na(url)) url %in% loaded_urls else {
          inferred <- metadata_vocabulary_url(profile$value_id[[i]])
          !is.na(inferred) && inferred %in% loaded_urls
        }
        if (!length(candidates)) {
          if (available) profile$value_status[[i]] <- "concept_missing"
          next
        }
        if (length(candidates) > 1L) {
          descriptions <- vocabulary[candidates, c("label", "notations")]
          if (nrow(dplyr::distinct(descriptions)) != 1L) {
            profile$value_status[[i]] <- "ambiguous"
            next
          }
        }
        candidate <- candidates[[1L]]
        value_key <- digest::digest(list(
          candidate, profile$profile_name[[i]], profile$value_raw_annotation[[i]],
          profile$value_saved_display[[i]]
        ), algo = "sha256")
        concept <- concept_values[[value_key]]
        if (is.null(concept)) {
          concept <- metadata_concept_values(
            vocabulary$label[candidate], vocabulary$notations[candidate],
            fields = profile$profile_name[[i]], annotations = profile$value_raw_annotation[[i]],
            displays = profile$value_saved_display[[i]]
          )
          concept_values[[value_key]] <- concept
        }
        # A published blank label has no current title. Keep a saved title,
        # but never restore a previous generated code from value_text.
        if (is.na(metadata_text(vocabulary$label[[candidate]]))) {
          # The display fallback is source-derived and excludes annotation-only
          # text. Strip one confirmed current alias, even if another was chosen.
          saved_title <- dplyr::coalesce(metadata_text(profile$value_saved_label[[i]]), saved_values[[i]])
          saved_code <- metadata_matching_notation(saved_title, vocabulary$notations[[candidate]])
          concept$value_text <- metadata_compose_value(
            metadata_remove_notation(saved_title, saved_code), concept$value_notation
          )
        }
        profile$value_text[[i]] <- concept$value_text
        profile$value_notation[[i]] <- concept$value_notation
        profile$value_status[[i]] <- if (is.na(metadata_text(vocabulary$label[[candidate]]))) {
          "label_missing"
        } else "resolved"
        annotation <- metadata_text(profile$value_raw_annotation[[i]])
        if (!is.na(annotation) && annotation %in% c(vocabulary$notations[[candidate]], concept$value_notation)) {
          profile$annotation_status[[i]] <- "notation"
          profile$value_annotation[[i]] <- NA_character_
        }
      }
      profile
    })
  }
  units
}
