str_replacements <- "[-:/ \\*]+"
str_removals <- "[\\(\\)]"

read_text_value <- function(texts, preferred_lang = "de") {
  if (is.null(texts) || length(texts) == 0) {
    return(NA_character_)
  }

  if (!is.list(texts)) {
    return(as.character(texts[[1]]))
  }

  if (!is.null(names(texts)) && "value" %in% names(texts)) {
    value <- purrr::pluck(texts, "value", .default = NA_character_)
    if (is.null(value) || length(value) == 0) {
      return(NA_character_)
    }

    return(as.character(value[[1]]))
  }

  values <- purrr::map_chr(texts, function(x) {
    value <- purrr::pluck(x, "value", .default = NA_character_)
    if (is.null(value) || length(value) == 0) {
      NA_character_
    } else {
      as.character(value[[1]])
    }
  })

  langs <- purrr::map_chr(texts, function(x) {
    lang <- purrr::pluck(x, "lang", .default = NA_character_)
    if (is.null(lang) || length(lang) == 0) {
      NA_character_
    } else {
      as.character(lang[[1]])
    }
  })

  lang_match <- which(langs == preferred_lang & !is.na(values))
  if (length(lang_match) > 0) {
    return(values[[lang_match[[1]]]])
  }

  first_value <- which(!is.na(values))
  if (length(first_value) > 0) {
    return(values[[first_value[[1]]]])
  }

  NA_character_
}

read_scalar_character <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  as.character(x[[1]])
}

read_scalar_logical <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA)
  }

  as.logical(x[[1]])
}

read_scalar_integer <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_integer_)
  }

  suppressWarnings(as.integer(x[[1]]))
}

coalesce_character <- function(...) {
  values <- list(...)
  for (value in values) {
    if (!is.null(value) && length(value) > 0 && !is.na(value[[1]])) {
      return(as.character(value[[1]]))
    }
  }

  NA_character_
}

clean_profile_name <- function(label, id = NA_character_) {
  name <- coalesce_character(read_text_value(label), read_scalar_character(id))

  if (is.na(name)) {
    return(NA_character_)
  }

  stringr::str_replace_all(name, str_replacements, "_") %>%
    stringr::str_remove_all(str_removals)
}

is_simple_metadata_value <- function(value) {
  is.list(value) &&
    !is.null(names(value)) &&
    any(c("raw", "asText") %in% names(value))
}

is_language_coded_texts <- function(value) {
  is.list(value) &&
    length(value) > 0 &&
    is.null(names(value)) &&
    all(purrr::map_lgl(value, function(x) {
      is.list(x) && "value" %in% names(x) && !("id" %in% names(x))
    }))
}

is_vocabulary_entries <- function(value) {
  is.list(value) &&
    length(value) > 0 &&
    is.null(names(value)) &&
    all(purrr::map_lgl(value, function(x) is.list(x) && "id" %in% names(x)))
}

read_legacy_vocabulary_texts <- function(texts, value_count) {
  if (value_count == 1L) {
    return(read_text_value(texts))
  }

  if (!is_language_coded_texts(texts)) {
    return(rep(NA_character_, value_count))
  }

  languages <- purrr::map_chr(texts, function(text) read_scalar_character(text$lang))
  texts_by_language <- split(
    purrr::map_chr(texts, read_text_value),
    factor(languages, levels = unique(languages))
  )
  # A legacy text can be assigned by position only with one text per ID.
  complete <- texts_by_language[lengths(texts_by_language) == value_count]
  if (length(complete) == 0L) {
    return(rep(NA_character_, value_count))
  }

  purrr::pluck(complete, "de", .default = complete[[1]])
}

read_entry_values <- function(entry) {
  value <- purrr::pluck(entry, "value", .default = NULL)
  legacy_texts <- purrr::pluck(entry, "valueAsText", .default = NULL)

  if (is_vocabulary_entries(value)) {
    vocabulary_texts <- read_legacy_vocabulary_texts(legacy_texts, length(value))
    return(purrr::map_dfr(seq_along(value), function(i) {
      x <- value[[i]]
      label <- read_text_value(x[["label"]])
      if (is.na(metadata_text(label))) label <- read_text_value(x[["text"]])
      annotation <- read_text_value(x[["annotation"]])
      display <- vocabulary_texts[[i]]
      text <- dplyr::coalesce(metadata_text(display), metadata_text(label))
      annotation_only <- !is.na(metadata_text(annotation)) &&
        isTRUE(metadata_text(display) == metadata_text(annotation)) &&
        !isTRUE(metadata_text(label) == metadata_text(annotation))
      if (annotation_only) text <- metadata_text(label)
      tibble::tibble(
        value_id = read_scalar_character(purrr::pluck(x, "id", .default = NA_character_)),
        value_index = as.integer(i),
        value_text = text,
        value_saved_label = label,
        value_raw_annotation = annotation,
        value_saved_display = display,
        value_annotation = annotation,
        annotation_status = if (is.na(metadata_text(annotation))) "none" else "ambiguous",
        value_notation = NA_character_,
        value_status = "unresolved",
        # Keep the whole multilingual selection and entry display. A display
        # list with the wrong cardinality cannot be assigned to individual IDs.
        value_source = list(list(
          origin = "studio", selection = x, entry_display = legacy_texts,
          display_index = as.integer(i), display = display
        ))
      )
    }))
  }

  value_as_text <- read_text_value(legacy_texts)

  text <- if (is.null(value) || length(value) == 0) {
    value_as_text
  } else if (is_simple_metadata_value(value)) {
    coalesce_character(
        value_as_text,
        read_text_value(purrr::pluck(value, "asText", .default = NULL)),
        read_scalar_character(purrr::pluck(value, "raw", .default = NA_character_))
    )
  } else if (is_language_coded_texts(value)) {
    coalesce_character(value_as_text, read_text_value(value))
  } else {
    coalesce_character(value_as_text, read_scalar_character(value))
  }

  tibble::tibble(
    value_id = NA_character_,
    value_index = 1L,
    value_text = text,
    value_saved_label = NA_character_,
    value_raw_annotation = NA_character_,
    value_saved_display = value_as_text,
    value_annotation = NA_character_,
    annotation_status = "none",
    value_notation = NA_character_,
    value_status = "scalar",
    value_source = list(list(origin = "studio", value = value, entry_display = legacy_texts))
  )
}

empty_unit_profiles <- function() {
  tibble::tibble(
    profile_id = NA_character_,
    profile_is_current = NA,
    profile_order = NA_integer_,
    profile_entry_id = NA_character_,
    profile_name = NA_character_
  ) %>%
    dplyr::bind_cols(read_entry_values(list()))
}

empty_items_profiles <- function() {
  empty_unit_profiles() %>%
    dplyr::mutate(item_no = NA_integer_, .before = 1L)
}

read_profile_entries <- function(profile) {
  entries <- purrr::pluck(profile, "entries", .default = list())

  if (is.null(entries) || length(entries) == 0) {
    return(tibble::tibble())
  }

  profile_id <- purrr::pluck(profile, "profileId", .default = NA_character_)
  profile_is_current <- purrr::pluck(profile, "isCurrent", .default = NA)
  profile_order <- purrr::pluck(profile, "order", .default = NA_integer_)

  if (is.null(profile_id) || length(profile_id) == 0) {
    profile_id <- NA_character_
  }
  if (is.null(profile_is_current) || length(profile_is_current) == 0) {
    profile_is_current <- NA
  }
  if (is.null(profile_order) || length(profile_order) == 0) {
    profile_order <- NA_integer_
  }

  entries %>%
    purrr::map(function(x) {
      read_entry_values(x) %>%
        dplyr::mutate(
          profile_entry_id = read_scalar_character(x[["id"]]),
          profile_name = clean_profile_name(
            purrr::pluck(x, "label", .default = NULL),
            purrr::pluck(x, "id", .default = NA_character_)
          ),
          .before = "value_id"
        )
    }) %>%
    purrr::reduce(dplyr::bind_rows, .init = tibble::tibble()) %>%
    dplyr::mutate(
      profile_id = as.character(profile_id[[1]]),
      profile_is_current = read_scalar_logical(profile_is_current),
      profile_order = read_scalar_integer(profile_order),
      .before = "profile_name"
    )
}

prepare_metadata <- function(unit_metadata) {
  # Unit metadata
  unit_profiles <- read_unit_profiles(unit_metadata)
  items_profiles <- read_items_profiles(unit_metadata)
  items_list <- read_items_list(unit_metadata)

  tibble::tibble(
    unit_profiles = list(unit_profiles),
    items_list = list(items_list),
    items_profiles = list(items_profiles),
  )
}

read_unit_profiles <- function(unit_metadata) {
  if (!is.null(unit_metadata$profiles) && length(unit_metadata$profiles) > 0) {
    unit_profiles_prep <-
      unit_metadata$profiles %>%
      purrr::map(read_profile_entries) %>%
      purrr::reduce(dplyr::bind_rows, .init = tibble::tibble())

    if (nrow(unit_profiles_prep) == 0) {
      return(empty_unit_profiles())
    }

    unit_profiles <- unit_profiles_prep
  } else {
    unit_profiles <- empty_unit_profiles()
  }

  return(unit_profiles)
}

read_items_profiles <- function(unit_metadata) {
  items_profiles <- empty_items_profiles()

  if (is.null(unit_metadata$items) || length(purrr::compact(unit_metadata$items)) == 0) {
    return(items_profiles)
  }

  items_profiles_prep <-
    purrr::map2(unit_metadata$items, seq_along(unit_metadata$items), function(x, item) {
      profiles <- purrr::pluck(x, "profiles", .default = NULL)
      if (is.null(profiles) || length(purrr::compact(profiles)) == 0) {
        profiles <- purrr::pluck(x, "metadata", .default = NULL)
      }

      profile_rows <- profiles %>%
        purrr::map(read_profile_entries) %>%
        purrr::reduce(dplyr::bind_rows, .init = tibble::tibble())

      if (nrow(profile_rows) == 0) {
        return(profile_rows)
      }

      profile_rows %>%
        dplyr::mutate(item_no = as.integer(item), .before = "profile_id")
    }) %>%
    purrr::reduce(dplyr::bind_rows, .init = tibble::tibble())

  if (nrow(items_profiles_prep) == 0) {
    return(items_profiles)
  }

  items_profiles <- items_profiles_prep

  return(items_profiles)
}

read_item_character_column <- function(data, cols) {
  present_cols <- intersect(cols, names(data))
  if (length(present_cols) == 0) {
    return(rep(NA_character_, nrow(data)))
  }

  values <- purrr::map(present_cols, function(col) {
    x <- data[[col]]
    if (is.list(x) && !is.data.frame(x)) {
      return(purrr::map_chr(x, read_scalar_character))
    }

    as.character(x)
  })

  dplyr::coalesce(!!! values)
}

read_item_integer_column <- function(data, cols) {
  suppressWarnings(as.integer(read_item_character_column(data, cols)))
}

read_item_numeric_column <- function(data, cols) {
  suppressWarnings(as.numeric(read_item_character_column(data, cols)))
}

read_items_list <- function(unit_metadata) {
  if (!is.null(unit_metadata$items) && length(purrr::compact(unit_metadata$items)) != 0) {
    items_raw <-
      unit_metadata$items %>%
      purrr::map(function(x) {
        purrr::discard(x, .p = names(x) %in% c("profiles", "metadata")) %>%
          purrr::map(function(x) if (is.null(x)) NA else x) %>%
          tibble::as_tibble()
      }) %>%
      tibble::enframe(name = "item_no") %>%
      dplyr::mutate(item_no = dplyr::row_number()) %>%
      tidyr::unnest(value)

    items_list <- tibble::tibble(
      item_no = as.integer(items_raw$item_no),
      item_id = read_item_character_column(items_raw, "id"),
      variable_id = read_item_character_column(items_raw, c("sourceVariableId", "variableId")),
      variable_ref = read_item_character_column(items_raw, c("sourceVariableUuid", "variableReadOnlyId"))
    )

    optional_item_columns <- list(
      item_uuid = read_item_character_column(items_raw, "uuid"),
      item_order = read_item_numeric_column(items_raw, "order"),
      item_description = read_item_character_column(items_raw, "description"),
      item_created = read_item_character_column(items_raw, "createdAt"),
      item_changed = read_item_character_column(items_raw, "changedAt")
    )

    for (col in names(optional_item_columns)) {
      values <- optional_item_columns[[col]]
      if (any(!is.na(values))) {
        items_list[[col]] <- values
      }
    }

    items_list <- items_list %>%
      dplyr::select(dplyr::any_of(c(
        "item_uuid",
        "item_no",
        "item_id",
        "variable_id",
        "variable_ref",
        "item_order",
        "item_description",
        "item_created",
        "item_changed"
      )))

    if (nrow(items_list) == 0) {
      items_list <-
        tibble::tibble(
          item_no = NA_integer_,
          item_id = NA_character_,
          variable_id = NA_character_
        )
    }
  } else {
    items_list <-
      tibble::tibble(
        item_no = NA_integer_,
        item_id = NA_character_,
        variable_id = NA_character_
      )
  }

  return(items_list)
}
