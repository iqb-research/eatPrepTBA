#' Add metadata to units
#'
#' @param units Tibble holding units retrieved from [get_units()].
#'
#' @description
#' Adds unit and item metadata using the same vocabulary snapshot as [get_units()].
#' Only filtering or `add_coding_scheme()` should be applied before this operation.
#' Published vocabulary labels and codes determine the displayed `Code Title`.
#' Original values, annotations and resolution statuses remain available in the
#' `unit_metadata_details` and `item_metadata_details` list-columns.
#' Fields remain list-columns if any selected workspace profile permits multiple
#' values. Field names that would collide are qualified with stable field IDs.
#' A complete compatible snapshot is reused without another request. If one must
#' be loaded, all required resources must succeed, or a complete previous snapshot
#' is used with a warning. Without either, the operation fails without a partial result.
#'
#' @return A tibble with `unit_metadata`, `item_metadata`, and corresponding
#'   `*_metadata_details` list-columns. [extract_metadata()] returns the field
#'   definitions and factor levels for these displayed values.
#' @export
add_metadata <- function(units) {
  cli_setting()
  checkmate::assert_tibble(units)
  assert_cols(units, c("ws_id", "unit_id"), "units")
  prepared <- c("unit_metadata", "item_metadata", "unit_metadata_details", "item_metadata_details")
  if (all(prepared %in% names(units)) &&
      !any(c("unit_profiles", "items_profiles") %in% names(units)) &&
      !is.null(attr(units, "unit_md_profile")) && !is.null(attr(units, "item_md_profile"))) {
    # Never reinterpret an exported display table as a raw Studio payload.
    if (!nrow(units) || metadata_snapshot_compatible(attr(units, "metadata_snapshot"), units,
                                                    attr(units, "ws_settings"))) return(units)
    cli::cli_abort("Prepared metadata has no complete compatible snapshot. Retrieve the units again with {.fn get_units}.")
  }
  settings <- attr(units, "ws_settings")
  if (is.null(settings) || !"ws_id" %in% names(settings)) {
    cli::cli_abort("The units have no workspace metadata settings. Retrieve them with {.fn get_units} first.")
  }
  settings <- dplyr::distinct(settings[settings$ws_id %in% units$ws_id, , drop = FALSE])
  if (anyDuplicated(settings$ws_id)) {
    cli::cli_abort("Workspace settings contain conflicting rows for the same workspace.")
  }

  # Raw Studio data and prepared output both historically use unit_metadata.
  # Existing profile tables distinguish prepared data from a deferred raw read.
  if (!all(c("unit_profiles", "items_profiles", "items_list") %in% names(units)) &&
      "unit_metadata" %in% names(units)) {
    original_attributes <- attributes(units)
    units <- read_metadata(units)
    for (name in setdiff(names(original_attributes), c("names", "row.names", "class"))) {
      attr(units, name) <- original_attributes[[name]]
    }
  }
  assert_cols(units, c("unit_profiles", "items_profiles", "items_list"), "units")
  attr(units, "ws_settings") <- settings

  snapshot <- attr(units, "metadata_snapshot")
  if (nrow(units) > 0L) {
    if (!metadata_snapshot_compatible(snapshot, units, settings)) {
      snapshot <- load_metadata_snapshot(units, settings, previous = snapshot, strict = TRUE)
    }
    units <- resolve_metadata_profiles(units, snapshot)
  }

  item <- export_metadata_scope(units, settings, snapshot, "item_md_profile", "items_profiles")
  unit <- export_metadata_scope(units, settings, snapshot, "unit_md_profile", "unit_profiles")
  out <- dplyr::select(units, -dplyr::any_of(c("unit_profiles", "items_profiles", "items_list")))
  out$item_metadata <- item$values
  out$unit_metadata <- unit$values
  out$item_metadata_details <- item$details
  out$unit_metadata_details <- unit$details
  attr(out, "ws_settings") <- settings
  attr(out, "item_md_profile") <- item$definitions
  attr(out, "unit_md_profile") <- unit$definitions
  attr(out, "metadata_snapshot") <- snapshot
  cli::cli_alert_success("Added unit and item metadata to {.unit-label units}.")
  out
}

metadata_export_definitions <- function(settings, snapshot, md_profile) {
  empty <- tibble::tibble(
    profile_url = character(), profile_entry_id = character(),
    profile_name = character(), profile_label = character(),
    profile_type = character(), multiple = logical(), vocabulary_url = character()
  )
  urls <- unique(as.character(settings[[md_profile]]))
  urls <- urls[!is.na(urls) & nzchar(urls)]
  definitions <- lapply(urls, function(url) {
    fields <- snapshot$profiles[[url]]
    if (is.null(fields)) cli::cli_abort("Metadata snapshot has no definition for profile {.url {url}}.")
    fields$profile_url <- url
    fields
  })
  out <- dplyr::bind_rows(empty, definitions)
  if (anyDuplicated(out[c("profile_url", "profile_entry_id")])) {
    cli::cli_abort("A metadata profile defines the same field ID more than once.")
  }
  out$profile_output_name <- metadata_output_names(out)
  out
}

metadata_output_names <- function(definitions) {
  base <- as.character(definitions$profile_name)
  if (!length(base)) return(character())
  if (anyNA(base) || any(!nzchar(base))) cli::cli_abort("Metadata fields require nonempty output names.")
  id <- as.character(definitions$profile_entry_id)
  if (anyNA(id) || any(!nzchar(id))) cli::cli_abort("Metadata fields require stable nonempty IDs.")
  identity <- paste(base, id, sep = "\n")
  local_key <- paste(definitions$profile_url, base, sep = "\n")
  collision <- duplicated(local_key) | duplicated(local_key, fromLast = TRUE)
  # Item identities share the table with exported fields and must never be renamed.
  reserved <- c("item_no", "item_id", "item_uuid", "variable_id", "variable_ref",
                "item_order", "item_description", "item_created", "item_changed", ".unit_row")
  needs_id <- base %in% c(base[collision], reserved)
  suffix <- vapply(id, function(value) clean_profile_name(value), character(1))
  out <- ifelse(needs_id, paste0(base, "__", suffix), base)
  # A literal field name can equal a generated name, or IDs can normalize alike.
  # Resolve these cases by the full identity, never by row order.
  repeat {
    conflicting <- names(Filter(function(keys) length(unique(keys)) > 1L, split(identity, out)))
    bad <- out %in% c(conflicting, reserved)
    if (!any(bad)) break
    out[bad] <- paste0(base[bad], "__", suffix[bad], "__",
                       vapply(identity[bad], digest::digest, character(1), algo = "sha256", serialize = FALSE))
  }
  out
}

metadata_scope_rows <- function(units, settings, md_profile, profiles) {
  rows <- dplyr::bind_rows(lapply(seq_len(nrow(units)), function(i) {
    profile <- units[[profiles]][[i]]
    if (is.null(profile) || nrow(profile) == 0L) return(NULL)
    profile$.unit_row <- i
    profile$ws_id <- units$ws_id[i]
    profile$unit_id <- units$unit_id[i]
    profile[[md_profile]] <- if (md_profile %in% names(settings)) {
      as.character(settings[[md_profile]][match(units$ws_id[i], settings$ws_id)])
    } else NA_character_
    profile
  }))
  if (!nrow(rows)) return(rows)
  if (!"profile_entry_id" %in% names(rows)) rows$profile_entry_id <- NA_character_
  rows <- filter_current_metadata_profiles(rows, md_profile,
                                           c(".unit_row", if (profiles == "items_profiles") "item_no"))
  # Empty profile placeholders are not selections.
  rows[!is.na(rows$profile_entry_id) | !is.na(rows$profile_name), , drop = FALSE]
}

metadata_match_fields <- function(rows, definitions, md_profile) {
  if (!nrow(rows)) {
    rows$.field_row <- integer()
    rows$profile_output_name <- character()
    return(rows)
  }
  keys <- paste(definitions$profile_url, definitions$profile_entry_id, sep = "\n")
  row_keys <- paste(rows[[md_profile]], rows$profile_entry_id, sep = "\n")
  matches <- match(row_keys, keys)
  legacy <- which(is.na(rows$profile_entry_id))
  for (i in legacy) {
    candidates <- which(definitions$profile_url == rows[[md_profile]][i] &
                          definitions$profile_name == rows$profile_name[i])
    if (length(candidates) == 1L) {
      matches[i] <- candidates
      rows$profile_entry_id[i] <- definitions$profile_entry_id[candidates]
    }
  }
  configured <- !is.na(rows[[md_profile]]) & nzchar(rows[[md_profile]])
  if (any(is.na(matches) & configured)) {
    i <- which(is.na(matches) & configured)[1L]
    cli::cli_abort(c(
      "Cannot identify metadata field {.val {rows$profile_name[i]}} in profile {.url {rows[[md_profile]][i]}}.",
      "i" = "A stable field ID or one unambiguous legacy name is required. Refresh the Studio metadata."
    ), class = "metadata_field_unresolved")
  }
  rows$.field_row <- matches
  rows$profile_output_name <- definitions$profile_output_name[matches]
  rows
}

metadata_items_table <- function(units) {
  dplyr::bind_rows(lapply(seq_len(nrow(units)), function(i) {
    items <- units$items_list[[i]]
    if (is.null(items) || nrow(items) == 0L) {
      items <- tibble::tibble(item_no = NA_integer_, item_id = NA_character_, variable_id = NA_character_)
    }
    if (!"item_no" %in% names(items) || anyDuplicated(items$item_no)) {
      cli::cli_abort("Item metadata requires a unique item_no within each unit.")
    }
    items$.unit_row <- i
    items
  }))
}

export_metadata_scope <- function(units, settings, snapshot, md_profile, profiles) {
  is_item <- profiles == "items_profiles"
  definitions <- metadata_export_definitions(settings, snapshot, md_profile)
  rows <- metadata_match_fields(metadata_scope_rows(units, settings, md_profile, profiles),
                                definitions, md_profile)
  keys <- c(".unit_row", if (is_item) "item_no")
  if (is_item && nrow(units)) {
    base <- metadata_items_table(units)
    if (nrow(rows) && any(!paste(rows$.unit_row, rows$item_no, sep = "\n") %in%
                         paste(base$.unit_row, base$item_no, sep = "\n"))) {
      cli::cli_abort("Item profiles do not match the item list. Refresh both from the same Studio snapshot.")
    }
  } else {
    base <- tibble::tibble(.unit_row = seq_len(nrow(units)))
  }
  output_names <- unique(definitions$profile_output_name)
  multi <- vapply(output_names, function(name) any(definitions$multiple[definitions$profile_output_name == name]), logical(1))
  selected <- rows[!is.na(rows$.field_row), , drop = FALSE]
  if (nrow(selected)) {
    counts <- selected %>%
      dplyr::count(dplyr::across(dplyr::all_of(c(keys, ".field_row"))), name = ".selection_count")
    invalid <- counts$.selection_count > 1L & !definitions$multiple[counts$.field_row]
    if (any(invalid)) {
      field <- definitions$profile_output_name[counts$.field_row[which(invalid)[1L]]]
      cli::cli_abort("Field {.val {field}} allows one value but contains multiple selections.",
                     class = "metadata_cardinality_error")
    }
    values <- selected %>%
      dplyr::select(dplyr::all_of(c(keys, "profile_output_name", "value_text"))) %>%
      tidyr::pivot_wider(names_from = "profile_output_name", values_from = "value_text", values_fn = list)
    base <- dplyr::left_join(base, values, by = keys, relationship = "one-to-one")
  }
  for (name in output_names) {
    values <- if (name %in% names(base)) base[[name]] else rep(list(character()), nrow(base))
    if (multi[[name]]) {
      base[[name]] <- lapply(values, function(x) if (is.null(x)) character() else as.character(x))
    } else {
      base[[name]] <- vapply(values, function(x) if (!length(x)) NA_character_ else as.character(x[[1L]]), character(1))
    }
  }
  # Values and their factor levels share field identity; missing concept matches
  # cannot erase the field's type/cardinality or drop an observed preserved value.
  definitions$metadata_levels <- lapply(seq_len(nrow(definitions)), function(i) {
    vocabulary <- snapshot$vocabularies[[definitions$vocabulary_url[i]]]
    labels <- character()
    if (!is.null(vocabulary) && nrow(vocabulary)) {
      labels <- metadata_concept_values(vocabulary$label, vocabulary$notations,
                                         fields = definitions$profile_name[i])$value_text
    }
    observed <- rows$value_text[which(rows$.field_row == i)]
    labels <- unique(c(as.character(labels), as.character(observed)))
    labels <- labels[!is.na(labels)]
    tibble::tibble(value_label = factor(labels, levels = labels))
  })
  definitions[[md_profile]] <- definitions$profile_url
  definitions$profile_original_name <- definitions$profile_name
  definitions$profile_name <- definitions$profile_output_name
  definitions <- dplyr::select(definitions, -dplyr::all_of(c("profile_url", "profile_output_name")))
  details <- lapply(seq_len(nrow(units)), function(i) {
    value <- rows[which(rows$.unit_row == i), , drop = FALSE]
    dplyr::select(value, -dplyr::any_of(c(".unit_row", ".field_row")))
  })
  values <- lapply(seq_len(nrow(units)), function(i) {
    dplyr::select(base[base$.unit_row == i, , drop = FALSE], -dplyr::all_of(".unit_row"))
  })
  list(values = values, details = details, definitions = definitions)
}

# Uses the workspace profile as source of truth. `order = -1` hides profiles in
# metadata-values >= 2.0, while `isCurrent` is only a legacy fallback because
# Studio can return stale stored flags for units with separately saved metadata.
#' @keywords internal
filter_current_metadata_profiles <- function(units_meta, md_profile, group_cols) {
  has_profile_id <- tibble::has_name(units_meta, "profile_id")
  has_profile_is_current <- tibble::has_name(units_meta, "profile_is_current")
  has_profile_order <- tibble::has_name(units_meta, "profile_order")

  if (!has_profile_id && !has_profile_is_current && !has_profile_order) {
    return(units_meta)
  }

  units_meta %>%
    dplyr::group_by(dplyr::across(dplyr::any_of(group_cols))) %>%
    dplyr::mutate(
      profile_visible = if (has_profile_order) {
        is.na(.data[["profile_order"]]) | .data[["profile_order"]] >= 0
      } else {
        TRUE
      },
      profile_matches_workspace = if (has_profile_id) {
        !is.na(.data[[md_profile]]) &
          !is.na(.data[["profile_id"]]) &
          .data[["profile_id"]] == .data[[md_profile]]
      } else {
        FALSE
      },
      profile_marked_current = if (has_profile_is_current) {
        !is.na(.data[["profile_is_current"]]) & .data[["profile_is_current"]]
      } else {
        FALSE
      },
      has_expected_profile = !is.na(.data[[md_profile]]),
      has_profile_id = if (has_profile_id) any(!is.na(.data[["profile_id"]])) else FALSE,
      has_workspace_profile = any(.data[["profile_matches_workspace"]] & .data[["profile_visible"]]),
      has_current_profile = any(.data[["profile_marked_current"]])
    ) %>%
    dplyr::filter(
      dplyr::case_when(
        !.data[["profile_visible"]] ~ FALSE,
        .data[["has_workspace_profile"]] ~ .data[["profile_matches_workspace"]],
        .data[["has_expected_profile"]] & .data[["has_profile_id"]] ~ FALSE,
        .data[["has_current_profile"]] ~ .data[["profile_marked_current"]],
        .default = TRUE
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -dplyr::any_of(c(
        "profile_visible",
        "profile_matches_workspace",
        "profile_marked_current",
        "has_expected_profile",
        "has_profile_id",
        "has_workspace_profile",
        "has_current_profile"
      ))
    )
}
