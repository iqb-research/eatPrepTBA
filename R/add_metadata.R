#' Add metadata to units
#'
#' @param units Tibble holding units retrieved from [get_units()].
#' @param metadata_details Logical. Include the original-value and resolution
#'   detail tables? Defaults to `FALSE`. Original information is retained internally
#'   regardless of this option.
#'
#' @description
#' Adds unit and item metadata using the same vocabulary snapshot as [get_units()].
#' Only filtering or `add_coding_scheme()` should be applied before this operation.
#' Published vocabulary labels and codes determine the displayed `Code Title`.
#' With `metadata_details = TRUE`, original values, annotations and resolution
#' statuses are exposed in `unit_metadata_details` and `item_metadata_details`.
#' The row-bound `metadata_original` list-column preserves the information needed
#' for later processing in either mode and should be retained unchanged.
#' Fields remain list-columns if any selected workspace profile permits multiple
#' values. A field name that is unique within its profile remains a shared output
#' column across workspaces, even if IDs differ or another profile has a collision.
#' Names that collide within a profile or with item identity columns are qualified;
#' field IDs remain available in the optional details and extracted definitions.
#' Output columns are created only for fields present in the active source
#' metadata, including explicitly empty fields. Missing multiple selections remain
#' `NULL` list elements; a present entry without a display value retains `NA`.
#' Field columns follow their first appearance in the source metadata.
#' Single-valued fields export identical selections once and ignore empty entries
#' alongside populated selections. Otherwise one `NA` remains, including in shared
#' list-columns. All original records remain in the details. Conflicting values cause an error
#' identifying the workspace, unit, item (if applicable), and field.
#' A complete compatible snapshot is reused without another request. If one must
#' be loaded, all required resources must succeed, or a complete previous snapshot
#' is used with a warning. Without either, the operation fails without a partial result.
#'
#' @return A tibble with `unit_metadata` and `item_metadata`. Corresponding
#'   `*_metadata_details` list-columns are included only when requested.
#'   [extract_metadata()] returns the field
#'   definitions and factor levels for these displayed values.
#' @export
add_metadata <- function(units, metadata_details = FALSE) {
  cli_setting()
  checkmate::assert_tibble(units)
  checkmate::assert_flag(metadata_details)
  assert_cols(units, c("ws_id", "unit_id"), "units")
  profile_columns <- c("unit_profiles", "items_profiles", "items_list")
  if (metadata_is_exported(units) &&
      !any(c("unit_profiles", "items_profiles") %in% names(units))) {
    # Both compact exports and historical detailed exports can be restored,
    # but their displayed wide tables must never be treated as Studio JSON.
    restored <- lapply(seq_len(nrow(units)), function(i) restore_exported_metadata(units[i, ]))
    for (column in profile_columns) {
      units[[column]] <- lapply(restored, function(x) x[[column]][[1L]])
    }
  } else {
    units <- metadata_restore_profiles(units)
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
  units <- metadata_store_original(units)

  item <- export_metadata_scope(units, settings, snapshot, "item_md_profile", "items_profiles")
  unit <- export_metadata_scope(units, settings, snapshot, "unit_md_profile", "unit_profiles")
  out <- dplyr::select(units, -dplyr::any_of(c(profile_columns, "unit_metadata_details", "item_metadata_details")))
  out$item_metadata <- item$values
  out$unit_metadata <- unit$values
  if (metadata_details) {
    out$item_metadata_details <- item$details
    out$unit_metadata_details <- unit$details
  }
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
  local_key <- paste(definitions$profile_url, base, sep = "\n")
  collision <- duplicated(local_key) | duplicated(local_key, fromLast = TRUE)
  # Item identities share the table with exported fields and must never be renamed.
  reserved <- c("item_no", "item_id", "item_uuid", "variable_id", "variable_ref",
                "item_order", "item_description", "item_created", "item_changed", ".unit_row")
  needs_id <- collision | base %in% reserved
  # Profile-local IDs identify selections, but do not split an otherwise
  # unambiguous output column shared by several workspace profiles.
  identity <- paste(base, ifelse(needs_id, id, ""), sep = "\n")
  suffix <- vapply(id, function(value) clean_profile_name(value), character(1))
  out <- ifelse(needs_id, paste0(base, "__", suffix), base)
  # A literal field name can equal a generated name, or IDs can normalize alike.
  # Resolve these cases by output identity, never by row order. Shared columns
  # must also stay shared when their name needs an additional suffix.
  repeat {
    conflicting <- names(Filter(function(keys) length(unique(keys)) > 1L, split(identity, out)))
    bad <- out %in% c(conflicting, reserved)
    if (!any(bad)) break
    out[bad] <- paste0(out[bad], "__",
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
  selected <- rows[!is.na(rows$.field_row), , drop = FALSE]
  # Source presence defines the export schema, including explicitly empty fields.
  # Keep the complete definitions separately for validation and factor levels.
  output_names <- unique(selected$profile_output_name)
  multi <- vapply(output_names, function(name) any(definitions$multiple[definitions$profile_output_name == name]), logical(1))
  if (nrow(selected)) {
    # Cardinality concerns selections, not repeated source records. Simplify only
    # single-valued fields; the complete source rows remain in the details below.
    single <- !definitions$multiple[selected$.field_row]
    populated <- !is.na(metadata_text(selected$value_id)) | !is.na(metadata_text(selected$value_text))
    repeated <- duplicated(selected[c(keys, ".field_row", "value_id", "value_text")])
    groups <- do.call(paste, c(selected[c(keys, ".field_row")], sep = "\n"))
    # Keep one placeholder only when this scalar field has no populated selection.
    # Its NA must survive even if another profile makes the output a list-column.
    empty <- single & !populated & !groups %in% groups[populated] & !duplicated(groups)
    selected$value_text[empty] <- NA_character_
    selected <- selected[!single | (populated & !repeated) | empty, , drop = FALSE]
  }
  if (nrow(selected)) {
    counts <- selected %>%
      dplyr::count(dplyr::across(dplyr::all_of(c(keys, ".field_row"))), name = ".selection_count")
    invalid <- counts$.selection_count > 1L & !definitions$multiple[counts$.field_row]
    if (any(invalid)) {
      conflict <- counts[which(invalid)[1L], , drop = FALSE]
      field <- definitions[conflict$.field_row, , drop = FALSE]
      unit_row <- conflict$.unit_row[[1L]]
      ws_id <- units$ws_id[[unit_row]]
      unit_id <- units$unit_id[[unit_row]]
      unit_key <- if ("unit_key" %in% names(units)) as.character(units$unit_key[[unit_row]]) else NA_character_
      item_no <- if (is_item) conflict$item_no[[1L]] else NA_integer_
      item_id <- NA_character_
      if (is_item && "item_id" %in% names(base)) {
        item <- which(base$.unit_row == unit_row & base$item_no %in% item_no)
        item_id <- as.character(base$item_id[[item[[1L]]]])
      }
      message <- c(
        "Field {.val {field$profile_label}} (ID {.val {field$profile_entry_id}}) allows one value but contains {conflict$.selection_count} distinct selections.",
        "i" = "Workspace {.val {ws_id}}, unit {.val {unit_key}} (ID {.val {unit_id}}, row {unit_row})."
      )
      if (is_item) message <- c(message, "i" = "Item {.val {item_id}} (position {.val {item_no}}).")
      cli::cli_abort(c(message, "i" = "Metadata profile: {.url {field$profile_url}}."),
                     class = "metadata_cardinality_error", ws_id = ws_id, unit_id = unit_id,
                     unit_key = unit_key, unit_row = unit_row, item_no = item_no, item_id = item_id,
                     profile_entry_id = field$profile_entry_id[[1L]], profile_url = field$profile_url[[1L]],
                     selection_count = conflict$.selection_count[[1L]])
    }
    values <- selected %>%
      dplyr::select(dplyr::all_of(c(keys, "profile_output_name", "value_text"))) %>%
      tidyr::pivot_wider(names_from = "profile_output_name", values_from = "value_text", values_fn = list)
    base <- dplyr::left_join(base, values, by = keys, relationship = "one-to-one")
  }
  for (name in output_names) {
    values <- if (name %in% names(base)) base[[name]] else rep(list(NULL), nrow(base))
    if (multi[[name]]) {
      base[[name]] <- lapply(values, function(x) if (is.null(x)) NULL else as.character(x))
    } else {
      base[[name]] <- vapply(values, function(x) if (!length(x)) NA_character_ else as.character(x[[1L]]), character(1))
    }
  }
  base <- base[c(setdiff(names(base), output_names), output_names)]
  # Values and their factor levels share field identity; missing concept matches
  # cannot erase the field's type/cardinality or drop an observed preserved value.
  definitions$metadata_levels <- lapply(seq_len(nrow(definitions)), function(i) {
    vocabulary <- snapshot$vocabularies[[definitions$vocabulary_url[i]]]
    labels <- character()
    if (!is.null(vocabulary) && nrow(vocabulary)) {
      labels <- metadata_concept_values(vocabulary$label, vocabulary$notations,
                                         fields = definitions$profile_name[i])$value_text
    }
    observed <- selected[["value_text"]][which(selected$.field_row == i)]
    labels <- unique(c(as.character(labels), as.character(observed)))
    labels <- labels[!is.na(labels)]
    tibble::tibble(value_label = factor(labels, levels = labels))
  })
  definitions[[md_profile]] <- definitions$profile_url
  definitions$profile_original_name <- definitions$profile_name
  definitions$profile_name <- definitions$profile_output_name
  definitions <- dplyr::select(definitions, -dplyr::all_of(c("profile_url", "profile_output_name")))
  # Split once by unit rather than repeatedly scanning and selecting the same
  # tables for every unit. Explicit levels also retain units with no selections.
  unit_rows <- seq_len(nrow(units))
  details <- unname(split(
    rows[setdiff(names(rows), c(".unit_row", ".field_row"))],
    factor(rows[[".unit_row"]], levels = unit_rows), drop = FALSE
  ))
  values <- unname(split(
    base[setdiff(names(base), ".unit_row")],
    factor(base$.unit_row, levels = unit_rows), drop = FALSE
  ))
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

  assert_cols(units_meta, md_profile, "units_meta")
  n <- nrow(units_meta)
  if (!n) return(dplyr::ungroup(units_meta))
  expected <- !is.na(units_meta[[md_profile]])
  visible <- if (has_profile_order) {
    is.na(units_meta$profile_order) | units_meta$profile_order >= 0
  } else rep(TRUE, n)
  identified <- if (has_profile_id) !is.na(units_meta$profile_id) else rep(FALSE, n)
  matches <- if (has_profile_id) {
    expected & identified & units_meta$profile_id == units_meta[[md_profile]]
  } else rep(FALSE, n)
  current <- if (has_profile_is_current) {
    !is.na(units_meta$profile_is_current) & units_meta$profile_is_current
  } else rep(FALSE, n)
  group_cols <- intersect(group_cols, names(units_meta))
  # Integer group codes keep missing values and delimiter-containing IDs distinct.
  # This is also used for small per-unit tables during snapshot validation; avoid
  # constructing a grouped mutate/filter pipeline for each such table.
  groups <- if (length(group_cols)) {
    codes <- lapply(units_meta[group_cols], function(x) match(x, unique(x)))
    split(seq_len(n), do.call(paste, c(codes, sep = ":")))
  } else list(seq_len(n))
  keep <- rep(FALSE, n)
  for (rows in groups) {
    if (any(matches[rows] & visible[rows])) {
      keep[rows] <- visible[rows] & matches[rows]
    } else {
      keep[rows] <- visible[rows] & (!expected[rows] | !any(identified[rows])) &
        (if (any(current[rows])) current[rows] else TRUE)
    }
  }
  dplyr::ungroup(units_meta[keep, , drop = FALSE])
}
