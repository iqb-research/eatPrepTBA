#' Get multiple units with resources
#'
#' @param workspace [Workspace-class]. Workspace information necessary to retrieve unit information and resources from the API.
#' @param units Tibble. Recently queried units of this workspace that should be updated. Please note that units that are no longer in the workspace will automatically be deleted by the procedure.
#' @param metadata Logical. Should the metadata be added? Defaults to `TRUE`.
#' @param unit_definition Logical. Should the unit definition be added? Defaults to `FALSE`. This function also infers the pages of the variables from the unit definition.
#' @param metadata_details Logical. Include original values, annotations and resolution
#'   statuses in the profile tables? Defaults to `FALSE`, which returns their compact
#'   six-column unit and seven-column item views. Originals for prepared profiles
#'   remain in `metadata_original` for subsequent processing regardless of this setting.
#'
#' @description
#' This function returns the unit information for multiple units.
#' Current Studio Lite versions store item-variable links as
#' `sourceVariableId`/`sourceVariableUuid`; eatPrepTBA returns them as
#' `variable_id` and `variable_ref`. Older locally stored metadata with
#' `variableId`/`variableReadOnlyId` is still read for backward compatibility.
#' Retired internal fields such as `position`, `locked`, and `weighting` are
#' ignored. Use `item_no` for the row order in the item list, `item_order` for
#' the Studio/spec `order` value, and call `get_units(..., unit_definition = TRUE)`
#' when page locations via `variable_pages` are needed.
#' VariableInfo 1 and 2 records may coexist in a workspace. Known uppercase
#' VariableInfo 2 type and format values are returned with their legacy spelling
#' (for example, `NO_VALUE` becomes `no-value` and `TEXT_SELECTION` becomes
#' `text-selection`); unknown values retain their spelling. Missing formats
#' become empty strings; omitted value lists are handled like empty lists. VariableInfo 2
#' has no page field, so `variable_page` is `NA` for those records. When unit
#' definitions are retrieved, [add_coding_scheme()] uses the extracted locations
#' in preference to legacy page fields.
#' Vocabulary values are resolved by concept ID against a shared metadata
#' snapshot. Published notations and titles use the form `Code Title`, including
#' Leitidee and primary/secondary educational standards. Original Studio values
#' and annotations remain separate in `metadata_original`; `metadata_details = TRUE`
#' also exposes them in the profile tables. This option changes the returned view,
#' not the metadata requests or interpretation.
#' Online updates re-read complete current metadata, even if its change timestamp
#' is unchanged. Definitions and other cached resources keep their own update rules.
#' `metadata_source` distinguishes current API data (`current`, including explicit
#' empty metadata), retained previous data (`cached`), and absent data (`missing`).
#' Previously exported metadata are restored from their retained originals, or
#' from older detail tables and item identities, when the API omits metadata.
#' These already prepared data remain prepared even with `metadata = FALSE`.
#' Older exports without original records or detail tables cannot serve as a
#' fallback and cause an explicit error in this case.
#' Workspace settings must be retrieved successfully before refreshing units;
#' a failed settings request aborts without replacing existing units.
#' A failed metadata lookup can reuse a compatible complete previous snapshot with
#' a warning. Without one, raw metadata remain available with unresolved status;
#' [add_metadata()] requires a complete snapshot before producing an export.
#' @details
#' Studio reads issue one `eatPrepTBA_possible_unit_renames` warning if any keys
#' match the suffix pattern of the IQB Studio 24 migration for duplicate keys.
#' The warning's `report` field contains the same rows as [get_unit_key_report()].
#' Unit keys are returned unchanged. The original metadata values in this
#' result reflect what Studio sent, including any labels and annotations
#' already updated by Studio from its current vocabularies.
#' @return A tibble.
#' @export
#'
#' @aliases
#' get_units,WorkspaceTestcenter-method,WorkspaceStudio-method
setGeneric("get_units", function(workspace,
                                 units = NULL,
                                 metadata = TRUE,
                                 unit_definition = FALSE,
                                 metadata_details = FALSE) {
  standardGeneric("get_units")
})

#' @describeIn get_units Get multiple unit information and coding schemes in a given Studio workspace
setMethod("get_units",
          signature = signature(workspace = "WorkspaceStudio"),
          function(workspace,
                   units = NULL,
                   metadata = TRUE,
                   unit_definition = FALSE,
                   metadata_details = FALSE) {
            checkmate::assert_flag(metadata_details)
            cli_setting()

            base_req <- workspace@login@base_req
            ws_id <- workspace@ws_id
            ws_label <- workspace@ws_label

            cli::cli_h2("Preparing {.unit-label unit} database")

            cli::cli_h3("Retrieving {.ws-label workspace} settings")

            ws_settings <- get_settings(workspace)

            ws_states <-
              ws_settings %>%
              dplyr::select(ws_id, states) %>%
              tidyr::unnest(states)

            ws_info <-
              ws_settings %>%
              dplyr::select(
                ws_id, ws_label, wsg_id, wsg_label
              )

            cli::cli_text("Prepared settings for {length(ws_id)} {.ws-label workspace{?s}}")

            units_old <- units

            run_req <- function(ws_id) {
              req <- function() {
                base_req(method = "GET",
                         endpoint = c("workspaces", ws_id, "units", "properties")) %>%
                  httr2::req_perform() %>%
                  httr2::resp_body_json(check_type = TRUE)
              }

              return(req)
            }

            cli::cli_h3("Retrieving {.unit-label units}")

            resp_metadata <-
              lapply(ws_id,
                         function(ws_id) {
                           # A failed workspace request is not an empty workspace.
                           tryCatch(run_req(ws_id)(), error = function(cnd) {
                             rlang::abort(paste0("Could not retrieve units for workspace ", ws_id,
                                                 "; existing units were not changed."),
                                          class = "studio_units_unavailable", parent = cnd)
                           }) %>% read_units(ws_id = ws_id)
                         }) %>%
              dplyr::bind_rows()

            units_new <-
              resp_metadata %>%
              dplyr::left_join(ws_info, by = c("ws_id")) %>%
              dplyr::relocate(
                names(ws_info),
                .before = "unit_id"
              ) %>%
              # TODO: Does this slow down get_units()? (necessary for state instantiation)
              dplyr::rowwise() %>%
              dplyr::mutate(
              #   # Fresh units might not have a state
                state_id = ifelse("state_id" %in% names(.), state_id, NA)
              ) %>%
              dplyr::ungroup() %>%
              dplyr::left_join(ws_states, by = dplyr::join_by("ws_id", "state_id")) %>%
              dplyr::relocate(
                names(ws_states),
                .after = "group_name"
              ) %>%
              # Filters off empty workspaces
              dplyr::filter(!is.na(unit_id))

            prepare_profiles <- metadata ||
              (!is.null(units_old) && tibble::has_name(units_old, "items_list")) ||
              metadata_is_exported(units_old)
            units_final <- refresh_unit_resources(
              dplyr::arrange(units_new, ws_id, unit_id), units_old,
              unit_definition = unit_definition, base_req = base_req
            )

            # Keep unrelated caller attributes; metadata-derived attributes belong
            # to the new source/snapshot and must not survive as stale definitions.
            for (name in setdiff(names(attributes(units_old)),
                                 c("names", "row.names", "class", "ws_settings",
                                   "metadata_snapshot", "unit_md_profile", "item_md_profile"))) {
              attr(units_final, name) <- attr(units_old, name)
            }
            units_final <- refresh_unit_metadata(units_final, units_new, units_old,
                                                  prepare = prepare_profiles)
            attr(units_final, "ws_settings") <- ws_settings
            if (prepare_profiles) {
              snapshot <- load_metadata_snapshot(
                units_final, settings = ws_settings,
                previous = attr(units_old, "metadata_snapshot"), strict = FALSE
              )
              units_final <- resolve_metadata_profiles(units_final, snapshot)
              attr(units_final, "metadata_snapshot") <- snapshot
            }
            units_final <- dplyr::select(units_final, -dplyr::any_of("unit_metadata_present"))
            class(units_final) <- c("tba_units", class(units_final))
            if (all(c("unit_profiles", "items_profiles", "items_list") %in% names(units_final))) {
              units_final <- metadata_project_profiles(units_final, metadata_details)
            }

            warn_studio_unit_keys(units_final)
            return(units_final)
          })

# Definitions depend on the definition revision; coding results additionally
# depend on the scheme. A metadata-only edit invalidates neither resource.
refresh_unit_resources <- function(units, previous, unit_definition, base_req) {
  rows <- if (is.null(previous)) rep(NA_integer_, nrow(units)) else {
    dplyr::left_join(
      units[c("ws_id", "unit_id")],
      dplyr::mutate(previous[c("ws_id", "unit_id")], .cache_row = seq_len(nrow(previous))),
      by = c("ws_id", "unit_id"), relationship = "many-to-one"
    )$.cache_row
  }
  unchanged <- function(column) {
    if (is.null(previous) || !column %in% names(previous) || !column %in% names(units)) {
      return(rep(FALSE, nrow(units)))
    }
    old <- previous[[column]][rows]
    !is.na(rows) & !is.na(old) & !is.na(units[[column]]) & old == units[[column]]
  }
  same_definition <- unchanged("last_change_definition")
  same_coding <- same_definition & unchanged("last_change_scheme")
  for (column in intersect(c("coding_scheme", "unit_variables"), intersect(names(units), names(previous)))) {
    same_coding <- same_coding & vapply(seq_len(nrow(units)), function(i) {
      !is.na(rows[i]) && identical(units[[column]][[i]], previous[[column]][[rows[i]]])
    }, logical(1))
  }
  copy_cached <- function(column, keep) {
    values <- previous[[column]][rep(NA_integer_, nrow(units))]
    values[keep] <- previous[[column]][rows[keep]]
    values
  }
  definition_columns <- c("unit_definition", "variable_pages")
  for (column in intersect(definition_columns, names(previous))) {
    units[[column]] <- copy_cached(column, same_definition)
  }
  wanted <- unit_definition || "unit_definition" %in% names(previous)
  if (wanted && nrow(units)) {
    present <- if ("unit_definition" %in% names(units)) {
      !is.na(units$unit_definition) & nzchar(units$unit_definition)
    } else rep(FALSE, nrow(units))
    need <- which(!present)
    if (length(need)) {
      # Newly requested page locations also affect coding output, even when
      # Studio's definition revision itself has not changed.
      same_coding[need] <- FALSE
      source <- dplyr::select(units[need, ], -dplyr::any_of(definition_columns))
      prepared <- read_definition(source, base_req = base_req)
      for (column in union(intersect(definition_columns, names(prepared)), setdiff(names(prepared), names(source)))) {
        if (!column %in% names(units)) units[[column]] <- prepared[[column]][rep(NA_integer_, nrow(units))]
        units[[column]][need] <- prepared[[column]]
      }
    }
  }
  # Downstream consumers treat the presence of unit_codes as a complete cache.
  # Never publish a partial column: invalidate it if any dependency changed.
  if ("unit_codes" %in% names(previous) && all(same_coding)) {
    units$unit_codes <- copy_cached("unit_codes", same_coding)
  }
  units
}

# unit_metadata historically names both Studio JSON and the exported wide table.
# Treat an export as its own representation, never as an empty raw payload.
metadata_is_exported <- function(units) {
  if (is.null(units)) return(FALSE)
  any(c("item_metadata", "unit_metadata_details", "item_metadata_details") %in% names(units)) ||
    ("unit_metadata" %in% names(units) &&
       any(vapply(units$unit_metadata, is.data.frame, logical(1))))
}

restore_exported_metadata <- function(unit) {
  original <- metadata_original_profiles(unit)
  if (!is.null(original)) return(original)
  fail <- function(reason) {
    cli::cli_abort(c(
      "Cannot restore cached metadata for workspace {.val {unit$ws_id}}, unit {.val {unit$unit_id}}: {reason}.",
      "i" = "The API omitted metadata. Retrieve complete Studio metadata again; exported display tables cannot replace the original values."
    ), class = "metadata_cache_unrecoverable")
  }
  required <- c("unit_metadata_details", "item_metadata_details", "item_metadata")
  if (!all(required %in% names(unit)) ||
      !all(vapply(required, function(name) is.data.frame(unit[[name]][[1L]]), logical(1)))) {
    fail("the export lacks original detail tables or its item inventory")
  }
  restore_profiles <- function(details, template) {
    if (!nrow(details)) return(template)
    identity <- c("profile_id", "profile_entry_id", "profile_name", "value_id", "value_index")
    originals <- c("value_text", "value_saved_label", "value_raw_annotation",
                   "value_saved_display", "value_source")
    required <- c(identity, originals, if ("item_no" %in% names(template)) "item_no")
    if (!all(required %in% names(details)) || !is.list(details$value_source) ||
        !all(vapply(details$value_source, is.list, logical(1)))) {
      fail("the detail tables lack original values or stable identities")
    }
    # Export-only context (output names, workspace IDs and definition URLs) does
    # not belong to profile rows. Preserve all parser fields and their originals.
    dplyr::bind_rows(template[0L, ], details[intersect(names(template), names(details))])
  }
  unit_profiles <- restore_profiles(unit$unit_metadata_details[[1L]], empty_unit_profiles())
  items_profiles <- restore_profiles(unit$item_metadata_details[[1L]], empty_items_profiles())
  items <- unit$item_metadata[[1L]]
  identity <- c("item_no", "item_id", "variable_id")
  if (!all(identity %in% names(items)) || anyDuplicated(items$item_no) ||
      (anyNA(items$item_no) && (nrow(items) != 1L || any(!is.na(items$item_id)))) ||
      any(!is.na(items_profiles$item_no) & !items_profiles$item_no %in% items$item_no)) {
    fail("the item inventory is incomplete or does not match the detail tables")
  }
  inventory <- c(identity, "variable_ref", "item_uuid", "item_order", "item_description",
                 "item_created", "item_changed")
  tibble::tibble(
    unit_profiles = list(unit_profiles), items_profiles = list(items_profiles),
    # Include items without annotations; reconstructing this from detail rows
    # alone would silently delete them and change item numbering.
    items_list = list(items[intersect(names(items), inventory)])
  )
}

# Replace related metadata tables together. Missing API data is not an explicit
# empty value, and must not erase a previously complete local metadata object.
refresh_unit_metadata <- function(units, current, previous = NULL, prepare = TRUE) {
  prepare <- prepare || metadata_is_exported(previous)
  columns <- c("unit_profiles", "items_profiles", "items_list")
  current_rows <- dplyr::left_join(
    units[c("ws_id", "unit_id")],
    dplyr::mutate(current[c("ws_id", "unit_id")], .metadata_row = seq_len(nrow(current))),
    by = c("ws_id", "unit_id"), relationship = "many-to-one"
  )$.metadata_row
  previous_rows <- if (is.null(previous)) rep(NA_integer_, nrow(units)) else {
    dplyr::left_join(
      units[c("ws_id", "unit_id")],
      dplyr::mutate(previous[c("ws_id", "unit_id")], .metadata_row = seq_len(nrow(previous))),
      by = c("ws_id", "unit_id"), relationship = "many-to-one"
    )$.metadata_row
  }
  source <- rep("missing", nrow(units))
  prepared <- lapply(seq_len(nrow(units)), function(i) {
    row <- current_rows[i]
    present <- !is.na(row) && isTRUE(current$unit_metadata_present[row])
    if (present) {
      source[i] <<- "current"
      raw <- current$unit_metadata[[row]]
      return(if (prepare) prepare_metadata(raw) else raw)
    }
    old_row <- previous_rows[i]
    cached <- if (!is.na(old_row)) previous[old_row, ] else NULL
    available <- !is.null(cached) && !identical(cached[["metadata_source"]], "missing")
    if (prepare && available) {
      original <- metadata_original_profiles(cached)
      if (!is.null(original)) {
        source[i] <<- "cached"
        return(original)
      }
    }
    if (prepare && available && all(columns %in% names(cached)) &&
        all(vapply(columns, function(column) is.data.frame(cached[[column]][[1L]]), logical(1)))) {
      source[i] <<- "cached"
      return(tibble::as_tibble(lapply(cached[columns], function(x) list(x[[1L]]))))
    }
    if (available && metadata_is_exported(cached)) {
      restored <- restore_exported_metadata(cached)
      source[i] <<- "cached"
      return(restored)
    }
    if (available && "unit_metadata" %in% names(cached) &&
        (length(cached$unit_metadata[[1L]]) > 0L ||
         any(cached[["metadata_source"]] %in% c("current", "cached")))) {
      source[i] <<- "cached"
      raw <- cached$unit_metadata[[1L]]
      return(if (prepare) prepare_metadata(raw) else raw)
    }
    if (prepare) prepare_metadata(NULL) else NULL
  })
  units$metadata_source <- source
  if (!prepare) {
    units$unit_metadata <- prepared
    return(units)
  }
  for (column in columns) {
    units[[column]] <- lapply(prepared, function(x) x[[column]][[1L]])
  }
  dplyr::select(units, -dplyr::any_of("unit_metadata"))
}

read_units <- function(ws, ws_id) {
  if (length(ws) == 0) {
    cli::cli_alert_info("No units to be retrieved from {.ws-id {ws_id}}")
    return(tibble::tibble(
      ws_id = ws_id, unit_id = NA_integer_, unit_key = NA_character_,
      # An absent status must not impose a type on real numeric or textual IDs.
      unit_label = NA_character_, group_name = NA_character_, state_id = NA,
      unit_metadata = list(NULL), unit_metadata_present = FALSE
    ))
  }

  ws %>%
    purrr::map(read_unit,
               .progress = list(
                 type ="custom",
                 extra = list(
                   ws_id = ws_id
                 ),
                 format = "Reading {.unit-label units} for {.ws-label workspace} {.ws-id {cli::pb_extra$ws_id}} ({cli::pb_current}/{cli::pb_total}): {cli::pb_bar} {cli::pb_percent} | ETA: {cli::pb_eta}",
                 format_done = "Read {cli::pb_total} {.unit-label unit{?s}} of {.ws-label workspace} {.ws-id {cli::pb_extra$ws_id}} in {cli::pb_elapsed}.",
                 format_failed = "Failed to read {.ws-label workspace} {.ws-id {cli::pb_extra$ws_id}}",
                 show_after = 0,
                 clear = FALSE
               )) %>%
    dplyr::bind_rows() %>%
    dplyr::select(any_of(c(
      unit_id = "id",
      unit_key = "key",
      unit_label = "name",
      group_name = "groupName",
      state_id = "state",
      description = "description",
      unit_variables = "variables",
      unit_metadata = "metadata",
      unit_metadata_present = "metadata_present",
      coding_scheme = "scheme",
      player = "player",
      editor = "editor",
      schemer = "schemer",
      scheme_type = "schemeType",
      last_change_definition = "lastChangedDefinition",
      last_change_definition_user = "lastChangedDefinitionUser",
      last_change_scheme = "lastChangedScheme",
      last_change_scheme_user = "lastChangedSchemeUser",
      last_change_metadata = "lastChangedMetadata",
      last_change_metadata_user = "lastChangedMetadataUser"
    ))) %>%
    dplyr::mutate(ws_id)
}

read_unit <- function(unit) {
  unit_prepared <-
    unit %>%
    purrr::discard(names(.) %in% c("metadata", "variables")) %>%
    purrr::compact() %>%
    tibble::as_tibble()

  metadata <-
    unit %>%
    purrr::pluck("metadata")

  variables <-
    unit %>%
    purrr::pluck("variables")

  if (length(variables) > 0) {
    variables_prep <-
      variables %>%
      purrr::map(normalize_studio_variable_info) %>%
      purrr::list_transpose() %>%
      tibble::as_tibble()

    # For legacy reasons
    if (!tibble::has_name(variables_prep, "alias")) {
      variables_prep <-
        variables_prep %>%
        dplyr::mutate(
          alias = id
        )
    }

    variables <-
      variables_prep %>%
      dplyr::mutate(
        alias = ifelse(is.na(alias), id, alias)
      ) %>%
      dplyr::select(
        dplyr::any_of(c(
          "variable_id" = "alias",
          "variable_ref" = "id",
          "variable_page" = "page",
          "variable_type" = "type",
          "variable_format" = "format",
          "variable_values" = "values",
          "variable_multiple" = "multiple",
          "variable_nullable" = "nullable",
          "variable_values_complete" = "valuesComplete",
          "variable_value_position_labels" = "valuePositionLabels"
        ))
      ) %>%
      dplyr::mutate(
        # This could be a bug when calling units
        dplyr::across(dplyr::any_of(c("variable_multiple", "variable_nullable", "variable_values_complete")),
                      list_to_logical),
        variable_values = purrr::map(variable_values, function(x) {
          if (length(x) == 0) {
            out <- tibble::tibble(value = NA, value_label = NA)
          } else {
            out <- x %>%
              purrr::list_transpose() %>%
              tibble::as_tibble() %>%
              dplyr::rename(dplyr::any_of(c(
                "value_label" = "label"
              )))
          }
        })
      )
  }

  unit_prepared %>%
    dplyr::mutate(
      metadata = list(metadata),
      metadata_present = "metadata" %in% names(unit),
      variables = list(variables)
    )
}

# Keep the public variable table compatible with VariableInfo 1, including
# workspaces mixing old stored records and VariableInfo 2 from newer editors.
# Only published enum values are translated; extension values retain spelling.
normalize_studio_variable_info <- function(variable) {
  types <- c(
    STRING = "string", INTEGER = "integer", NUMBER = "number",
    BOOLEAN = "boolean", ATTACHMENT = "attachment", JSON = "json",
    NO_VALUE = "no-value", CODED = "coded"
  )
  formats <- c(
    TEXT_SELECTION = "text-selection", IMAGE = "image",
    CAPTURE_IMAGE = "capture-image", AUDIO = "audio", GGB_FILE = "ggb-file",
    NON_NEGATIVE = "non-negative", LATEX = "latex", MATH_ML = "math-ml",
    MATH_TABLE = "math-table", MATH_TEXT_MIX = "math-text-mix",
    GGB_VARIABLE = "ggb-variable"
  )
  if (!is.null(variable$type) && variable$type %in% names(types)) {
    variable$type <- unname(types[[variable$type]])
  }
  if (is.null(variable$format)) variable$format <- ""
  if (variable$format %in% names(formats)) {
    variable$format <- unname(formats[[variable$format]])
  }
  if (is.null(variable$alias)) variable$alias <- variable$id
  if (is.null(variable$values)) variable$values <- list()
  # VariableInfo 2 has no page. Keep missing positions explicit when combined
  # with legacy variables; unit definitions supply authoritative locations.
  # An untyped NA can combine with legacy numeric or character page fields.
  if (is.null(variable$page)) variable$page <- NA
  variable
}

list_to_logical <- function(x) {
  purrr::map_lgl(x, function(x) {
    if (is.null(x)) {
      return(NA)
    }

    x %>%
      stringr::str_to_upper() %>%
      as.logical()
  })
}

# unit_key <- units_to_update$unit_key[[15]]
# ws_id <- units_to_update$ws_id[[15]]
# unit_id <- units_to_update$unit_id[[15]]

get_definition <- function(unit_key, ws_id, unit_id, base_req) {
  run_req_definition <- function() {
    base_req(method = "GET",
             endpoint = c("workspaces", ws_id, "units", unit_id, "definition")) %>%
      httr2::req_perform() %>%
      httr2::resp_body_json() %>%
      purrr::pluck("definition")
  }

  message <- glue::glue("Unit definition for {{.unit-key {unit_key}}} could not be retrieved.
               Please check: {{.href https://www.iqb-studio.de/#/a/{unit_id}/{unit_id}}}.")

  # Todo: Check if this could also be in a loop somehow?
  # resp_definition <-
  run_safe(run_req_definition,
           error_message = message)

  # if (!is.null(resp_definition)) {
  #   prepare_definition(resp_definition)
  # }
}

read_definition <- function(units, base_req) {
  unit_keys <- units$unit_key
  ws_ids <- units$ws_id
  n_ws_ids <- length(unique(ws_ids))

  if (length(unit_keys) > 0) {
    units_def <-
      units %>%
      dplyr::mutate(
        definition = purrr::pmap_chr(
          list(unit_key, ws_id, unit_id),
          function(unit_key, ws_id, unit_id) get_definition(unit_key, ws_id, unit_id, base_req),
          .progress = list(
            type ="custom",
            extra = list(
              unit_keys = pad_ids(unit_keys),
              ws_ids = ws_ids,
              n_ws_ids = n_ws_ids
            ),
            format = "Retrieving unit definitions for {.ws-label workspace} {.ws-id {cli::pb_extra$ws_ids[cli::pb_current+1]}}, {.unit-label unit} {.unit-key {cli::pb_extra$unit_keys[cli::pb_current+1]}} ({cli::pb_current}/{cli::pb_total}): {cli::pb_bar} {cli::pb_percent} | ETA: {cli::pb_eta}",
            format_done = "Retrieved unit definitions of {cli::pb_total} {.unit-label unit{?s}} of {cli::pb_extra$n_ws_ids} {.ws-label workspace{?s}} metadata in {cli::pb_elapsed}.",
            format_failed = "Failed at retrieving unit definition for {.ws-label workspace} {.ws-id {cli::pb_extra$ws_ids[cli::pb_current+1]}}, {.unit-label unit} {.unit-key {cli::pb_extra$unit_keys[cli::pb_current+1]}}",
            clear = FALSE
          ))
      )

    # readr::write_rds(units_def, "D:/data/units_def.RData")
    # units_def <- readr::read_rds("D:/data/units_def.RData")

    # units_def %>% dplyr::slice(12)

    unit_pages_prep <-
      units_def %>%
      dplyr::select(ws_id, unit_id, unit_key, definition) %>%
      dplyr::group_by(ws_id) %>%
      dplyr::mutate(
        # The process is pretty memory-demanding; therefore batching is applied
        batch = ((seq_along(ws_id) - 1) %/% 10) + 1
      ) %>%
      dplyr::ungroup()

    unit_pages_nest <-
      unit_pages_prep %>%
      tidyr::nest(
        variable_pages = c(unit_id, unit_key, definition)
      )

    ws_ids <- unit_pages_nest$ws_id
    batches <- unit_pages_nest$batch
    n_ws_batches <- unit_pages_nest %>%
      dplyr::group_by(ws_id) %>%
      dplyr::mutate(max_batch = max(batch)) %>%
      dplyr::pull(max_batch)
    n_ws_ids <- length(unique(ws_ids))

    cli::cli_h3("Extracting page information from unit definitions")

    missing_string <- "___MISSING___"

    unit_pages <-
      unit_pages_nest %>%
      dplyr::mutate(
        variable_pages = purrr::map(variable_pages,
                                    eatAutoCode::extract_variable_location,
                                    missing = missing_string,
                                    .progress = list(
                                      type ="custom",
                                      extra = list(
                                        ws_ids = ws_ids,
                                        batches = batches,
                                        n_ws_ids = n_ws_ids,
                                        n_ws_batches = n_ws_batches
                                      ),
                                      show_after = 0,
                                      format = "Extracting pages from unit definitions for {.ws-label workspace} {.ws-id {cli::pb_extra$ws_ids[cli::pb_current+1]}}, batch {cli::pb_extra$batches[cli::pb_current+1]} of {cli::pb_extra$n_ws_batches[cli::pb_current+1]} ({cli::pb_current}/{cli::pb_total}): {cli::pb_bar} {cli::pb_percent} | ETA: {cli::pb_eta}",
                                      format_done = "Extracted pages from unit definitions from {cli::pb_extra$n_ws_ids} {.ws-label workspace{?s}} metadata in {cli::pb_elapsed}.",
                                      format_failed = "Failed at extracting information from unit definition for {.ws-label workspace} {.ws-id {cli::pb_extra$ws_ids[cli::pb_current+1]}}",
                                      clear = FALSE
                                    ))
      )
    # unit_pages %>% .$variable_pages %>% .[[1]] %>% .$variable_pages
    # variable_pages %>% dplyr::count(value_default) %>% View
    # variable_pages %>% View

    variable_pages <-
      unit_pages %>%
      tidyr::unnest(variable_pages) %>%
      dplyr::mutate(
        variable_pages = purrr::map(variable_pages, function(variable_pages) {
          variable_pages %>%
            tibble::as_tibble() %>%
            dplyr::mutate(dplyr::across(dplyr::any_of(c("value_default")),
                                        function(x) {
                                          # To conform to coding routine
                                          if (typeof(x) == "logical") {
                                            stringr::str_to_lower(x)
                                          } else {
                                            ifelse(x == missing_string, NA_character_, as.character(x))
                                          }
                                        }))
        })
      ) %>%
      tidyr::unnest(variable_pages, keep_empty = TRUE) %>%
      tidyr::unnest(variable_path, keep_empty = TRUE) %>%
      dplyr::select(
        dplyr::all_of(c(
          "ws_id",
          "unit_id",
          "unit_key"
        )),
        dplyr::any_of(c(
          "variable_ref" = "variable_ref",
          "variable_page_always_visible" = "variable_page_always_visible",
          "variable_dependencies" = "variable_dependencies",
          "value_default" = "value_default",

          "variable_page" = "pages",
          "variable_section" = "sections",
          "variable_element" = "elements",
          "variable_content" = "content"
        ))
      ) %>%
      dplyr::mutate(
        variable_dependencies = purrr::map2(variable_page_always_visible,
                                            variable_dependencies,
                                            function(page_always_visible, dependencies) {
                                              if (page_always_visible & length(dependencies) != 0) {
                                                dependencies
                                              } else {
                                                tibble::tibble(
                                                  variable_dependency_ref = NA_character_,
                                                  variable_dependency_path = tibble::tibble(),
                                                  variable_dependency_page_always_visible = NA)
                                              }
                                            })
      ) %>%
      tidyr::unnest(variable_dependencies, keep_empty = TRUE) %>%
      tidyr::unnest(dplyr::any_of("variable_dependency_path"), keep_empty = TRUE) %>%
      dplyr::filter(is.na(variable_dependency_page_always_visible) |
                      !variable_dependency_page_always_visible) %>%
      dplyr::rename(
        dplyr::any_of(c(
          "variable_ref" = "variable_ref",
          "variable_page_always_visible" = "variable_page_always_visible",
          "variable_dependencies" = "variable_dependencies",
          "value_default" = "value_default",

          "variable_dependency_page" = "pages",
          "variable_dependency_section" = "sections",
          "variable_dependency_content" = "content",
          "variable_dependency_element" = "element"
        ))
      ) %>%
      dplyr::distinct() %>%

      dplyr::group_by(dplyr::across(
        c(
          dplyr::all_of(c("ws_id", "unit_id", "unit_key")),
          dplyr::any_of(c("variable_ref",
                          "value_default",
                          "variable_page",
                          "variable_section",
                          "variable_content",
                          "variable_element",
                          "variable_page_always_visible")))
      )) %>%
      dplyr::summarise(
        dplyr::across(dplyr::any_of(c("variable_dependency_page",
                                      "variable_dependency_section",
                                      "variable_dependency_content",
                                      "variable_dependency_element")),
                      function(x) safe_min(x)),
        .groups = "drop"
      ) %>%
      dplyr::group_by(dplyr::across(
        c(
          dplyr::all_of(c("ws_id", "unit_id", "unit_key")),
          dplyr::any_of(c("variable_page_always_visible"))
        )
      )) %>%
      dplyr::mutate(
        # The minimum page number that is not always visible
        variable_page_min = ifelse(!variable_page_always_visible, safe_min(variable_page), NA)
      ) %>%
      dplyr::group_by(dplyr::across(
        c(
          dplyr::all_of(c("ws_id", "unit_id", "unit_key"))
        )
      )) %>%
      tidyr::fill(variable_page_min, .direction = "updown") %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        dplyr::across(dplyr::any_of(c(
          "variable_page",
          "variable_dependency_page")),
          function(x) x - .data[["variable_page_min"]])
      ) %>%
      dplyr::select(-dplyr::any_of("variable_page_min"))

    if (tibble::has_name(variable_pages, "variable_dependency_page")) {
      variable_pages <-
        variable_pages %>%
        dplyr::mutate(
          variable_page = dplyr::case_when(
            variable_page_always_visible & !is.na(variable_dependency_page) ~ variable_dependency_page,
            variable_page_always_visible ~ 0,
            .default = variable_page),
          variable_section = ifelse(variable_page_always_visible & !is.na(variable_dependency_section),
                                    variable_dependency_section,
                                    variable_section)
        ) %>%
        dplyr::select(-dplyr::matches("^variable_dependency"))
    }

    units %>%
      dplyr::left_join(
        variable_pages %>% tidyr::nest(variable_pages = -dplyr::any_of(c("ws_id", "unit_id", "unit_key"))),
        by = dplyr::join_by("ws_id", "unit_id", "unit_key")
      ) %>%
      dplyr::left_join(
        unit_pages_prep %>% dplyr::rename(unit_definition = definition),
        by = dplyr::join_by("ws_id", "unit_id", "unit_key")
      )
  } else {
    units
  }
}

# setMethod("get_units",
#           signature = signature(workspace = "WorkspaceTestcenter"),
#           function(workspace,
#                    unit_ids = NULL,
#                    unit_keys = NULL,
#                    metadata = TRUE,
#                    unit_definition = FALSE,
#                    coding_scheme = FALSE,
#                    verbose = FALSE) {
#             get_files(
#               workspace = workspace,
#               id = id,
#               type = "unit",
#               list_fun = listUnits,
#               get_fun = function(workspace, id) get_unit(workspace = workspace,
#                                                        id = id,
#                                                        prepare = prepare)
#             ) %>%
#               dplyr::rename(unitname = id)
#           })

safe_min <- function(x, na.rm = FALSE) {
  result <- min(x, na.rm = na.rm)
  if (na.rm && is.infinite(result)) NA else result
}

safe_max <- function(x, na.rm = FALSE) {
  result <- max(x, na.rm = na.rm)
  if (na.rm && is.infinite(result)) NA else result
}
