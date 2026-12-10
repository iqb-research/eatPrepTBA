# Original metadata travel with their owning unit, independently of display views.
metadata_original_profiles <- function(unit) {
  if (!is.data.frame(unit) || nrow(unit) != 1L) {
    rlang::abort("Original metadata require exactly one owning unit.", class = "metadata_original_invalid")
  }
  columns <- c("unit_profiles", "items_profiles", "items_list")
  fail <- function(message, class = "metadata_original_invalid") {
    rlang::abort(paste0(message, " Retrieve complete metadata with get_units() again."), class = class)
  }
  record <- if ("metadata_original" %in% names(unit)) unit$metadata_original[[1L]] else NULL
  if (is.null(record)) {
    compact <- vapply(intersect(columns[1:2], names(unit)), function(column) {
      identical(attr(unit[[column]][[1L]], "metadata_details"), FALSE)
    }, logical(1))
    if (any(compact)) fail("Compact metadata have lost their original source.", "metadata_original_missing")
    return(NULL)
  }
  if (!is.list(record) || !identical(record[["version"]], 1L) ||
      !all(c("ws_id", "unit_id", columns) %in% names(record))) {
    fail("Invalid original metadata record.")
  }
  for (key in c("ws_id", "unit_id")) {
    owner <- unit[[key]]
    saved <- record[[key]]
    if (!is.atomic(owner) || length(owner) != 1L || is.na(owner) ||
        !is.atomic(saved) || length(saved) != 1L || is.na(saved) ||
        !identical(as.character(owner), as.character(saved))) {
      fail("Original metadata do not belong to this workspace and unit.")
    }
  }
  if (!all(vapply(record[columns], is.data.frame, logical(1)))) {
    fail("Original metadata must contain both profile tables and the item inventory.")
  }
  original_fields <- c("profile_id", "profile_entry_id", "value_id", "value_index", "value_text",
                       "value_saved_label", "value_raw_annotation", "value_saved_display", "value_source")
  for (column in columns[1:2]) {
    profile <- record[[column]]
    if (identical(attr(profile, "metadata_details"), FALSE) ||
        (nrow(profile) && (!all(original_fields %in% names(profile)) || !is.list(profile$value_source) ||
                          !all(vapply(profile$value_source, function(source) is.list(source) && length(source) > 0L,
                                      logical(1)))))) {
      fail("Original metadata contain a compact profile or lack original values.")
    }
    attr(record[[column]], "metadata_details") <- NULL
  }
  tibble::as_tibble(lapply(record[columns], function(table) list(table)))
}

metadata_restore_profiles <- function(units) {
  columns <- c("unit_profiles", "items_profiles", "items_list")
  for (i in seq_len(nrow(units))) {
    original <- metadata_original_profiles(units[i, , drop = FALSE])
    if (is.null(original)) next
    for (column in columns) {
      if (!column %in% names(units)) units[[column]] <- vector("list", nrow(units))
      units[[column]][i] <- original[[column]]
    }
  }
  units
}

metadata_store_original <- function(units) {
  columns <- c("unit_profiles", "items_profiles", "items_list")
  records <- lapply(seq_len(nrow(units)), function(i) {
    if (!all(c("ws_id", "unit_id", columns) %in% names(units))) {
      rlang::abort("Complete profile tables and item inventory are required to retain originals.",
                   class = "metadata_original_missing")
    }
    record <- c(list(version = 1L, ws_id = units$ws_id[[i]], unit_id = units$unit_id[[i]]),
                lapply(units[columns], function(column) column[[i]]))
    # Apply the same source validation to records we create and records we read.
    owner <- units[i, c("ws_id", "unit_id"), drop = FALSE]
    owner$metadata_original <- list(record)
    validated <- metadata_original_profiles(owner)
    record[columns] <- lapply(validated, function(column) column[[1L]])
    record
  })
  units$metadata_original <- records
  units
}

metadata_project_profiles <- function(units, metadata_details) {
  columns <- c("unit_profiles", "items_profiles", "items_list")
  # A direct compact-to-full toggle may need restoration. Already complete,
  # freshly resolved tables always take precedence over a previous record.
  for (i in seq_len(nrow(units))) {
    missing <- vapply(columns, function(column) {
      !column %in% names(units) || !is.data.frame(units[[column]][[i]]) ||
        identical(attr(units[[column]][[i]], "metadata_details"), FALSE)
    }, logical(1))
    if (!any(missing)) next
    original <- metadata_original_profiles(units[i, , drop = FALSE])
    if (is.null(original)) {
      rlang::abort("Complete original metadata are required to prepare this profile view.",
                   class = "metadata_original_missing")
    }
    for (column in columns[missing]) {
      if (!column %in% names(units)) units[[column]] <- vector("list", nrow(units))
      units[[column]][i] <- original[[column]]
    }
  }
  units <- metadata_store_original(units)
  if (metadata_details) return(units)
  visible <- list(profile_id = NA_character_, profile_is_current = NA,
                  profile_order = NA_integer_, profile_name = NA_character_,
                  value_id = NA_character_, value_text = NA_character_)
  for (column in intersect(columns[1:2], names(units))) {
    fields <- if (column == "items_profiles") c(list(item_no = NA_integer_), visible) else visible
    units[[column]] <- lapply(units[[column]], function(profile) {
      for (field in setdiff(names(fields), names(profile))) profile[[field]] <- rep(fields[[field]], nrow(profile))
      profile <- profile[names(fields)]
      attr(profile, "metadata_details") <- FALSE
      profile
    })
  }
  units
}
