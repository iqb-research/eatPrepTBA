# unit_keys selects units across workspaces. It does not specify a test design.
studio_export_selection <- function(workspace, unit_keys, xml = FALSE) {
  checkmate::assert_character(unit_keys, null.ok = TRUE, any.missing = FALSE,
                              min.len = 1, min.chars = 1)
  workspaces <- list_units(workspace)
  workspaces <- Filter(function(ws) length(ws$units) > 0L, workspaces)
  if (!length(workspaces)) {
    cli::cli_abort("No units are available in the selected Studio workspace(s).")
  }
  units <- dplyr::bind_rows(lapply(workspaces, function(ws) {
    tibble::tibble(
      ws_id = ws$ws_id, ws_label = ws$ws_label,
      unit_id = purrr::map_int(ws$units, "unit_id"),
      unit_key = purrr::map_chr(ws$units, "unit_key", .default = NA_character_),
      unit_label = purrr::map_chr(ws$units, "unit_label", .default = NA_character_)
    )
  }))
  warn_studio_unit_keys(units, unit_keys)
  if (!is.null(unit_keys)) {
    unknown <- setdiff(unit_keys, units$unit_key)
    if (length(unknown)) {
      cli::cli_abort(c(
        "Unknown {.arg unit_keys} in the selected Studio workspace(s): {.val {unknown}}.",
        "i" = "Use the exact keys returned by {.fn list_units}, including case."
      ), class = "eatPrepTBA_unknown_unit_keys", unit_keys = unknown)
    }
    units <- units[units$unit_key %in% unit_keys, ]
  }
  if (xml) {
    invalid <- units[!studio_xml_ids_valid(units$unit_key), ]
    if (nrow(invalid)) {
      details <- sprintf("workspace %s, unit %s, key '%s'", invalid$ws_id, invalid$unit_id, invalid$unit_key)
      cli::cli_abort(c("Invalid XML unit ID(s) for Testcenter.", "x" = "{.and {details}}"),
                     class = "eatPrepTBA_invalid_xml_unit_id", units = invalid)
    }
    if (anyDuplicated(units[c("ws_id", "unit_key")])) {
      cli::cli_abort("Duplicate unit keys within a workspace would overwrite XML files in the ZIP.")
    }
  }
  lapply(unique(units$ws_id), function(id) {
    selection <- units[units$ws_id == id, ]
    list(ws_id = id, ws_label = selection$ws_label[[1L]],
         units = selection$unit_id, keys = selection$unit_key)
  })
}

# libxml2 also handles non-ASCII names and the XSD whitespace rules. One
# document per key avoids imposing uniqueness across different XML files.
studio_xml_ids_valid <- function(keys) {
  schema <- xml2::read_xml(paste0(
    '<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema">',
    '<xs:element name="Id" type="xs:ID"/></xs:schema>'
  ), options = "NONET")
  vapply(keys, function(key) {
    if (is.na(key)) return(FALSE)
    id <- xml2::xml_new_root("Id")
    xml2::xml_text(id) <- key
    isTRUE(xml2::xml_validate(id, schema))
  }, logical(1), USE.NAMES = FALSE)
}

# Studio sends the XML ZIP as text/html on some versions. Read the actual
# entries without extracting paths from the archive onto the filesystem.
studio_check_zip <- function(path, keys, booklet) {
  entries <- utils::unzip(path, list = TRUE)$Name
  # AdmZip writes UTF-8. In non-UTF-8 locales unzip() can return unmarked
  # bytes. Compare decoded names but pass the original bytes back to unz().
  names_utf8 <- entries
  Encoding(names_utf8) <- "UTF-8"
  expected <- paste0(keys, ".xml")
  files <- which(endsWith(names_utf8, ".xml"))
  missing_files <- setdiff(expected, names_utf8)
  if (length(missing_files)) {
    cli::cli_abort("The downloaded ZIP is missing unit files {.val {missing_files}}.")
  }
  xml_files <- names_utf8[files]
  if (anyDuplicated(xml_files)) {
    duplicate_files <- unique(xml_files[duplicated(xml_files)])
    cli::cli_abort("The downloaded ZIP contains duplicate XML files {.val {duplicate_files}}.")
  }
  # Read only one XML entry at a time. Players, definitions and resource
  # packages can be large and never need to be unpacked to check the IDs.
  booklet_ids <- NULL
  roots <- character(length(files))
  for (j in seq_along(files)) {
    i <- files[j]
    doc <- xml2::read_xml(unz(path, entries[i]), options = "NONET")
    root <- xml2::xml_name(doc)
    roots[j] <- root
    index <- match(names_utf8[i], expected)
    if (!is.na(index)) {
      id <- xml2::xml_text(xml2::xml_find_all(doc, "/Unit/Metadata/Id"))
      if (!identical(id, keys[index])) {
        cli::cli_abort("The downloaded Unit/Metadata/Id does not match {.val {keys[index]}}.")
      }
    } else if (root == "Unit") {
      cli::cli_abort("The downloaded ZIP contains an unexpected unit {.file {entries[i]}}.")
    } else if (booklet && root == "Booklet") {
      booklet_ids <- xml2::xml_attr(xml2::xml_find_all(doc, "/Booklet/Units//Unit"), "id")
    }
  }
  if (booklet && (sum(roots == "Booklet") != 1L || sum(roots == "Testtakers") != 1L)) {
    cli::cli_abort("Testcenter logins were requested. The ZIP must contain one booklet XML and one testtakers XML.")
  }
  invisible(booklet_ids)
}

# Check only the references in Studio's optional booklet, after the unit files
# have been saved. A workspace listing cannot tell us the intended test order.
warn_studio_booklet <- function(ids, keys, ws_id, path) {
  unnamed <- is.na(ids) | !nzchar(trimws(ids))
  ids <- ids[!unnamed]
  missing <- setdiff(keys, ids)
  unexpected <- setdiff(ids, keys)
  duplicates <- unique(ids[duplicated(ids)])
  unidentified <- sum(unnamed)
  if (!length(missing) && !length(unexpected) && !length(duplicates) && !unidentified) {
    return(invisible(NULL))
  }

  cli::cli_warn(
    c(
      "Check the Studio booklet for workspace {ws_id} before using it in Testcenter.",
      if (length(missing)) c("x" = "The booklet omits {.val {missing}}."),
      if (length(unexpected)) c("x" = "The booklet refers to {.val {unexpected}} outside your selection."),
      if (length(duplicates)) c("x" = "The booklet lists {.val {duplicates}} more than once."),
      if (unidentified) c("x" = "{unidentified} booklet entr{?y/ies} without a unit ID."),
      "i" = "All selected unit files are available in {.file {path}}. You can use them with your own booklets."
    ),
    class = "eatPrepTBA_studio_booklet_problem", ws_id = ws_id, path = path,
    missing = missing, unexpected = unexpected, duplicates = duplicates,
    unidentified = unidentified
  )
}

# Keep all renames on one volume. A target open in another application may
# refuse a rename on Windows. If restoring fails, keep the backup accessible.
studio_install_zip <- function(staged, dest, rename = file.rename) {
  if (dir.exists(dest)) cli::cli_abort("ZIP destination {.path {dest}} is a directory.")
  backup <- NULL
  if (file.exists(dest)) {
    backup <- tempfile("studio-backup-", tmpdir = dirname(dest), fileext = ".zip")
    on.exit({
      if (file.exists(backup) && !suppressWarnings(rename(backup, dest))) {
        cli::cli_abort("Could not restore {.file {dest}}. The original is at {.file {backup}}.")
      }
    })
    if (!suppressWarnings(rename(dest, backup))) {
      cli::cli_abort("Could not back up {.file {dest}}. The existing ZIP is unchanged.")
    }
  }
  if (!suppressWarnings(rename(staged, dest))) {
    cli::cli_abort("Could not replace {.file {dest}}.")
  }
  on.exit(NULL)
  if (!is.null(backup)) unlink(backup)
  invisible(NULL)
}

studio_download_zip <- function(req, dest, keys, booklet) {
  staged <- tempfile("studio-export-", tmpdir = dirname(dest), fileext = ".zip")
  on.exit(unlink(staged))
  response <- httr2::req_perform(req, path = staged)
  status <- httr2::resp_status(response)
  if (status != 200L) cli::cli_abort("Unexpected HTTP status {status} for the Studio ZIP.")
  booklet_ids <- studio_check_zip(staged, keys, booklet)
  studio_install_zip(staged, dest)
  invisible(booklet_ids)
}
