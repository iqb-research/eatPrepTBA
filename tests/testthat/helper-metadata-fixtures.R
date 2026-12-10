# Synthetic metadata only; no external resources are accessed.
export_fixture <- function(fields = NULL, entries = NULL, vocabulary = NULL) {
  url <- "https://w3id.org/iqb/v51/im"
  profile_url <- "https://example.org/metadata-profile"
  if (is.null(fields)) {
    fields <- tibble::tibble(
      profile_entry_id = "topic", profile_name = "Thema", profile_label = "Thema",
      profile_type = "vocabulary", multiple = FALSE, vocabulary_url = url
    )
  }
  if (is.null(vocabulary)) {
    vocabulary <- tibble::tibble(
      id = paste0(url, "/known"), label = "Bekannt", notations = list("5")
    )
  }
  if (is.null(entries)) entries <- list(export_entry("topic", "Thema", vocabulary$id[1L], "Alt"))
  raw <- list(
    profiles = list(list(profileId = profile_url, order = 0L, entries = entries)),
    items = list(list(id = "I1", profiles = list(list(profileId = profile_url, order = 0L, entries = entries))))
  )
  units <- dplyr::bind_cols(tibble::tibble(ws_id = 1L, unit_id = 1L, unit_key = "U1"), prepare_metadata(raw))
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, item_md_profile = profile_url, unit_md_profile = profile_url
  )
  attr(units, "metadata_snapshot") <- new_metadata_snapshot(
    profiles = stats::setNames(list(fields), profile_url),
    vocabularies = stats::setNames(list(vocabulary), url)
  )
  units
}

export_entry <- function(field, name, ids, labels, annotation = NULL, display = NULL) {
  list(
    id = field, label = name, valueAsText = display,
    value = unname(Map(function(id, label) list(id = id, label = label, annotation = annotation), ids, labels))
  )
}
