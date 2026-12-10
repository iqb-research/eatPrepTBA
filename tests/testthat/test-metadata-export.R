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

test_that("original requests retain numbered Leitidee and distinct numbered standards in exports", {
  url <- "https://w3id.org/iqb/v51/im"
  fields <- tibble::tibble(
    profile_entry_id = c("leitidee", "primary", "secondary"),
    profile_name = c("Leitidee", "Bildungsstandard", "Bildungsstandards_sekundaer"),
    profile_label = c("Leitidee", "Bildungsstandard", "Bildungsstandards sekundaer"),
    profile_type = "vocabulary", multiple = c(FALSE, FALSE, TRUE), vocabulary_url = url
  )
  vocabulary <- tibble::tibble(
    id = paste0(url, c("/leitidee", "/primary", "/s1", "/s2", "/s3")),
    label = c("Leitidee Daten und Zufall", "Primaerer Standard", "Erster", "Zweiter", "Dritter"),
    notations = list("5", "3.1.1", "1.1.1.2", "1.2", "1.3")
  )
  entries <- list(
    export_entry("leitidee", "Leitidee", vocabulary$id[1], "Leitidee Daten und Zufall"),
    export_entry("primary", "Bildungsstandard", vocabulary$id[2], "Primaerer Standard"),
    export_entry("secondary", "Bildungsstandards sekundaer", vocabulary$id[3:5], c("Erster", "Zweiter", "Dritter"))
  )
  units <- export_fixture(fields, entries, vocabulary)
  testthat::local_mocked_bindings(
    load_metadata_snapshot = function(...) stop("The complete snapshot must be reused"),
    .package = "eatPrepTBA"
  )
  out <- add_metadata(units)
  for (scope in c("unit", "item")) {
    values <- out[[paste0(scope, "_metadata")]][[1L]]
    expect_identical(values$Leitidee, "5 Leitidee Daten und Zufall")
    expect_identical(values$Bildungsstandard, "3.1.1 Primaerer Standard")
    expect_identical(values$Bildungsstandards_sekundaer[[1L]], c("1.1.1.2 Erster", "1.2 Zweiter", "1.3 Dritter"))
    details <- out[[paste0(scope, "_metadata_details")]][[1L]]
    expect_identical(details$value_id, vocabulary$id)
    expect_identical(details$value_saved_label, c("Leitidee Daten und Zufall", "Primaerer Standard", "Erster", "Zweiter", "Dritter"))
  }
  expect_identical(nrow(out), 1L)
  expect_identical(attr(out, "metadata_snapshot"), attr(units, "metadata_snapshot"))
})

test_that("stable field IDs disambiguate normalized names without merging selections", {
  url <- "https://w3id.org/iqb/v51/im"
  fields <- tibble::tibble(
    profile_entry_id = c("a", "b"), profile_name = "Thema_A",
    profile_label = c("Thema A", "Thema-A"), profile_type = "vocabulary",
    multiple = FALSE, vocabulary_url = url
  )
  units <- export_fixture(fields, list(
    export_entry("a", "Thema A", paste0(url, "/known"), "Alt"),
    export_entry("b", "Thema-A", paste0(url, "/known"), "Alt")
  ))
  out <- add_metadata(units)
  expect_named(out$unit_metadata[[1L]], c("Thema_A__a", "Thema_A__b"))
  expect_identical(out$unit_metadata[[1L]]$Thema_A__a, "5 Bekannt")
  expect_identical(out$unit_metadata[[1L]]$Thema_A__b, "5 Bekannt")
  expect_identical(out$unit_metadata_details[[1L]]$profile_entry_id, c("a", "b"))
  names_forward <- metadata_output_names(fields |> dplyr::mutate(profile_url = "profile"))
  names_reverse <- metadata_output_names(fields[2:1, ] |> dplyr::mutate(profile_url = "profile"))
  expect_identical(names_forward, rev(names_reverse))
})

test_that("a preserved removed concept remains a valid exported factor level", {
  units <- export_fixture(entries = list(export_entry(
    "topic", "Thema", "https://w3id.org/iqb/v51/im/removed", "Gespeicherter Titel"
  )))
  out <- add_metadata(units)
  for (scope in c("unit", "item")) {
    value <- out[[paste0(scope, "_metadata")]][[1L]]$Thema
    definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
    levels <- levels(definitions$metadata_levels[[1L]]$value_label)
    expect_identical(value, "Gespeicherter Titel")
    expect_identical(levels, c("5 Bekannt", "Gespeicherter Titel"))
    expect_false(anyNA(factor(value, levels = levels)))
    expect_identical(out[[paste0(scope, "_metadata_details")]][[1L]]$value_status, "concept_missing")
  }
})

test_that("annotations remain separate from controlled exported labels and levels", {
  units <- export_fixture(entries = list(export_entry(
    "topic", "Thema", "https://w3id.org/iqb/v51/im/known", "Alter Titel", annotation = "Eigene Notiz"
  )))
  out <- add_metadata(units)
  expect_identical(out$unit_metadata[[1L]]$Thema, "5 Bekannt")
  expect_identical(out$unit_metadata_details[[1L]]$value_annotation, "Eigene Notiz")
  expect_identical(out$unit_metadata_details[[1L]]$value_raw_annotation, "Eigene Notiz")
  expect_false("Eigene Notiz" %in% levels(extract_metadata(out)$unit_md_profile$metadata_levels[[1L]]$value_label))
})

test_that("unexpected multiple selections fail without multiplying rows or changing input", {
  units <- export_fixture(entries = list(export_entry(
    "topic", "Thema", rep("https://w3id.org/iqb/v51/im/known", 2L), c("A", "B")
  )))
  saved <- units
  expect_error(add_metadata(units), class = "metadata_cardinality_error")
  expect_identical(units, saved)
})

test_that("a present unmatched field ID never falls back to a matching name", {
  units <- export_fixture(entries = list(export_entry(
    "different-id", "Thema", "https://w3id.org/iqb/v51/im/known", "Alt"
  )))
  expect_error(add_metadata(units), class = "metadata_field_unresolved")
})

test_that("missing item profiles and empty selected units retain predictable tables", {
  units <- export_fixture()
  settings <- attr(units, "ws_settings")
  settings$item_md_profile <- NA_character_
  attr(units, "ws_settings") <- settings
  units$items_profiles[[1L]] <- empty_items_profiles()
  out <- add_metadata(units)
  expect_identical(nrow(out$item_metadata[[1L]]), 1L)
  expect_identical(out$item_metadata[[1L]]$item_id, "I1")
  expect_identical(nrow(out$item_metadata_details[[1L]]), 0L)
  expect_identical(nrow(extract_metadata(out)$item_md_profile), 0L)
  empty <- units[0, ]
  testthat::local_mocked_bindings(load_metadata_snapshot = function(...) stop("No resources needed"), .package = "eatPrepTBA")
  empty_out <- add_metadata(empty)
  expect_identical(nrow(empty_out), 0L)
  expect_length(empty_out$item_metadata, 0L)
  expect_identical(nrow(extract_metadata(empty_out)$unit_md_profile), 0L)
})

test_that("mixed workspace cardinalities retain list-columns consistently", {
  first <- export_fixture()
  second <- export_fixture(entries = list(export_entry(
    "topic", "Thema", rep("https://w3id.org/iqb/v51/im/known", 2L), c("A", "B")
  )))
  second$ws_id <- 2L
  other_url <- "https://example.org/multiple-profile"
  for (column in c("unit_profiles", "items_profiles")) second[[column]][[1L]]$profile_id <- other_url
  units <- dplyr::bind_rows(first, second)
  settings <- attr(first, "ws_settings")
  attr(units, "ws_settings") <- dplyr::bind_rows(settings, tibble::tibble(
    ws_id = 2L, item_md_profile = other_url, unit_md_profile = other_url
  ))
  snapshot <- attr(first, "metadata_snapshot")
  fields <- snapshot$profiles[[1L]]
  fields$multiple <- TRUE
  snapshot$profiles[[other_url]] <- fields
  attr(units, "metadata_snapshot") <- snapshot
  out <- add_metadata(units)
  expect_identical(nrow(out), 2L)
  expect_identical(out$unit_metadata[[1L]]$Thema, list("5 Bekannt"))
  expect_identical(out$unit_metadata[[2L]]$Thema, list(c("5 Bekannt", "5 Bekannt")))
})

test_that("generated field names do not collide with literal names or item identities", {
  fields <- tibble::tibble(
    profile_url = "profile", profile_entry_id = c("a", "b", "c", "d"),
    profile_name = c("Thema", "Thema", "Thema__a", "item_id")
  )
  names <- metadata_output_names(fields)
  expect_false(anyDuplicated(names) > 0L)
  expect_false("item_id" %in% names)
  expect_identical(names, rev(metadata_output_names(fields[4:1, ])))
})

test_that("prepared output is never reinterpreted as raw Studio metadata", {
  out <- add_metadata(export_fixture())
  testthat::local_mocked_bindings(
    load_metadata_snapshot = function(...) stop("No new snapshot is needed"),
    read_metadata = function(...) stop("Rendered text is not raw metadata"),
    .package = "eatPrepTBA"
  )
  expect_identical(add_metadata(out), out)
})

test_that("blank current labels cannot strand a preserved legacy value outside its levels", {
  units <- export_fixture(vocabulary = tibble::tibble(
    id = "https://w3id.org/iqb/v51/im/known", label = NA_character_, notations = list(character())
  ))
  for (scope in c("unit_profiles", "items_profiles")) {
    rows <- units[[scope]][[1L]]
    rows$value_text <- "9 Farben"
    units[[scope]][[1L]] <- dplyr::select(rows, dplyr::any_of(c("item_no", "profile_id", "profile_name", "value_id", "value_text")))
  }
  out <- add_metadata(units)
  for (scope in c("unit", "item")) {
    value <- out[[paste0(scope, "_metadata")]][[1L]]$Thema
    labels <- extract_metadata(out)[[paste0(scope, "_md_profile")]]$metadata_levels[[1L]]$value_label
    expect_identical(value, "9 Farben")
    expect_identical(levels(labels), "9 Farben")
    expect_false(anyNA(factor(value, levels = levels(labels))))
  }
})

test_that("factor ordering stays local to each workspace profile", {
  first <- export_fixture()
  second <- export_fixture()
  second$ws_id <- 2L
  other_profile <- "https://example.org/other-profile"
  other_vocab <- "https://example.org/other-vocabulary"
  for (scope in c("unit_profiles", "items_profiles")) {
    second[[scope]][[1L]]$profile_id <- other_profile
    second[[scope]][[1L]]$value_id <- paste0(other_vocab, "/z")
  }
  units <- dplyr::bind_rows(first, second)
  attr(units, "ws_settings") <- dplyr::bind_rows(attr(first, "ws_settings"), tibble::tibble(
    ws_id = 2L, item_md_profile = other_profile, unit_md_profile = other_profile
  ))
  snapshot <- attr(first, "metadata_snapshot")
  fields <- snapshot$profiles[[1L]]
  fields$vocabulary_url <- other_vocab
  snapshot$profiles[[other_profile]] <- fields
  snapshot$vocabularies[[other_vocab]] <- tibble::tibble(
    id = paste0(other_vocab, c("/z", "/a")), label = c("Zuerst", "Danach"),
    notations = list(character(), character())
  )
  attr(units, "metadata_snapshot") <- snapshot
  out <- add_metadata(units)
  definitions <- extract_metadata(out)$unit_md_profile
  expect_identical(levels(definitions$metadata_levels[[1L]]$value_label), "5 Bekannt")
  expect_identical(levels(definitions$metadata_levels[[2L]]$value_label), c("Zuerst", "Danach"))
})
