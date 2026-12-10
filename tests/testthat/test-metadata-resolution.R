resolution_fixture <- function(entries, labels, codes, ids = NULL) {
  url <- "https://w3id.org/iqb/v51/im"
  if (is.null(ids)) ids <- paste0(url, "/", seq_along(labels))
  profile <- list(profileId = "profile", entries = entries)
  raw <- list(profiles = list(profile), items = list(list(id = "item-5", profiles = list(profile))))
  units <- dplyr::bind_cols(tibble::tibble(ws_id = 1L, unit_id = 1L), prepare_metadata(raw))
  attr(units, "ws_settings") <- tibble::tibble(ws_id = 1L, unit_md_profile = "profile", item_md_profile = "profile")
  fields <- tibble::tibble(
    profile_entry_id = vapply(entries, function(x) x$id, character(1)),
    profile_name = vapply(entries, function(x) clean_profile_name(x$label, x$id), character(1)),
    profile_label = vapply(entries, function(x) read_text_value(x$label), character(1)),
    profile_type = "vocabulary", multiple = lengths(lapply(entries, function(x) x$value)) > 1L,
    vocabulary_url = url
  )
  snapshot <- list(
    profiles = list(profile = fields),
    vocabularies = stats::setNames(list(tibble::tibble(id = ids, label = labels, notations = codes)), url)
  )
  list(units = units, snapshot = snapshot, raw = raw)
}

resolution_entry <- function(field, name, ids, labels, annotations = NULL, display = NULL) {
  annotations <- rep_len(rlang::`%||%`(annotations, NA_character_), length(ids))
  list(id = field, label = name, valueAsText = display,
       value = unname(Map(function(id, label, annotation) {
         list(id = id, label = label, annotation = annotation)
       }, ids, labels, annotations)))
}

test_that("Leitidee and distinct primary and secondary standards have their own current codes", {
  ids <- paste0("https://w3id.org/iqb/v51/im/", 1:4)
  entries <- list(
    resolution_entry("leitidee", "Leitidee", ids[1], "Leitidee Daten und Zufall"),
    resolution_entry("primary", "Bildungsstandard primaer", ids[2], "Alter Primaerstandard"),
    resolution_entry("secondary", "Bildungsstandards sekundaer", ids[3:4], c("Alt A", "Alt B"))
  )
  fixture <- resolution_fixture(entries,
    c("Leitidee Daten und Zufall", "Primaerstandard", "Sekundaerstandard A", "Sekundaerstandard B"),
    list("5", "3.1.1", "1.1.1.2", "3.4.2"), ids)
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)
  expected <- c("5 Leitidee Daten und Zufall", "3.1.1 Primaerstandard", "1.1.1.2 Sekundaerstandard A", "3.4.2 Sekundaerstandard B")
  for (scope in c("unit_profiles", "items_profiles")) {
    expect_identical(out[[scope]][[1]]$value_id, ids)
    expect_identical(out[[scope]][[1]]$value_text, expected)
    expect_identical(out[[scope]][[1]]$value_index, c(1L, 1L, 1L, 2L))
    expect_identical(out[[scope]][[1]]$value_source, fixture$units[[scope]][[1]]$value_source)
  }
})

test_that("current concepts replace copied letter labels and preserve raw sources", {
  ids <- paste0("https://w3id.org/iqb/v51/im/", 1:2)
  entry <- resolution_entry("topic", "Thema", ids[1], "B Farben")
  fixture <- resolution_fixture(list(entry), c("Formen", "Farben"), list("A", "B"), ids)
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)$unit_profiles[[1]]
  expect_identical(out$value_text, "A Formen")
  expect_identical(out$value_saved_label, "B Farben")
  expect_identical(out$value_source[[1]]$selection, entry$value[[1]])
})

test_that("notation removal and repeated renumbering recompute from original values", {
  id <- "https://w3id.org/iqb/v51/im/1"
  entry <- resolution_entry("topic", "Thema", id, "Formen", "5")
  fixture <- resolution_fixture(list(entry), "Formen", list("5"), id)
  cached <- resolve_metadata_profiles(fixture$units, fixture$snapshot)
  expect_identical(cached$unit_profiles[[1]]$value_text, "5 Formen")
  expect_identical(cached$unit_profiles[[1]]$annotation_status, "notation")
  for (code in list("6", character(), "L 5")) {
    fixture$snapshot$vocabularies[[1]]$notations <- list(code)
    refreshed <- resolve_metadata_profiles(cached, fixture$snapshot)
    fresh <- resolve_metadata_profiles(fixture$units, fixture$snapshot)
    expect_identical(refreshed, fresh)
    expect_identical(resolve_metadata_profiles(refreshed, fixture$snapshot), refreshed)
    expected <- if (length(code)) paste(code, "Formen") else "Formen"
    expect_identical(refreshed$unit_profiles[[1]]$value_text, expected)
    expect_identical(refreshed$unit_profiles[[1]]$value_annotation, "5")
    expect_identical(refreshed$unit_profiles[[1]]$annotation_status, "ambiguous")
    cached <- refreshed
  }
})

test_that("manual annotations are separate from current vocabulary displays", {
  id <- "https://w3id.org/iqb/v51/im/1"
  annotation <- "  Eigener Hinweis  "
  fixture <- resolution_fixture(list(resolution_entry("topic", "Thema", id, "Alt", annotation)),
                                "Aktueller Titel", list("IV"), id)
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)$unit_profiles[[1]]
  expect_identical(out$value_text, "IV Aktueller Titel")
  expect_identical(out$value_annotation, annotation)
  expect_identical(out$value_raw_annotation, annotation)
  expect_identical(out$annotation_status, "ambiguous")
})

test_that("imported multilingual text and unmatched legacy display retain their sources", {
  selected <- list(id = "https://example.test/concept", text = list(
    list(lang = "en", value = "Imported title"), list(lang = "de", value = "Importierter Titel")))
  values <- read_entry_values(list(value = list(selected)))
  expect_identical(values$value_text, "Importierter Titel")
  expect_identical(values$value_source[[1]]$selection, selected)

  display <- list(list(lang = "de", value = "Only first display"))
  values <- read_entry_values(list(value = list(selected, list(id = "second", label = "Second")), valueAsText = display))
  expect_identical(values$value_text, c("Importierter Titel", "Second"))
  expect_true(all(is.na(values$value_saved_display)))
  expect_identical(values$value_source[[1]]$entry_display, display)
  expect_identical(values$value_source[[2]]$entry_display, display)
})

test_that("external marked displays survive unavailable vocabularies with separate annotation", {
  entry <- resolution_entry("grade", "Klasse", "https://example.test/grade/4", "Klasse 4", "G4", "{G4} Klasse 4")
  fixture <- resolution_fixture(list(entry), character(), list())
  out <- resolve_metadata_profiles(fixture$units, NULL)$unit_profiles[[1]]
  expect_identical(out$value_text, "G4 Klasse 4")
  expect_identical(out$value_annotation, "G4")
  expect_identical(out$value_saved_display, "{G4} Klasse 4")
  expect_identical(out$value_status, "unavailable")
})

test_that("published alias choices are stable and never duplicate their prefix", {
  values <- metadata_concept_values(
    c("N Formen", "4 Farben", "Formen", "II: Formen", "K A Formen"),
    list(c("N", "K"), "5", c("Z", "A"), "II", c("K", "K A")),
    annotations = c("K", NA, NA, NA, NA)
  )
  expect_identical(values$value_text, c("K Formen", "5 4 Farben", "A Formen", "II Formen", "K A Formen"))
  expect_identical(values$value_notation, c("K", "5", "A", "II", "K A"))
  expect_identical(format_metadata_value(c("{3.1} Titel", "3.1: Titel", "3.1 Titel", "3.10 Titel"), "3.1"),
                   c("3.1 Titel", "3.1 Titel", "3.1 Titel", "3.1 3.10 Titel"))
  expect_identical(metadata_concept_values("5 5 Farben", list("5"))$value_text, "5 5 Farben")
  expect_identical(metadata_concept_values("N 5 Farben", list(c("N", "5")), annotations = "5")$value_text,
                   "5 5 Farben")
})

test_that("legacy numeric labels are interpreted only for educational standards", {
  values <- metadata_concept_values(c("1.1.1.2 Standard", "4 Farben"), list(character(), character()),
                                    fields = c("Bildungsstandards_sekundaer", "Thema"))
  expect_identical(values$value_text, c("1.1.1.2 Standard", "4 Farben"))
  expect_identical(values$value_notation, c("1.1.1.2", NA_character_))
})

test_that("published code boundaries recognize nonbreaking spaces", {
  values <- metadata_concept_values(
    c("5\u00a0Titel", "5.\u202fTitel", "{5}\u00a0Titel", "5\u00a05 Farben", "5.1\u00a0Titel"),
    rep(list("5"), 5L)
  )
  expect_identical(values$value_text,
                   c("5 Titel", "5 Titel", "5 Titel", "5 5 Farben", "5 5.1\u00a0Titel"))
  expect_identical(values$value_notation, rep("5", 5L))
})

test_that("annotation-only values stay separate and missing concepts retain saved titles", {
  values <- read_entry_values(list(value = list(list(id = "x", annotation = "My note"))))
  expect_true(is.na(values$value_text))
  expect_identical(values$value_annotation, "My note")
  with_display <- read_entry_values(list(
    value = list(list(id = "x", label = "Title", annotation = "My note")), valueAsText = "My note"
  ))
  expect_identical(with_display$value_text, "Title")
  expect_identical(with_display$value_saved_display, "My note")
  id <- "https://w3id.org/iqb/v51/im/absent"
  fixture <- resolution_fixture(list(resolution_entry("topic", "Thema", id, "Saved title")),
                                "Known", list("K"))
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)$unit_profiles[[1]]
  expect_identical(out$value_text, "Saved title")
  expect_identical(out$value_status, "concept_missing")
  fixture$snapshot$vocabularies[[1]] <- fixture$snapshot$vocabularies[[1]][0, ]
  empty_vocabulary <- resolve_metadata_profiles(fixture$units, fixture$snapshot)$unit_profiles[[1]]
  expect_identical(empty_vocabulary$value_status, "concept_missing")
  expect_identical(empty_vocabulary$value_text, "Saved title")
})

test_that("blank published labels keep known source text and expose missing labels", {
  id <- "https://w3id.org/iqb/v51/im/1"
  fixture <- resolution_fixture(list(resolution_entry("topic", "Thema", id, NA_character_, display = "9 Farben")),
                                "", list(character()), id)
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)$unit_profiles[[1]]
  expect_identical(out$value_text, "9 Farben")
  expect_identical(out$value_status, "label_missing")
  expect_true(is.na(out$value_notation))
})

test_that("field renaming follows stable IDs without changing selection identities", {
  fixture <- resolution_fixture(list(resolution_entry("stable", "Alter Name", "https://w3id.org/iqb/v51/im/1", "Saved")),
                                "Published", list("5"))
  fixture$snapshot$profiles$profile$profile_name <- "Neuer_Name"
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)$unit_profiles[[1]]
  expect_identical(out$profile_entry_id, "stable")
  expect_identical(out$profile_name, "Neuer_Name")
  expect_identical(out$value_id, "https://w3id.org/iqb/v51/im/1")
})

test_that("old tables are adapted once without claiming their displays are raw labels", {
  old <- tibble::tibble(profile_name = "Thema", value_id = "https://example.test/x", value_text = "7 Saved")
  out <- resolve_metadata_profiles(tibble::tibble(unit_profiles = list(old)), NULL)
  expect_identical(out$unit_profiles[[1]]$value_text, "7 Saved")
  expect_true(is.na(out$unit_profiles[[1]]$value_saved_label))
  expect_identical(out$unit_profiles[[1]]$value_source[[1]]$origin, "legacy_cache")
  expect_identical(resolve_metadata_profiles(out, NULL), out)
})

test_that("mixed historical and current rows preserve each source independently", {
  old <- tibble::tibble(profile_name = "Thema", value_id = "https://example.test/old",
                       value_text = "7 Original legacy title")
  current <- read_profile_entries(list(profileId = "profile", entries = list(
    resolution_entry("topic", "Thema", "https://example.test/current", "Current title")
  )))
  mixed <- dplyr::bind_rows(old, current)
  expect_null(mixed$value_source[[1]])
  out <- resolve_metadata_profiles(tibble::tibble(unit_profiles = list(mixed)), NULL)
  values <- out$unit_profiles[[1]]
  expect_identical(values$value_text, c("7 Original legacy title", "Current title"))
  expect_identical(values$value_saved_display[[1]], "7 Original legacy title")
  expect_true(is.na(values$value_saved_label[[1]]))
  expect_identical(values$value_source[[1]]$origin, "legacy_cache")
  expect_identical(values$value_source[[2]], current$value_source[[1]])
  expect_identical(values$value_status, c("unavailable", "unavailable"))
  expect_identical(resolve_metadata_profiles(out, NULL), out)
})

test_that("repeated concepts retain field, alias and source context", {
  ids <- paste0("https://w3id.org/iqb/v51/im/", c("number", "aliases", "blank"))
  displays <- lapply(c("L Saved", "L Saved", "A Saved", "L Saved"),
                     function(text) list(lang = "de", value = text))
  entries <- list(
    resolution_entry("standard", "Bildungsstandard primaer", ids[1], "Saved"),
    resolution_entry("topic", "Thema", ids[1], "Saved"),
    resolution_entry("aliases", "Aliasse", rep(ids[2], 4L), rep("Saved", 4L),
                     annotations = c("L", "A", NA, NA), display = displays),
    resolution_entry("blank", "Ohne Titel", rep(ids[3], 2L), c("First source", "Second source"))
  )
  fixture <- resolution_fixture(entries, c("3.1 Standard", "Title", NA_character_),
                                list(character(), c("A", "L"), "7"), ids)
  out <- resolve_metadata_profiles(fixture$units, fixture$snapshot)
  for (scope in c("unit_profiles", "items_profiles")) {
    values <- out[[scope]][[1L]]
    expect_identical(values$value_notation, c("3.1", NA, "L", "A", "A", "L", "7", "7"))
    expect_identical(values$value_text, c("3.1 Standard", "3.1 Standard", "L Title", "A Title",
                                         "A Title", "L Title", "7 First source", "7 Second source"))
    expect_identical(values$value_source, fixture$units[[scope]][[1L]]$value_source)
    expect_identical(values$value_status, c(rep("resolved", 6L), rep("label_missing", 2L)))
  }
  expect_identical(resolve_metadata_profiles(out, fixture$snapshot), out)
})
