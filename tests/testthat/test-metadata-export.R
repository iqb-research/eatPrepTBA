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
  out <- add_metadata(units, metadata_details = TRUE)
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
  out <- add_metadata(units, metadata_details = TRUE)
  expect_named(out$unit_metadata[[1L]], c("Thema_A__a", "Thema_A__b"))
  expect_identical(out$unit_metadata[[1L]]$Thema_A__a, "5 Bekannt")
  expect_identical(out$unit_metadata[[1L]]$Thema_A__b, "5 Bekannt")
  expect_identical(out$unit_metadata_details[[1L]]$profile_entry_id, c("a", "b"))
  names_forward <- metadata_output_names(fields |> dplyr::mutate(profile_url = "profile"))
  names_reverse <- metadata_output_names(fields[2:1, ] |> dplyr::mutate(profile_url = "profile"))
  expect_identical(names_forward, rev(names_reverse))
})

test_that("unambiguous Itemformat fields share an export column across different profile IDs", {
  urls <- c("https://w3id.org/iqb/v51/im", "https://example.test/other-formats")
  field <- function(id, url) tibble::tibble(
    profile_entry_id = id, profile_name = "Itemformat", profile_label = "Itemformat",
    profile_type = "vocabulary", multiple = FALSE, vocabulary_url = url
  )
  vocabularies <- list(
    tibble::tibble(id = paste0(urls[1L], c("/mc", "/match")), label = c("Multiple Choice", "Zuordnung"),
                  notations = list("MC", "ZU")),
    tibble::tibble(id = paste0(urls[2L], c("/open", "/number")), label = c("Freie Antwort", "Zahl"),
                  notations = list("OA", "NU"))
  )
  first <- export_fixture(field("format_a", urls[1L]),
    list(export_entry("format_a", "Itemformat", vocabularies[[1L]]$id[1L], "Old MC")), vocabularies[[1L]])
  second <- export_fixture(field("format_b", urls[2L]),
    list(export_entry("format_b", "Itemformat", vocabularies[[2L]]$id[1L], "Old OA")), vocabularies[[2L]])
  second$ws_id <- 2L
  other_profile <- "https://example.test/other-format-profile"
  for (column in c("unit_profiles", "items_profiles")) second[[column]][[1L]]$profile_id <- other_profile
  units <- dplyr::bind_rows(first, second)
  settings <- dplyr::bind_rows(attr(first, "ws_settings"), tibble::tibble(
    ws_id = 2L, item_md_profile = other_profile, unit_md_profile = other_profile
  ))
  attr(units, "ws_settings") <- settings
  snapshot <- attr(first, "metadata_snapshot")
  snapshot$profiles[[other_profile]] <- field("format_b", urls[2L])
  snapshot$vocabularies[[urls[2L]]] <- vocabularies[[2L]]
  attr(units, "metadata_snapshot") <- snapshot
  units <- metadata_project_profiles(units, FALSE)
  testthat::local_mocked_bindings(
    load_metadata_snapshot = function(...) stop("No network access in the synthetic export test"),
    .package = "eatPrepTBA"
  )
  expected <- c("MC Multiple Choice", "OA Freie Antwort")
  field_ids <- c("format_a", "format_b")
  profile_urls <- c(names(snapshot$profiles)[1L], other_profile)
  for (order in list(1:2, 2:1)) {
    input <- units[order, ]
    attr(input, "ws_settings") <- settings[order, ]
    for (details in c(FALSE, TRUE)) {
      out <- add_metadata(input, metadata_details = details)
      expect_identical(out$ws_id, as.integer(order))
      for (scope in c("unit", "item")) {
        tables <- out[[paste0(scope, "_metadata")]]
        expect_identical(vapply(tables, function(table) {
          dplyr::select(table, Itemformat)$Itemformat
        }, character(1)), expected[order])
        expect_true(all(vapply(tables, function(table) is.character(table$Itemformat), logical(1))))
        expect_true(all(vapply(tables, function(table) sum(grepl("^Itemformat", names(table))) == 1L, logical(1))))
        definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
        positions <- match(field_ids, definitions$profile_entry_id)
        expect_false(anyNA(positions))
        expect_identical(definitions$profile_name[positions], rep("Itemformat", 2L))
        expect_identical(definitions[[paste0(scope, "_md_profile")]][positions], profile_urls)
        expect_identical(levels(definitions$metadata_levels[[positions[1L]]]$value_label),
                         c("MC Multiple Choice", "ZU Zuordnung"))
        expect_identical(levels(definitions$metadata_levels[[positions[2L]]]$value_label),
                         c("OA Freie Antwort", "NU Zahl"))
        if (details) {
          rows <- out[[paste0(scope, "_metadata_details")]]
          expect_identical(vapply(rows, function(row) row$profile_entry_id, character(1)), field_ids[order])
          expect_identical(vapply(rows, function(row) row$value_id, character(1)),
                           c(vocabularies[[1L]]$id[1L], vocabularies[[2L]]$id[1L])[order])
        }
      }
    }
  }
})

test_that("a local Itemformat collision does not rename unambiguous fields in other profiles", {
  profile_urls <- paste0("https://example.test/format-profile-", 1:3)
  vocabulary_urls <- paste0("https://example.test/formats-", 1:3)
  field_ids <- list(c("format_a", "format_aux"), "format_b", "format_a")
  titles <- list(c("Multiple Choice", "Single Choice"), c("Freie Antwort", "Lange Antwort"),
                 c("Zahl", "Datum"))
  codes <- list(c("MC", "SC"), c("OA", "LA"), c("NU", "DA"))
  vocabularies <- lapply(1:3, function(i) tibble::tibble(
    id = paste0(vocabulary_urls[i], "/", 1:2), label = titles[[i]], notations = as.list(codes[[i]])
  ))
  fields <- lapply(1:3, function(i) tibble::tibble(
    profile_entry_id = field_ids[[i]], profile_name = "Itemformat", profile_label = "Itemformat",
    profile_type = "vocabulary", multiple = FALSE, vocabulary_url = vocabulary_urls[i]
  ))
  parts <- lapply(1:3, function(i) {
    entries <- lapply(seq_along(field_ids[[i]]), function(j) {
      export_entry(field_ids[[i]][j], "Itemformat", vocabularies[[i]]$id[j], titles[[i]][j])
    })
    part <- export_fixture(fields[[i]], entries, vocabularies[[i]])
    part$ws_id <- i
    for (column in c("unit_profiles", "items_profiles")) part[[column]][[1L]]$profile_id <- profile_urls[i]
    part
  })
  units <- dplyr::bind_rows(parts)
  settings <- tibble::tibble(ws_id = 1:3, item_md_profile = profile_urls, unit_md_profile = profile_urls)
  attr(units, "ws_settings") <- settings
  attr(units, "metadata_snapshot") <- new_metadata_snapshot(
    profiles = stats::setNames(fields, profile_urls),
    vocabularies = stats::setNames(vocabularies, vocabulary_urls)
  )
  units <- metadata_project_profiles(units, FALSE)
  testthat::local_mocked_bindings(
    load_metadata_snapshot = function(...) stop("No network access in the synthetic export test"),
    .package = "eatPrepTBA"
  )
  without_collision <- add_metadata(units[2:3, ])
  expected_columns <- c("Itemformat__format_a", "Itemformat__format_aux", "Itemformat", "Itemformat")
  expected_keys <- paste(profile_urls[c(1L, 1L, 2L, 3L)], unlist(field_ids), sep = "\n")
  expected_levels <- Map(paste, codes, titles)
  for (order in list(1:3, c(3L, 1L, 2L), 3:1)) {
    input <- units[order, ]
    attr(input, "ws_settings") <- settings[rev(order), ]
    out <- add_metadata(input, metadata_details = TRUE)
    for (scope in c("unit", "item")) {
      values <- out[[paste0(scope, "_metadata")]]
      expect_identical(vapply(values, function(table) table$Itemformat, character(1)),
                       c(NA_character_, "OA Freie Antwort", "NU Zahl")[order])
      first <- values[[match(1L, out$ws_id)]]
      expect_identical(first$Itemformat__format_a, "MC Multiple Choice")
      expect_identical(first$Itemformat__format_aux, "SC Single Choice")
      for (workspace in 2:3) {
        present <- values[[match(workspace, out$ws_id)]]
        absent <- without_collision[[paste0(scope, "_metadata")]][[workspace - 1L]]
        expect_identical(dplyr::select(present, Itemformat), dplyr::select(absent, Itemformat))
        expect_true(is.na(present$Itemformat__format_a))
        expect_true(is.na(present$Itemformat__format_aux))
      }
      definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
      positions <- match(expected_keys, paste(definitions[[paste0(scope, "_md_profile")]],
                                             definitions$profile_entry_id, sep = "\n"))
      expect_false(anyNA(positions))
      expect_identical(definitions$profile_name[positions], expected_columns)
      expect_identical(lapply(definitions$metadata_levels[positions], function(table) levels(table$value_label)),
                       expected_levels[c(1L, 1L, 2L, 3L)])
      details <- out[[paste0(scope, "_metadata_details")]]
      expect_identical(lapply(details, function(rows) rows$profile_entry_id), field_ids[order])
    }
  }
})

test_that("a preserved removed concept remains a valid exported factor level", {
  units <- export_fixture(entries = list(export_entry(
    "topic", "Thema", "https://w3id.org/iqb/v51/im/removed", "Gespeicherter Titel"
  )))
  out <- add_metadata(units, metadata_details = TRUE)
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
  out <- add_metadata(units, metadata_details = TRUE)
  expect_identical(out$unit_metadata[[1L]]$Thema, "5 Bekannt")
  expect_identical(out$unit_metadata_details[[1L]]$value_annotation, "Eigene Notiz")
  expect_identical(out$unit_metadata_details[[1L]]$value_raw_annotation, "Eigene Notiz")
  expect_false("Eigene Notiz" %in% levels(extract_metadata(out)$unit_md_profile$metadata_levels[[1L]]$value_label))
})

test_that("unexpected multiple selections fail without multiplying rows or changing input", {
  units <- export_fixture(entries = list(export_entry(
    "topic", "Thema", paste0("https://w3id.org/iqb/v51/im/", c("known", "different")), c("A", "B")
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
  out <- add_metadata(units, metadata_details = TRUE)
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

test_that("mixed workspace cardinalities retain list-columns across different field IDs", {
  first <- export_fixture()
  second <- export_fixture(entries = list(export_entry(
    "other-topic", "Thema", rep("https://w3id.org/iqb/v51/im/known", 2L), c("A", "B")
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
  fields$profile_entry_id <- "other-topic"
  fields$multiple <- TRUE
  snapshot$profiles[[other_url]] <- fields
  attr(units, "metadata_snapshot") <- snapshot
  out <- add_metadata(units)
  expect_identical(nrow(out), 2L)
  for (scope in c("unit", "item")) {
    values <- out[[paste0(scope, "_metadata")]]
    expect_identical(values[[1L]]$Thema, list("5 Bekannt"))
    expect_identical(values[[2L]]$Thema, list(c("5 Bekannt", "5 Bekannt")))
    definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
    expect_identical(definitions$profile_entry_id, c("topic", "other-topic"))
    expect_identical(definitions$multiple, c(FALSE, TRUE))
  }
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

  # Literal names shared by two other profiles must stay shared even when a
  # generated name from the first profile requires the hash fallback.
  cross_profile <- tibble::tibble(
    profile_url = c("first", "first", "second", "third"),
    profile_entry_id = c("a", "b", "literal-second", "literal-third"),
    profile_name = c("Thema", "Thema", "Thema__a", "Thema__a")
  )
  cross_names <- metadata_output_names(cross_profile)
  expect_identical(cross_names[3L], cross_names[4L])
  expect_length(unique(cross_names), 3L)
  expect_false(cross_names[3L] %in% cross_names[1:2])
  expect_identical(cross_names, rev(metadata_output_names(cross_profile[4:1, ])))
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
