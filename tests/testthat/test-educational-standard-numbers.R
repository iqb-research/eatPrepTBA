test_that("get_units resolves vocabulary numbers by ID in fresh and cached Studio metadata", {
  vocabulary_url <- "https://w3id.org/iqb/v12/s1/"
  ids <- paste0(vocabulary_url, c("r6c", "q9d", "c9p", "missing"))
  classification_url <- "https://w3id.org/iqb/v51/im/"
  classification_ids <- paste0(classification_url, c("8.01", "roman", "plain", "z4s", "annotation"))
  entry <- function(id, label, value_ids, value_labels) {
    list(
      id = id,
      label = list(list(lang = "de", value = label)),
      value = unname(Map(function(value_id, value_label) {
        list(id = value_id, label = list(list(lang = "de", value = value_label)))
      }, value_ids, value_labels))
    )
  }
  primary <- entry("s5", "Bildungsstandard prim\u00e4r", ids[1], "Prim\u00e4rer Standard")
  secondary <- entry(
    "s6", "Bildungsstandards sekund\u00e4r", ids[2:4],
    c("Sekund\u00e4rer Standard", "5. Schon nummerierter Standard", "Unbekannter Standard")
  )
  leitidee <- entry("iqb_competence", "Leitidee", classification_ids[4], "5:Leitidee Daten und Zufall")
  other <- entry("topic", "Thema", ids[1], "Weitere Bezeichnung")
  classification <- entry(
    "classification", "Einordnung", classification_ids[c(1:3, 5)],
    c("Daten und Zufall", "II Bereits nummeriert", "Mehrere Varianten", "I read every day")
  )
  external_id <- "https://example.org/vocabulary/5"
  external <- entry("external", "Externes Vokabular", external_id, "Externer Eintrag")
  unit <- list(
    id = 10L, key = "U1", name = "Unit 1", groupName = "Group A", state = 1L,
    lastChangedDefinition = "2026-01-01T00:00:00Z",
    lastChangedScheme = "2026-01-01T00:00:00Z",
    lastChangedMetadata = "2026-01-01T00:00:00Z",
    metadata = list(
      profiles = list(list(
        profileId = "unit-profile", order = 0L, entries = list(leitidee, classification, external)
      )),
      items = list(list(id = "item-5", metadata = list(list(
        profileId = "item-profile", order = 0L, entries = list(primary, secondary, other)
      ))))
    )
  )
  expected_urls <- sub("/$", "", c(vocabulary_url, classification_url))
  vocabulary_calls <- character()
  standards_available <- TRUE
  testthat::local_mocked_bindings(
    get_settings = function(workspace, metadata = TRUE) {
      tibble::tibble(
        ws_id = 1L, ws_label = "Workspace 1", wsg_id = 10L, wsg_label = "Workspace Group",
        states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff"))
      )
    },
    prepare_profile_list = function(url, timeout = NULL) {
      url <- sub("/$", "", url)
      vocabulary_calls <<- c(vocabulary_calls, url)
      if (url == expected_urls[2]) {
        return(tibble::tibble(
          id = classification_ids, notation = c("L 5", "II", NA_character_, "5", "7"),
          prefLabel.de = c("Daten und Zufall", "Bereits nummeriert", "2 Varianten",
                           "Leitidee Daten und Zufall", "Read every day")
        ))
      }
      if (!standards_available) stop("Vocabulary unavailable")
      tibble::tibble(
        id = ids[1:3], notation = c("3.1.1", NA_character_, "5"),
        prefLabel.de = c("Vokabulartext A", "1.1.1.2 Vokabulartext B", "Vokabulartext C")
      )
    },
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) list(unit),
    .package = "httr2"
  )

  workspace <- fake_studio_workspace()
  units <- get_units(workspace)
  items <- units$items_profiles[[1]]

  expect_equal(items$value_id, c(ids, ids[1]))
  expect_equal(items$value_text, c(
    "3.1.1 Prim\u00e4rer Standard", "1.1.1.2 Sekund\u00e4rer Standard",
    "5. Schon nummerierter Standard", "Unbekannter Standard", "3.1.1 Weitere Bezeichnung"
  ))
  expect_equal(units$unit_profiles[[1]]$value_id, c(classification_ids[c(4, 1:3, 5)], external_id))
  expect_equal(units$unit_profiles[[1]]$value_text, c(
    "5:Leitidee Daten und Zufall", "L 5 Daten und Zufall", "II Bereits nummeriert",
    "Mehrere Varianten", "7 I read every day", "Externer Eintrag"
  ))
  expect_equal(sort(vocabulary_calls), sort(expected_urls))

  unit_profiles <- units$unit_profiles
  unit_profiles[[1]]$value_text[1] <- "5 Leitidee Daten und Zufall"
  units$unit_profiles[[1]]$value_text[1:3] <- c(
    "4 Daten und Zufall", "L 4 Daten und Zufall", "III. Bereits nummeriert"
  )
  units$items_profiles[[1]]$value_text[1:3] <- c("Gespeicherter Standard", " ", "3.4 Ignorierter Standard")
  updated <- get_units(workspace, units = units)

  expect_equal(updated$items_profiles[[1]]$value_text[1:3], c(
    "3.1.1 Gespeicherter Standard", "1.1.1.2 Vokabulartext B", "5 Vokabulartext C"
  ))
  expect_equal(updated$unit_profiles, unit_profiles)
  expect_equal(sort(vocabulary_calls), sort(rep(expected_urls, 2)))

  updated_again <- get_units(workspace, units = updated)
  expect_equal(updated_again$unit_profiles, updated$unit_profiles)
  expect_equal(updated_again$items_profiles, updated$items_profiles)

  standards_available <- FALSE
  unresolved <- suppressWarnings(get_units(workspace))

  expect_equal(unresolved$items_profiles[[1]]$value_text, c(
    "Prim\u00e4rer Standard", "Sekund\u00e4rer Standard", "5. Schon nummerierter Standard",
    "Unbekannter Standard", "Weitere Bezeichnung"
  ))
  expect_equal(unresolved$unit_profiles[[1]]$value_text, c(
    "5:Leitidee Daten und Zufall", "L 5 Daten und Zufall", "II Bereits nummeriert",
    "Mehrere Varianten", "7 I read every day", "Externer Eintrag"
  ))
  expect_equal(sort(vocabulary_calls), sort(rep(expected_urls, 4)))
})

test_that("vocabulary notation repair uses the selected concept for saved and cached values", {
  url <- "https://w3id.org/iqb/v51/im"
  ids <- paste0(url, "/", c("z4s", "z6d", "roman", "natural", "missing-label"))
  testthat::local_mocked_bindings(
    prepare_profile_list = function(url, timeout = NULL) tibble::tibble(
      id = ids,
      notation = c("5", "4", "II", "7", "8"),
      prefLabel.de = c("Leitidee Daten und Zufall", "Leitidee Raum und Form",
                       "II. Zweiter Bereich", "Farben", NA_character_)
    ),
    .package = "eatPrepTBA"
  )
  profile <- tibble::tibble(
    profile_name = c(rep("Leitidee", 4), "Kompetenzbereich", rep("Thema", 3), "Bildungsstandard", "Leitidee"),
    value_id = ids[c(1, 1, 1, 1, 3, 4, 4, 4, 3, 5)],
    value_text = c("4:Leitidee Raum und Form", "5 4:Leitidee Raum und Form",
                   "4 Raum und Form", "4:Leitidee Daten und Zufall (Zusatz)",
                   "III. Zweiter Bereich", "{4} 4 Farben", "4: 2 stimmt", "4",
                   "3 Minuten gerechnet", "4:Leitidee Raum und Form"),
    value_is_annotation = FALSE
  )
  units <- tibble::tibble(unit_profiles = list(profile), items_profiles = list(profile))

  repaired <- add_vocabulary_notations(units)
  expected <- c(rep("5 Leitidee Daten und Zufall", 3), "5 Leitidee Daten und Zufall (Zusatz)",
                "II. Zweiter Bereich", "7 4 Farben", "7 4: 2 stimmt", "7 4",
                "II 3 Minuten gerechnet", "8 Leitidee Raum und Form")
  expect_identical(repaired$unit_profiles[[1]]$value_text, expected)
  expect_identical(repaired$items_profiles[[1]]$value_text, expected)
  expect_identical(add_vocabulary_notations(repaired), repaired)
})

test_that("add_metadata keeps saved numbers when vocabulary labels have none", {
  fields <- c("Bildungsstandard_prim\u00e4r", "Bildungsstandards_sekund\u00e4r", "Leitidee", "Thema",
              "Kompetenzbereich", "Einordnung")
  ids <- paste0("https://w3id.org/iqb/v12/s1/", c("r6c", "q9d", "c9p"))
  testthat::local_mocked_bindings(
    get_metadata_profile = function(url) {
      tibble::tibble(
        profile_name = fields, profile_type = "vocabulary", multiple = seq_along(fields) == 2L,
        data = list(
          tibble::tibble(value_id = ids[1], value_label = "Prim\u00e4rer Vokabulartext"),
          tibble::tibble(value_id = ids[2:3], value_label = c("{1.1.1.2} Sekund\u00e4rer Vokabulartext", "Weiterer Vokabulartext")),
          tibble::tibble(value_id = ids[3], value_label = "Leitidee Daten und Zufall"),
          tibble::tibble(value_id = ids[1], value_label = "Neues Thema"),
          tibble::tibble(value_id = ids[2], value_label = "Zweiter Bereich"),
          tibble::tibble(value_id = ids[3], value_label = "Daten und Zufall")
        )
      )
    },
    .package = "eatPrepTBA"
  )
  profile <- tibble::tibble(
    profile_id = "example-profile", profile_name = fields[c(1, 2, 2, 3:6)],
    value_id = c(ids, ids[c(3, 1, 2, 3)]),
    value_text = c("3.1.1 Gespeicherter Prim\u00e4rstandard", "Alter Text",
                   "5 Gespeicherter Sekund\u00e4rstandard", "5 Leitidee Daten und Zufall", "1.1 Altes Thema",
                   "II Zweiter Bereich", "L 5 Daten und Zufall")
  )
  units <- tibble::tibble(
    ws_id = 1L, unit_id = 1L,
    unit_profiles = list(profile),
    items_profiles = list(dplyr::mutate(profile, item_no = 1L)),
    items_list = list(tibble::tibble(item_no = 1L, item_id = "item-5"))
  )
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, item_md_profile = "example-profile", unit_md_profile = "example-profile"
  )

  out <- add_metadata(units)

  for (column in c("item_metadata", "unit_metadata")) {
    row <- out[[column]][[1]]
    expect_equal(row[[fields[1]]], "3.1.1 Gespeicherter Prim\u00e4rstandard")
    expect_equal(row[[fields[2]]][[1]], c(
      "{1.1.1.2} Sekund\u00e4rer Vokabulartext", "5 Gespeicherter Sekund\u00e4rstandard"
    ))
    expect_equal(row[[fields[3]]], "5 Leitidee Daten und Zufall")
    expect_equal(row[[fields[4]]], "Neues Thema")
    expect_equal(row[[fields[5]]], "II Zweiter Bereich")
    expect_equal(row[[fields[6]]], "L 5 Daten und Zufall")
  }
})

test_that("add_metadata does not treat a manual annotation as a saved notation", {
  id <- "https://w3id.org/iqb/v51/im/colors"
  testthat::local_mocked_bindings(
    get_metadata_profile = function(url) {
      tibble::tibble(
        profile_name = "Thema", profile_type = "vocabulary", multiple = FALSE,
        data = list(tibble::tibble(value_id = id, value_label = "Farben"))
      )
    },
    .package = "eatPrepTBA"
  )
  profiles <- lapply(c(TRUE, FALSE, NA), function(is_annotation) {
    tibble::tibble(
      profile_id = "example-profile", profile_name = "Thema", value_id = id,
      value_text = "4 Farben", value_is_annotation = is_annotation
    )
  })
  units <- tibble::tibble(
    ws_id = 1L, unit_id = seq_along(profiles),
    unit_profiles = profiles,
    items_profiles = lapply(profiles, function(profile) dplyr::mutate(profile, item_no = 1L)),
    items_list = list(tibble::tibble(item_no = 1L, item_id = "item-5"))
  )
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, item_md_profile = "example-profile", unit_md_profile = "example-profile"
  )

  out <- add_metadata(units)

  for (column in c("item_metadata", "unit_metadata")) {
    expect_identical(vapply(out[[column]], function(row) row$Thema, character(1)),
                     c("Farben", "4 Farben", "4 Farben"))
  }
})

test_that("metadata profile formatting keeps existing notations and brackets added notations", {
  vocabulary_url <- "https://w3id.org/iqb/v51/im/"
  testthat::local_mocked_bindings(
    read_json = function(path, ...) list(groups = list(list(entries = list(list(
      id = "iqb_competence", label = list(list(lang = "de", value = "Leitidee")),
      type = "VOCABULARY", parameters = list(url = vocabulary_url, allowMultipleValues = FALSE)
    ))))),
    .package = "jsonlite"
  )
  testthat::local_mocked_bindings(
    prepare_profile_list = function(url) tibble::tibble(
    id = paste0(vocabulary_url, c("five", "roman", "multiword", "empty", "duplicate", "compact", "leading")),
    notation = c("5", "II", "L 5", "", NA_character_, "5", "5.1"),
      prefLabel.de = c(
      "Leitidee Daten und Zufall", "II. Zweiter Bereich", "L 5 Schon nummeriert", "Ohne Nummer", "Ohne Nummer",
      "5:Leitidee Daten und Zufall", "5.1 Erster Unterbereich"
      )
    ),
    .package = "eatPrepTBA"
  )

  profile <- get_metadata_profile("example-profile")
  expect_equal(as.character(profile$data[[1]]$value_label), c(
    "{5} Leitidee Daten und Zufall", "II. Zweiter Bereich", "L 5 Schon nummeriert", "Ohne Nummer", "Ohne Nummer",
    "5:Leitidee Daten und Zufall", "5.1 Erster Unterbereich"
  ))
})

test_that("compact colons delimit notations without matching longer codes", {
  expect_identical(
    has_vocabulary_notation(c("5:Leitidee", "5.1 Leitidee", "5:1 Leitidee"), "5"),
    c(TRUE, FALSE, FALSE)
  )
})
