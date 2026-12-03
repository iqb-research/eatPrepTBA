test_that("get_units attaches educational standard numbers to fresh and cached Studio metadata", {
  vocabulary_url <- "https://w3id.org/iqb/v12/s1/"
  ids <- paste0(vocabulary_url, c("r6c", "q9d", "c9p", "missing"))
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
  other <- entry("topic", "Thema", ids[1], "Ohne Standardnummer")
  unit <- list(
    id = 10L, key = "U1", name = "Unit 1", groupName = "Group A", state = 1L,
    lastChangedDefinition = "2026-01-01T00:00:00Z",
    lastChangedScheme = "2026-01-01T00:00:00Z",
    lastChangedMetadata = "2026-01-01T00:00:00Z",
    metadata = list(
      profiles = list(list(profileId = "unit-profile", order = 0L, entries = list(primary))),
      items = list(list(id = "item-5", metadata = list(list(
        profileId = "item-profile", order = 0L, entries = list(primary, secondary, other)
      ))))
    )
  )
  vocabulary_calls <- character()
  vocabulary_available <- TRUE
  testthat::local_mocked_bindings(
    get_settings = function(workspace, metadata = TRUE) {
      tibble::tibble(
        ws_id = 1L, ws_label = "Workspace 1", wsg_id = 10L, wsg_label = "Workspace Group",
        states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff"))
      )
    },
    prepare_profile_list = function(url, timeout = NULL) {
      vocabulary_calls <<- c(vocabulary_calls, sub("/$", "", url))
      if (!vocabulary_available) stop("Vocabulary unavailable")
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
    "5. Schon nummerierter Standard", "Unbekannter Standard", "Ohne Standardnummer"
  ))
  expect_equal(units$unit_profiles[[1]]$value_text, "3.1.1 Prim\u00e4rer Standard")
  expect_equal(vocabulary_calls, sub("/$", "", vocabulary_url))

  units$items_profiles[[1]]$value_text[1:3] <- c("Gespeicherter Standard", " ", "3.4 Ignorierter Standard")
  updated <- get_units(workspace, units = units)

  expect_equal(updated$items_profiles[[1]]$value_text[1:3], c(
    "3.1.1 Gespeicherter Standard", "1.1.1.2 Vokabulartext B", "5 Vokabulartext C"
  ))
  expect_equal(vocabulary_calls, rep(sub("/$", "", vocabulary_url), 2))

  vocabulary_available <- FALSE
  unresolved <- suppressWarnings(get_units(workspace))

  expect_equal(unresolved$items_profiles[[1]]$value_text, c(
    "Prim\u00e4rer Standard", "Sekund\u00e4rer Standard", "5. Schon nummerierter Standard",
    "Unbekannter Standard", "Ohne Standardnummer"
  ))
  expect_equal(vocabulary_calls, rep(sub("/$", "", vocabulary_url), 3))
})

test_that("add_metadata keeps saved numbers when vocabulary labels have none", {
  fields <- c("Bildungsstandard_prim\u00e4r", "Bildungsstandards_sekund\u00e4r", "Thema")
  ids <- paste0("https://w3id.org/iqb/v12/s1/", c("r6c", "q9d", "c9p"))
  testthat::local_mocked_bindings(
    get_metadata_profile = function(url) {
      tibble::tibble(
        profile_name = fields, profile_type = "vocabulary", multiple = c(FALSE, TRUE, FALSE),
        data = list(
          tibble::tibble(value_id = ids[1], value_label = "Prim\u00e4rer Vokabulartext"),
          tibble::tibble(value_id = ids[2:3], value_label = c("{1.1.1.2} Sekund\u00e4rer Vokabulartext", "Weiterer Vokabulartext")),
          tibble::tibble(value_id = ids[1], value_label = "Neues Thema")
        )
      )
    },
    .package = "eatPrepTBA"
  )
  profile <- tibble::tibble(
    profile_id = "example-profile", profile_name = fields[c(1, 2, 2, 3)],
    value_id = c(ids, ids[1]),
    value_text = c("3.1.1 Gespeicherter Prim\u00e4rstandard", "Alter Text",
                   "5 Gespeicherter Sekund\u00e4rstandard", "1.1 Altes Thema")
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
    expect_equal(row[[fields[3]]], "Neues Thema")
  }
})
