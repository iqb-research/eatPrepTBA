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
    read_metadata_json = function(url, ...) {
      vocabulary_calls <<- c(vocabulary_calls, sub("/index\\.json$", "", url))
      if (!vocabulary_available) rlang::abort("Vocabulary unavailable", class = "metadata_unavailable")
      list(hasTopConcept = list(
        list(id = ids[1], notation = list("3.1.1"), prefLabel = list(de = "Vokabulartext A")),
        list(id = ids[2], prefLabel = list(de = "1.1.1.2 Vokabulartext B")),
        list(id = ids[3], notation = list("5"), prefLabel = list(de = "Vokabulartext C"))
      ))
    },
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) list(unit),
    .package = "httr2"
  )

  workspace <- fake_studio_workspace()
  units <- get_units(workspace, metadata_details = TRUE)
  items <- units$items_profiles[[1]]

  expect_equal(items$value_id, c(ids, ids[1]))
  # D1/D4: current titles and canonical codes apply to all vocabulary fields.
  expected <- c("3.1.1 Vokabulartext A", "1.1.1.2 Vokabulartext B",
                "5 Vokabulartext C", "Unbekannter Standard", "3.1.1 Vokabulartext A")
  expect_equal(items$value_text, expected)
  expect_equal(items$value_notation, c("3.1.1", "1.1.1.2", "5", NA_character_, "3.1.1"))
  expect_equal(units$unit_profiles[[1]]$value_text, "3.1.1 Vokabulartext A")
  expect_equal(items$value_saved_label, c("Prim\u00e4rer Standard", "Sekund\u00e4rer Standard",
                                        "5. Schon nummerierter Standard", "Unbekannter Standard", "Ohne Standardnummer"))
  expect_equal(vocabulary_calls, sub("/$", "", vocabulary_url))

  units$items_profiles[[1]]$value_text[1:3] <- c("Gespeicherter Standard", " ", "3.4 Ignorierter Standard")
  updated <- get_units(workspace, units = units, metadata_details = TRUE)

  # D3: edits to generated cache text do not supersede current Studio sources.
  expect_equal(updated$items_profiles[[1]]$value_text, expected)
  expect_equal(updated$items_profiles[[1]]$value_source, items$value_source)
  expect_equal(vocabulary_calls, rep(sub("/$", "", vocabulary_url), 2))

  vocabulary_available <- FALSE
  expect_warning(unresolved <- get_units(workspace, metadata_details = TRUE), class = "metadata_snapshot_unavailable")

  expect_equal(unresolved$items_profiles[[1]]$value_text, c(
    "Prim\u00e4rer Standard", "Sekund\u00e4rer Standard", "5. Schon nummerierter Standard",
    "Unbekannter Standard", "Ohne Standardnummer"
  ))
  expect_equal(vocabulary_calls, rep(sub("/$", "", vocabulary_url), 3))
  expect_true(all(unresolved$items_profiles[[1]]$value_status == "unavailable"))

  # D5: a failed refresh can reuse the complete earlier snapshot, visibly.
  expect_warning(fallback <- get_units(workspace, units = updated, metadata_details = TRUE), class = "metadata_snapshot_stale")
  expect_equal(fallback$items_profiles[[1]]$value_text, expected)
  expect_true(attr(fallback, "metadata_snapshot")$stale)
  expect_equal(vocabulary_calls, rep(sub("/$", "", vocabulary_url), 4))
})

test_that("add_metadata uses published standard numbers and canonical labels from one snapshot", {
  fields <- c("Bildungsstandard_prim\u00e4r", "Bildungsstandards_sekund\u00e4r", "Thema")
  vocabulary_url <- "https://w3id.org/iqb/v12/s1"
  ids <- paste0(vocabulary_url, "/", c("r6c", "q9d", "c9p", "topic"))
  definitions <- tibble::tibble(
    profile_entry_id = c("primary", "secondary", "topic"),
    profile_name = fields, profile_label = fields,
    profile_type = "vocabulary", multiple = c(FALSE, TRUE, FALSE),
    vocabulary_url = vocabulary_url
  )
  vocabulary <- tibble::tibble(
    id = ids,
    label = c("Prim\u00e4rer Vokabulartext", "{1.1.1.2} Sekund\u00e4rer Vokabulartext",
              "Weiterer Vokabulartext", "Neues Thema"),
    notations = list("3.1.1", character(), "5", character())
  )
  profile <- tibble::tibble(
    profile_id = "example-profile", profile_name = fields[c(1, 2, 2, 3)],
    value_id = ids,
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
  attr(units, "metadata_snapshot") <- new_metadata_snapshot(
    profiles = list(`example-profile` = definitions),
    vocabularies = stats::setNames(list(vocabulary), vocabulary_url)
  )

  out <- add_metadata(units, metadata_details = TRUE)

  for (column in c("item_metadata", "unit_metadata")) {
    row <- out[[column]][[1]]
    # D1 replaces saved titles; D4 canonicalizes the published brace prefix.
    expect_equal(row[[fields[1]]], "3.1.1 Prim\u00e4rer Vokabulartext")
    expect_equal(row[[fields[2]]][[1]], c(
      "1.1.1.2 Sekund\u00e4rer Vokabulartext", "5 Weiterer Vokabulartext"
    ))
    expect_equal(row[[fields[3]]], "Neues Thema")
  }
  for (scope in c("item", "unit")) {
    detail <- out[[paste0(scope, "_metadata_details")]][[1]]
    expect_equal(detail$value_saved_display, profile$value_text)
    levels <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
    secondary <- levels$metadata_levels[[which(levels$profile_entry_id == "secondary")]]$value_label
    expect_false(anyNA(factor(out[[paste0(scope, "_metadata")]][[1]][[fields[2]]][[1]], levels = levels(secondary))))
  }
})
