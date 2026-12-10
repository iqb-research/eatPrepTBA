local_export_refresh <- function(.env = parent.frame()) {
  profile_url <- "https://example.test/refresh-profile"
  vocab_url <- "https://example.test/refresh-vocabulary"
  ids <- paste0(vocab_url, c("/guide", "/a", "/b"))
  fields <- tibble::tibble(
    profile_entry_id = c("guide", "secondary"),
    profile_name = c("Leitidee", "Bildungsstandards_sekundaer"),
    profile_label = c("Leitidee", "Bildungsstandards sekundaer"),
    profile_type = "vocabulary", multiple = c(FALSE, TRUE),
    vocabulary_url = vocab_url
  )
  vocabulary <- tibble::tibble(
    id = ids, label = c("Leitidee Daten und Zufall", "Standard A", "Standard B"),
    notations = list("5", "3.1.1", "1.1.1.2")
  )
  snapshot <- new_metadata_snapshot(
    profiles = stats::setNames(list(fields), profile_url),
    vocabularies = stats::setNames(list(vocabulary), vocab_url)
  )
  entry <- function(id, values) list(id = id, label = fields$profile_label[match(id, fields$profile_entry_id)],
    value = lapply(values, function(i) list(id = ids[i], label = paste("Saved", i),
                                          annotation = paste("Note", i))))
  profile <- function(entries) list(profileId = profile_url, order = 0L, entries = entries)
  item <- function(id, values) list(
    id = id, uuid = paste0("uuid-", id), sourceVariableId = paste0("variable-", id),
    sourceVariableUuid = paste0("ref-", id), order = 10,
    profiles = if (length(values)) list(profile(list(entry("secondary", values)))) else list()
  )
  unit <- list(
    id = 10L, key = "U1", name = "Unit", groupName = "Group", state = 1L,
    lastChangedDefinition = "same", lastChangedScheme = "same", lastChangedMetadata = "same",
    metadata = list(profiles = list(profile(list(entry("guide", 1L)))),
                    items = list(item("I1", 2:3), item("empty", integer()), item("I3", 3L)))
  )
  settings <- tibble::tibble(
    ws_id = 1L, ws_label = "Workspace", wsg_id = 10L, wsg_label = "Group",
    states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff")),
    unit_md_profile = profile_url, item_md_profile = profile_url
  )
  state <- list2env(list(unit = unit, snapshot = snapshot), parent = emptyenv())
  testthat::local_mocked_bindings(
    get_settings = function(...) settings,
    load_metadata_snapshot = function(...) state$snapshot,
    .package = "eatPrepTBA", .env = .env
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) { force(resp); list(state$unit) },
    .package = "httr2", .env = .env
  )
  state
}

test_that("exported metadata survives refresh without an API metadata payload", {
  state <- local_export_refresh()
  workspace <- fake_studio_workspace()
  parsed <- get_units(workspace, metadata_details = TRUE)
  exported <- add_metadata(parsed, metadata_details = TRUE)
  before <- serialize(exported, NULL)
  state$unit$metadata <- NULL

  refreshed <- get_units(workspace, units = exported, metadata_details = TRUE)
  expect_identical(refreshed$metadata_source, "cached")
  expect_identical(refreshed$unit_profiles[[1L]]$value_text, "5 Leitidee Daten und Zufall")
  expect_identical(refreshed$unit_profiles[[1L]]$value_source,
                   parsed$unit_profiles[[1L]]$value_source)
  expect_identical(refreshed$items_profiles[[1L]]$value_source,
                   parsed$items_profiles[[1L]]$value_source)
  expect_identical(refreshed$items_list, parsed$items_list)
  expect_identical(refreshed$items_list[[1L]]$item_id, c("I1", "empty", "I3"))
  again <- add_metadata(refreshed, metadata_details = TRUE)
  expect_identical(again$unit_metadata, exported$unit_metadata)
  expect_identical(again$item_metadata, exported$item_metadata)
  expect_identical(again$item_metadata_details[[1L]]$value_raw_annotation,
                   exported$item_metadata_details[[1L]]$value_raw_annotation)
  expect_identical(serialize(exported, NULL), before)
})

test_that("metadata FALSE retains exported sources as prepared profiles", {
  state <- local_export_refresh()
  workspace <- fake_studio_workspace()
  exported <- add_metadata(get_units(workspace))
  state$unit$metadata <- NULL
  refreshed <- get_units(workspace, units = exported, metadata = FALSE)
  expect_identical(refreshed$metadata_source, "cached")
  expect_true(all(c("unit_profiles", "items_profiles", "items_list") %in% names(refreshed)))
  expect_false("unit_metadata" %in% names(refreshed))
  expect_identical(add_metadata(refreshed)$item_metadata, exported$item_metadata)
  expect_identical(add_metadata(refreshed)$unit_metadata, exported$unit_metadata)
})

test_that("restored exports resolve original selections against the current snapshot", {
  state <- local_export_refresh()
  workspace <- fake_studio_workspace()
  exported <- add_metadata(get_units(workspace), metadata_details = TRUE)
  state$unit$metadata <- NULL
  state$snapshot$vocabularies[[1L]]$notations[[1L]] <- "6"
  state$snapshot$vocabularies[[1L]]$label[[1L]] <- "Current title"
  refreshed <- add_metadata(get_units(workspace, units = exported), metadata_details = TRUE)
  expect_identical(refreshed$unit_metadata[[1L]]$Leitidee, "6 Current title")
  expect_identical(refreshed$unit_metadata_details[[1L]]$value_source,
                   exported$unit_metadata_details[[1L]]$value_source)
  expect_identical(refreshed$unit_metadata_details[[1L]]$value_saved_label, "Saved 1")
  expect_identical(refreshed$unit_metadata_details[[1L]]$value_raw_annotation, "Note 1")
})

test_that("empty exports remain empty and explicit empty API metadata replaces exports", {
  state <- local_export_refresh()
  workspace <- fake_studio_workspace()
  previous <- add_metadata(get_units(workspace))
  state$unit$metadata <- list()
  empty <- add_metadata(get_units(workspace, units = previous))
  expect_identical(empty$metadata_source, "current")
  expect_true(all(is.na(empty$unit_metadata[[1L]]$Leitidee)))
  expect_true(all(is.na(empty$item_metadata[[1L]]$item_id)))
  state$unit$metadata <- NULL
  for (prepare in c(TRUE, FALSE)) {
    cached <- get_units(workspace, units = empty, metadata = prepare)
    expect_identical(cached$metadata_source, "cached")
    again <- add_metadata(cached)
    expect_identical(again$unit_metadata, empty$unit_metadata)
    expect_identical(again$item_metadata, empty$item_metadata)
  }
})

test_that("old exports require original details only when current metadata is missing", {
  state <- local_export_refresh()
  workspace <- fake_studio_workspace()
  exported <- add_metadata(get_units(workspace), metadata_details = TRUE)
  legacy <- dplyr::select(exported, -dplyr::any_of(c(
    "unit_metadata_details", "item_metadata_details", "metadata_source", "metadata_original"
  )))
  current_raw <- state$unit$metadata
  state$unit$metadata <- NULL
  for (prepare in c(TRUE, FALSE)) {
    expect_error(get_units(workspace, units = legacy, metadata = prepare),
                 class = "metadata_cache_unrecoverable")
  }
  state$unit$metadata <- current_raw
  expect_identical(add_metadata(get_units(workspace, units = legacy))$item_metadata,
                   exported$item_metadata)
  state$unit$metadata <- list()
  expect_no_error(get_units(workspace, units = legacy))
})

test_that("incomplete exported sources fail before claiming a cached value", {
  state <- local_export_refresh()
  workspace <- fake_studio_workspace()
  exported <- add_metadata(get_units(workspace), metadata_details = TRUE)
  state$unit$metadata <- NULL
  # Exercise historical exports without the new internal original-data column.
  missing_source <- dplyr::select(exported, -metadata_original)
  missing_source$unit_metadata_details[[1L]]$value_source <- NULL
  expect_error(get_units(workspace, units = missing_source), class = "metadata_cache_unrecoverable")
  missing_item <- dplyr::select(exported, -metadata_original)
  missing_item$item_metadata[[1L]] <- missing_item$item_metadata[[1L]][-1L, ]
  expect_error(get_units(workspace, units = missing_item), class = "metadata_cache_unrecoverable")
})
