test_that("export refresh preserves a complete snapshot when queried vocabulary JSON is invalid", {
  profile_url <- "https://example.test/profile.json?revision=1"
  vocab_url <- "https://example.test/vocabulary?lang=de"
  publication_url <- "https://example.test/vocabulary/index.json?lang=de"
  api_url <- "https://studio.example/workspaces/1/units/properties"
  ids <- paste0("https://example.test/concepts/", c("guide", "primary", "secondary-a", "secondary-b"))
  fields <- c(guide = "Leitidee", primary = "Bildungsstandard primaer",
              secondary = "Bildungsstandards sekundaer")
  definitions <- list(groups = list(list(entries = unname(Map(function(id, label) {
    list(id = id, label = label, type = "vocabulary",
         parameters = list(url = vocab_url, allowMultipleValues = id == "secondary"))
  }, names(fields), unname(fields))))))
  vocabulary <- list(hasTopConcept = unname(Map(function(id, label, notation) {
    list(id = id, prefLabel = list(de = label), notation = list(notation))
  }, ids, c("Leitidee Daten und Zufall", "Primaerstandard", "Sekundaer A", "Sekundaer B"),
  c("5", "3.1.1", "1.1.1.2", "3.4.2"))))
  entry <- function(field, selections) list(
    id = field, label = fields[[field]],
    value = lapply(selections, function(i) list(
      id = ids[i], label = paste("Saved", i), annotation = "Original annotation"
    ))
  )
  profile <- function(entries) list(profileId = profile_url, order = 0L, entries = entries)
  item <- function(id, selections) list(
    id = id, uuid = paste0("uuid-", id), sourceVariableId = id,
    profiles = if (length(selections)) {
      list(profile(list(entry("primary", 2L), entry("secondary", selections))))
    } else list()
  )
  unit <- list(
    id = 10L, key = "U1", name = "Unit", groupName = "Group", state = 1L,
    lastChangedDefinition = "same", lastChangedScheme = "same", lastChangedMetadata = "same",
    metadata = list(profiles = list(profile(list(entry("guide", 1L)))),
                    items = list(item("I1", 3:4), item("I2", 4:3), item("EMPTY", integer())))
  )
  settings <- tibble::tibble(
    ws_id = 1L, ws_label = "Workspace", wsg_id = 10L, wsg_label = "Group",
    states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff")),
    unit_md_profile = profile_url, item_md_profile = profile_url
  )
  state <- list2env(list(unit = unit, bad = FALSE, calls = character()), parent = emptyenv())
  testthat::local_mocked_bindings(get_settings = function(...) settings, .package = "eatPrepTBA")
  # Exercise the actual request/JSON/parser/snapshot path, including query URL
  # construction. Every request is intercepted; unexpected URLs fail the test.
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    state$calls <- c(state$calls, url)
    if (url == api_url) {
      body <- list(state$unit)
    } else if (url == profile_url) {
      body <- definitions
      if (state$bad) body$groups[[1L]]$entries[[1L]]$label <- "New field title"
    } else if (url == publication_url) {
      body <- vocabulary
      if (state$bad) body$hasTopConcept[[1L]]$prefLabel$de <- list(NULL)
    } else stop(paste("Unexpected HTTP request", url))
    httr2::response_json(body = body, url = url)
  })
  base_req <- function(method, endpoint, query = NULL) {
    httr2::req_method(httr2::request(paste0("https://studio.example/", paste(endpoint, collapse = "/"))), method)
  }
  workspace <- fake_studio_workspace(fake_studio_login(base_req = base_req))
  parsed <- get_units(workspace, metadata_details = TRUE)
  exported <- add_metadata(parsed, metadata_details = TRUE)
  before <- serialize(exported, NULL)
  old_snapshot <- attr(exported, "metadata_snapshot")
  expect_true(old_snapshot$complete)
  expect_identical(names(old_snapshot$vocabularies), vocab_url)
  expect_identical(state$calls, c(api_url, profile_url, publication_url))

  # Missing current Studio metadata requires restoring the export's originals.
  # The invalid [null] label must then reject the entire newly fetched snapshot,
  # including the valid but changed profile definition.
  state$unit$metadata <- NULL
  state$bad <- TRUE
  for (prepare in c(TRUE, FALSE)) {
    expect_warning(refreshed <- get_units(workspace, units = exported, metadata = prepare, metadata_details = TRUE),
                   class = "metadata_snapshot_stale")
    expect_identical(refreshed$metadata_source, "cached")
    expect_identical(refreshed$items_list, parsed$items_list)
    expect_identical(refreshed$items_list[[1L]]$item_id, c("I1", "I2", "EMPTY"))
    expect_identical(refreshed$unit_profiles[[1L]]$value_source, parsed$unit_profiles[[1L]]$value_source)
    expect_identical(refreshed$items_profiles[[1L]]$value_source, parsed$items_profiles[[1L]]$value_source)
    expected_snapshot <- old_snapshot
    expected_snapshot$stale <- TRUE
    expect_identical(attr(refreshed, "metadata_snapshot"), expected_snapshot)
    count <- length(state$calls)
    again <- add_metadata(refreshed, metadata_details = TRUE)
    expect_length(state$calls, count)
    expect_identical(again$unit_metadata, exported$unit_metadata)
    expect_identical(again$item_metadata, exported$item_metadata)
    expect_identical(again$unit_metadata[[1L]]$Leitidee, "5 Leitidee Daten und Zufall")
    expect_identical(again$item_metadata[[1L]]$Bildungsstandards_sekundaer[[1L]],
                     c("1.1.1.2 Sekundaer A", "3.4.2 Sekundaer B"))
    expect_identical(again$item_metadata_details[[1L]]$value_raw_annotation,
                     exported$item_metadata_details[[1L]]$value_raw_annotation)
    expect_identical(serialize(exported, NULL), before)
  }
  expect_length(state$calls, 9L)
})
