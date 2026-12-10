metadata_workflow_fixture <- function() {
  profile_url <- "https://example.test/profile.json"
  vocab_url <- "https://w3id.org/iqb/v51/im"
  ids <- paste0(vocab_url, c("/leitidee", "/primary", "/secondary-a", "/secondary-b"))
  labels <- c("Leitidee Daten und Zufall", "Primaerstandard", "Sekundaer A", "Sekundaer B")
  codes <- c("5", "3.1.1", "1.1.1.2", "3.4.2")
  fields <- c(leitidee = "Leitidee", primary = "Bildungsstandard primaer",
              secondary = "Bildungsstandards sekundaer")
  definitions <- list(groups = list(list(entries = unname(Map(function(id, label) {
    list(id = id, label = list(list(lang = "de", value = label)), type = "vocabulary",
         parameters = list(url = vocab_url, allowMultipleValues = id == "secondary"))
  }, names(fields), unname(fields))))))
  vocabulary <- list(hasTopConcept = unname(Map(function(id, label, code) {
    list(id = id, prefLabel = list(de = label), notation = list(code))
  }, ids, labels, codes)))
  entry <- function(field, selections) list(
    id = field, label = fields[[field]],
    value = lapply(selections, function(i) list(id = ids[i], label = paste("Old", i)))
  )
  profile <- function(entries) list(profileId = profile_url, order = 0L, entries = entries)
  item <- function(id, selections) list(
    id = id, uuid = paste0("uuid-", id), sourceVariableId = id,
    profiles = list(profile(list(entry("primary", 2L), entry("secondary", selections))))
  )
  unit <- list(
    id = 10L, key = "U1", name = "Unit", groupName = "Group", state = 1L,
    lastChangedDefinition = "2026-01-01T00:00:00Z",
    lastChangedScheme = "2026-01-01T00:00:00Z",
    lastChangedMetadata = "2026-01-01T00:00:00Z",
    metadata = list(profiles = list(profile(list(entry("leitidee", 1L)))),
                    items = list(item("I1", 3:4), item("I2", 4:3)))
  )
  list(profile_url = profile_url, vocab_url = vocab_url, ids = ids, labels = labels,
       codes = codes, definitions = definitions, vocabulary = vocabulary, unit = unit,
       settings = tibble::tibble(
         ws_id = 1L, ws_label = "Workspace", wsg_id = 10L, wsg_label = "Group",
         states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff")),
         unit_md_profile = profile_url, item_md_profile = profile_url
       ))
}

local_metadata_workflow <- function(fixture, .env = parent.frame()) {
  state <- list2env(list(unit = fixture$unit, vocabulary = fixture$vocabulary,
                        requests = character(), available = TRUE), parent = emptyenv())
  testthat::local_mocked_bindings(
    get_settings = function(...) fixture$settings,
    read_metadata_json = function(url, ...) {
      state$requests <- c(state$requests, url)
      if (!state$available) {
        rlang::abort("Connection timed out after 10001 milliseconds",
                     class = "metadata_unavailable")
      }
      if (url == fixture$profile_url) fixture$definitions else state$vocabulary
    },
    .package = "eatPrepTBA", .env = .env
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) { force(resp); list(state$unit) },
    .package = "httr2", .env = .env
  )
  state
}

test_that("both original requests survive fresh, deferred and cached workflows", {
  fixture <- metadata_workflow_fixture()
  state <- local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  fresh <- get_units(workspace)
  expect_identical(fresh$unit_profiles[[1L]]$value_text, "5 Leitidee Daten und Zufall")
  item_rows <- fresh$items_profiles[[1L]]
  expect_identical(item_rows$value_id, fixture$ids[c(2, 3, 4, 2, 4, 3)])
  expect_identical(item_rows$value_text, paste(fixture$codes, fixture$labels)[c(2, 3, 4, 2, 4, 3)])
  expect_length(state$requests, 2L)

  exported <- add_metadata(fresh)
  expect_length(state$requests, 2L) # same snapshot across the public functions
  expect_identical(exported$unit_metadata[[1L]]$Leitidee, "5 Leitidee Daten und Zufall")
  expect_identical(exported$item_metadata[[1L]]$Bildungsstandards_sekundaer,
                   list(c("1.1.1.2 Sekundaer A", "3.4.2 Sekundaer B"),
                        c("3.4.2 Sekundaer B", "1.1.1.2 Sekundaer A")))
  expect_identical(exported$item_metadata[[1L]]$Bildungsstandard_primaer,
                   rep("3.1.1 Primaerstandard", 2L))
  levels <- extract_metadata(exported)$item_md_profile
  secondary <- levels$metadata_levels[[which(levels$profile_entry_id == "secondary")]]$value_label
  selections <- unlist(exported$item_metadata[[1L]]$Bildungsstandards_sekundaer)
  expect_false(anyNA(factor(selections, levels = levels(secondary))))

  raw <- get_units(workspace, metadata = FALSE)
  deferred <- add_metadata(raw)
  expect_identical(deferred$unit_metadata, exported$unit_metadata)
  expect_identical(deferred$item_metadata, exported$item_metadata)
  cached <- get_units(workspace, units = fresh)
  expect_identical(cached$unit_profiles, fresh$unit_profiles)
  expect_identical(cached$items_profiles, fresh$items_profiles)
})

test_that("online refresh uses current item identity and metadata without a timestamp change", {
  fixture <- metadata_workflow_fixture()
  state <- local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  first <- get_units(workspace)
  first$unit_codes <- list(tibble::tibble(variable_id = "kept"))
  state$unit$metadata$items <- rev(state$unit$metadata$items)
  state$vocabulary$hasTopConcept[[1L]]$notation <- list("6")
  state$vocabulary$hasTopConcept[[1L]]$prefLabel$de <- "Aktueller Titel"
  updated <- get_units(workspace, units = first)
  fresh <- get_units(workspace)
  expect_identical(updated$items_list[[1L]]$item_id, c("I2", "I1"))
  expect_identical(updated$items_profiles, fresh$items_profiles)
  expect_identical(updated$unit_profiles[[1L]]$value_text, "6 Aktueller Titel")
  expect_identical(updated$unit_codes, first$unit_codes)

  state$vocabulary$hasTopConcept[[1L]]$notation <- list()
  removed <- get_units(workspace, units = updated, metadata_details = TRUE)
  expect_identical(removed$unit_profiles[[1L]]$value_text, "Aktueller Titel")
  expect_true(is.na(removed$unit_profiles[[1L]]$value_notation))
})

test_that("missing raw metadata preserves previous tables while explicitly empty clears them", {
  fixture <- metadata_workflow_fixture()
  state <- local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  first <- get_units(workspace)
  state$unit$metadata <- NULL
  absent <- get_units(workspace, units = first)
  expect_identical(absent$metadata_source, "cached")
  expect_identical(absent$unit_profiles, first$unit_profiles)
  expect_identical(absent$items_profiles, first$items_profiles)
  missing <- get_units(workspace)
  expect_identical(missing$metadata_source, "missing")
  expect_identical(get_units(workspace, units = missing)$metadata_source, "missing")
  state$unit$metadata <- list()
  empty <- get_units(workspace, units = first)
  expect_identical(empty$metadata_source, "current")
  expect_true(all(is.na(empty$unit_profiles[[1L]]$value_id)))
  expect_true(all(is.na(empty$items_list[[1L]]$item_id)))
})

test_that("deferred refresh preserves absent raw sources and unrelated attributes", {
  fixture <- metadata_workflow_fixture()
  state <- local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  first <- get_units(workspace, metadata = FALSE)
  attr(first, "analysis_note") <- list(version = "user", selected = TRUE)
  attr(first, "item_md_profile") <- "obsolete derived definitions"
  state$unit$metadata <- NULL
  cached <- get_units(workspace, units = first, metadata = FALSE)
  expect_identical(cached$unit_metadata, first$unit_metadata)
  expect_identical(cached$metadata_source, "cached")
  expect_identical(attr(cached, "analysis_note"), attr(first, "analysis_note"))
  expect_null(attr(cached, "item_md_profile"))
  expect_identical(add_metadata(cached)$item_metadata, add_metadata(first)$item_metadata)
  state$unit$metadata <- list()
  empty <- get_units(workspace, units = first, metadata = FALSE)
  expect_identical(empty$unit_metadata, list(list()))
  expect_identical(empty$metadata_source, "current")
  state$unit$metadata <- NULL
  expect_identical(get_units(workspace, units = empty, metadata = FALSE)$metadata_source, "cached")
})

test_that("failed refresh reuses one complete snapshot and later recovers", {
  fixture <- metadata_workflow_fixture()
  state <- local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  first <- get_units(workspace)
  before <- serialize(first, NULL)
  state$available <- FALSE
  expect_warning(cached <- get_units(workspace, units = first), class = "metadata_snapshot_stale")
  expect_identical(serialize(first, NULL), before)
  expect_true(attr(cached, "metadata_snapshot")$stale)
  expect_identical(cached$unit_profiles, first$unit_profiles)
  expect_no_error(add_metadata(cached))
  state$available <- TRUE
  current <- get_units(workspace, units = cached)
  expect_false(attr(current, "metadata_snapshot")$stale)
})

test_that("units from separate workspaces never share timestamp or metadata identity", {
  make <- function(ws, present, text) tibble::tibble(
    ws_id = ws, unit_id = 10L, unit_metadata_present = present,
    unit_metadata = list(list(profiles = list(list(profileId = "p", entries = list(
      list(id = "f", label = "Field", value = text)
    )))))
  )
  current <- dplyr::bind_rows(make(1L, TRUE, "First"), make(2L, TRUE, "Second"))
  out <- refresh_unit_metadata(current, current)
  expect_identical(out$unit_profiles[[1L]]$value_text, "First")
  expect_identical(out$unit_profiles[[2L]]$value_text, "Second")
})

test_that("metadata-only edits preserve definitions and complete coding caches", {
  fixture <- metadata_workflow_fixture()
  state <- local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  first <- get_units(workspace)
  first$unit_codes <- list(tibble::tibble(variable_id = "kept"))
  first$unit_definition <- "saved definition"
  first$variable_pages <- list(tibble::tibble(variable_ref = "v1", variable_page = 1L))
  definition_calls <- 0L
  testthat::local_mocked_bindings(
    read_definition = function(units, ...) {
      definition_calls <<- definition_calls + nrow(units)
      dplyr::mutate(units, unit_definition = "new definition",
                    variable_pages = rep(list(tibble::tibble(variable_page = 2L)), nrow(units)))
    }, .package = "eatPrepTBA"
  )
  state$unit$lastChangedMetadata <- "2026-02-01T00:00:00Z"
  updated <- get_units(workspace, units = first)
  expect_identical(updated$unit_codes, first$unit_codes)
  expect_identical(updated$unit_definition, first$unit_definition)
  expect_identical(updated$variable_pages, first$variable_pages)
  expect_identical(definition_calls, 0L)
  state$unit$lastChangedScheme <- "2026-02-02T00:00:00Z"
  changed <- get_units(workspace, units = updated)
  expect_false("unit_codes" %in% names(changed))
  expect_identical(changed$unit_definition, first$unit_definition)
  expect_identical(definition_calls, 0L)
  state$unit$lastChangedDefinition <- "2026-02-03T00:00:00Z"
  changed_definition <- get_units(workspace, units = changed)
  expect_identical(definition_calls, 1L)
  expect_identical(changed_definition$unit_definition, "new definition")
})

test_that("requesting definitions later invalidates coding results without page locations", {
  fixture <- metadata_workflow_fixture()
  local_metadata_workflow(fixture)
  workspace <- fake_studio_workspace()
  first <- get_units(workspace)
  first$unit_codes <- list(tibble::tibble(variable_id = "v1"))
  testthat::local_mocked_bindings(
    read_definition = function(units, ...) {
      dplyr::mutate(units, unit_definition = "definition",
                    variable_pages = rep(list(tibble::tibble(variable_page = 2L)), nrow(units)))
    }, .package = "eatPrepTBA"
  )
  with_pages <- get_units(workspace, units = first, unit_definition = TRUE)
  expect_identical(with_pages$unit_definition, "definition")
  expect_identical(with_pages$variable_pages[[1L]]$variable_page, 2L)
  expect_false("unit_codes" %in% names(with_pages))
})

test_that("a failed properties request is not an empty workspace", {
  fixture <- metadata_workflow_fixture()
  local_metadata_workflow(fixture)
  first <- get_units(fake_studio_workspace())
  before <- serialize(first, NULL)
  testthat::local_mocked_bindings(
    req_perform = function(...) stop("Workspace unavailable"), .package = "httr2"
  )
  expect_error(get_units(fake_studio_workspace(), units = first), class = "studio_units_unavailable")
  expect_identical(serialize(first, NULL), before)
})

test_that("an actually empty workspace has valid empty metadata output", {
  fixture <- metadata_workflow_fixture()
  local_metadata_workflow(fixture)
  testthat::local_mocked_bindings(resp_body_json = function(...) list(), .package = "httr2")
  empty <- get_units(fake_studio_workspace())
  expect_equal(nrow(empty), 0L)
  expect_equal(nrow(add_metadata(empty)), 0L)
})
