local_metadata_details <- function(.env = parent.frame()) {
  profile_url <- "https://example.test/details-profile"
  vocab_url <- "https://example.test/details-vocabulary"
  ids <- paste0(vocab_url, c("/guide", "/primary", "/a", "/b"))
  labels <- c("Leitidee Daten und Zufall", "Primaerstandard", "Sekundaer A", "Sekundaer B")
  codes <- c("5", "3.1.1", "1.1.1.2", "3.4.2")
  fields <- c(guide = "Leitidee", topic = "Thema", primary = "Primaerstandard", secondary = "Sekundaerstandards")
  definitions <- list(entries = unname(Map(function(id, label) list(
    id = id, label = label, type = if (id == "topic") "text" else "vocabulary",
    parameters = if (id == "topic") list() else list(url = vocab_url, allowMultipleValues = id == "secondary")
  ), names(fields), unname(fields))))
  vocabulary <- list(hasTopConcept = unname(Map(function(id, label, code) {
    list(id = id, prefLabel = list(de = label), notation = list(code))
  }, ids, labels, codes)))
  make_unit <- function(ws, unit_id) {
    entry <- function(field, selections) list(id = field, label = fields[[field]],
      value = lapply(selections, function(i) list(id = ids[i],
        label = paste("Saved", ws, unit_id, i), annotation = paste("Note", ws, unit_id, i))))
    profile <- function(entries) list(profileId = profile_url, order = 0L, entries = entries)
    list(id = unit_id, key = paste0("U", unit_id), name = "Unit", groupName = "Group", state = 1L,
      lastChangedDefinition = "same", lastChangedScheme = "same", lastChangedMetadata = "same",
      metadata = list(
        profiles = list(profile(list(entry("guide", 1L), list(id = "topic", label = "Thema", value = "Topic")))),
        items = lapply(1:2, function(i) list(id = paste0("I", i), sourceVariableId = paste0("V", i),
          profiles = list(profile(list(entry("primary", 2L), entry("secondary", if (i == 1L) 3:4 else 4:3))))))
      )
    )
  }
  settings <- tibble::tibble(ws_id = 1:2, ws_label = c("One", "Two"), wsg_id = 10L, wsg_label = "Group",
    states = rep(list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff")), 2L),
    unit_md_profile = profile_url, item_md_profile = profile_url)
  state <- list2env(list(units = list(`1` = list(make_unit(1L, 10L), make_unit(1L, 20L)),
                                    `2` = list(make_unit(2L, 10L))), available = TRUE), parent = emptyenv())
  testthat::local_mocked_bindings(
    get_settings = function(workspace) settings[settings$ws_id %in% workspace@ws_id, ],
    read_metadata_json = function(url, ...) {
      if (!state$available) rlang::abort("Synthetic timeout", class = "metadata_unavailable")
      if (url == profile_url) return(definitions)
      if (url == paste0(vocab_url, "/index.json")) return(vocabulary)
      stop(paste("Unexpected metadata resource", url))
    }, .package = "eatPrepTBA", .env = .env
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) state$units[[as.character(resp$endpoint[2L])]],
    .package = "httr2", .env = .env
  )
  state
}

test_that("default profiles retain the six and seven legacy columns and details are opt in", {
  local_metadata_details()
  workspace <- fake_studio_workspace()
  slim <- get_units(workspace)
  full <- get_units(workspace, metadata_details = TRUE)
  legacy <- c("profile_id", "profile_is_current", "profile_order", "profile_name", "value_id", "value_text")
  expect_named(slim$unit_profiles[[1L]], legacy)
  expect_named(slim$items_profiles[[1L]], c("item_no", legacy))
  expect_true(all(c("profile_entry_id", "value_source", "value_annotation", "value_status") %in%
                    names(full$items_profiles[[1L]])))
  expect_identical(slim$items_profiles[[1L]]$value_text, full$items_profiles[[1L]]$value_text)
  expect_identical(slim$unit_profiles[[1L]]$value_text, c("5 Leitidee Daten und Zufall", "Topic"))
  expect_identical(full$items_profiles[[1L]]$value_saved_label,
                   paste("Saved", 1L, 10L, c(2, 3, 4, 2, 4, 3)))

  exported <- add_metadata(slim)
  detailed <- add_metadata(slim, metadata_details = TRUE)
  expect_false(any(c("unit_metadata_details", "item_metadata_details") %in% names(exported)))
  expect_true(all(c("unit_metadata_details", "item_metadata_details") %in% names(detailed)))
  expect_identical(exported$unit_metadata, detailed$unit_metadata)
  expect_identical(exported$item_metadata, detailed$item_metadata)
  expect_identical(detailed$item_metadata[[1L]]$Sekundaerstandards,
                   list(c("1.1.1.2 Sekundaer A", "3.4.2 Sekundaer B"),
                        c("3.4.2 Sekundaer B", "1.1.1.2 Sekundaer A")))
  expect_identical(detailed$item_metadata_details[[1L]]$value_source,
                   full$items_profiles[[1L]]$value_source)
})

test_that("default profile unnest pivot and item join need no new identity columns", {
  local_metadata_details()
  units <- get_units(fake_studio_workspace())
  unit_wide <- units %>%
    dplyr::select(ws_id, unit_id, unit_profiles) %>% tidyr::unnest(unit_profiles) %>%
    dplyr::select(-value_id) %>% tidyr::pivot_wider(names_from = profile_name, values_from = value_text)
  expect_identical(nrow(unit_wide), nrow(units))
  expect_identical(unit_wide$Leitidee, rep("5 Leitidee Daten und Zufall", 2L))
  item_wide <- units %>%
    dplyr::select(ws_id, unit_id, items_profiles) %>% tidyr::unnest(items_profiles) %>%
    dplyr::select(-value_id) %>%
    tidyr::pivot_wider(names_from = profile_name, values_from = value_text, values_fn = list)
  inventory <- units %>% dplyr::select(ws_id, unit_id, items_list) %>% tidyr::unnest(items_list)
  joined <- dplyr::left_join(inventory, item_wide, by = c("ws_id", "unit_id", "item_no"), relationship = "one-to-one")
  expect_identical(nrow(joined), 4L)
  expect_identical(joined$Sekundaerstandards[[1L]], c("1.1.1.2 Sekundaer A", "3.4.2 Sekundaer B"))
  expect_false(any(c("value_source", "value_index", "profile_entry_id", "value_status") %in% names(joined)))
})

test_that("metadata detail mode switches preserve values and recover sources", {
  local_metadata_details()
  units <- get_units(fake_studio_workspace())
  slim <- add_metadata(units)
  full <- add_metadata(slim, metadata_details = TRUE)
  slim_again <- add_metadata(full)
  full_again <- add_metadata(slim_again, metadata_details = TRUE)
  expect_identical(slim_again$unit_metadata, slim$unit_metadata)
  expect_identical(slim_again$item_metadata, slim$item_metadata)
  expect_false(any(c("unit_metadata_details", "item_metadata_details") %in% names(slim_again)))
  expect_identical(full_again$unit_metadata_details, full$unit_metadata_details)
  expect_identical(full_again$item_metadata_details, full$item_metadata_details)
})

test_that("filter reorder and RDS keep originals with workspace and unit identity", {
  local_metadata_details()
  workspace <- fake_studio_workspace()
  workspace@ws_id <- c(1, 2)
  workspace@ws_label <- c("One", "Two")
  units <- get_units(workspace)
  selected <- units %>% dplyr::filter(unit_id == 10L) %>% dplyr::arrange(dplyr::desc(ws_id))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(selected, path)
  out <- add_metadata(readRDS(path), metadata_details = TRUE)
  expect_identical(out$ws_id, c(2, 1))
  expect_identical(out$unit_id, c(10L, 10L))
  expect_identical(vapply(out$unit_metadata_details, function(rows) rows$value_saved_label[1L], character(1)),
                   c("Saved 2 10 1", "Saved 1 10 1"))
  expect_identical(vapply(out$item_metadata_details, function(rows) rows$value_raw_annotation[1L], character(1)),
                   c("Note 2 10 2", "Note 1 10 2"))
})

test_that("missing API metadata and snapshot failure retain defaults and detailed sources", {
  state <- local_metadata_details()
  workspace <- fake_studio_workspace()
  slim <- get_units(workspace)
  full <- get_units(workspace, metadata_details = TRUE)
  expected <- add_metadata(full, metadata_details = TRUE)
  exported <- add_metadata(slim)
  state$units[["1"]] <- lapply(state$units[["1"]], function(unit) { unit$metadata <- NULL; unit })
  state$available <- FALSE
  for (previous in list(exported, full)) {
    expect_warning(refreshed <- get_units(workspace, units = previous), class = "metadata_snapshot_stale")
    expect_identical(ncol(refreshed$unit_profiles[[1L]]), 6L)
    expect_identical(refreshed$metadata_source, rep("cached", 2L))
    expect_true(attr(refreshed, "metadata_snapshot")$stale)
    actual <- add_metadata(refreshed, metadata_details = TRUE)
    expect_identical(actual$unit_metadata, expected$unit_metadata)
    expect_identical(actual$item_metadata, expected$item_metadata)
    expect_identical(actual$item_metadata_details[[1L]]$value_source,
                     expected$item_metadata_details[[1L]]$value_source)
  }
})

test_that("metadata FALSE remains deferred until export in either details mode", {
  local_metadata_details()
  workspace <- fake_studio_workspace()
  raw <- get_units(workspace, metadata = FALSE)
  raw_details <- get_units(workspace, metadata = FALSE, metadata_details = TRUE)
  expect_false(any(c("unit_profiles", "items_profiles") %in% names(raw)))
  expect_identical(raw$unit_metadata, raw_details$unit_metadata)
  slim <- add_metadata(raw)
  full <- add_metadata(raw_details, metadata_details = TRUE)
  expect_false(any(c("unit_metadata_details", "item_metadata_details") %in% names(slim)))
  expect_identical(slim$item_metadata, full$item_metadata)
  expect_identical(full$item_metadata_details[[1L]]$value_saved_label,
                   paste("Saved", 1L, 10L, c(2, 3, 4, 2, 4, 3)))
})

test_that("an empty workspace can be exported from deferred raw metadata in both modes", {
  state <- local_metadata_details()
  state$units[["1"]] <- list()
  state$available <- FALSE
  raw <- get_units(fake_studio_workspace(), metadata = FALSE)
  expect_identical(nrow(raw), 0L)
  expect_false(any(c("unit_profiles", "items_profiles", "items_list") %in% names(raw)))
  attr(raw, "analysis_note") <- list(empty_workspace = TRUE)
  original <- serialize(raw, NULL)
  prepared <- read_metadata(raw)
  expect_identical(attr(prepared, "ws_settings"), attr(raw, "ws_settings"))
  expect_identical(attr(prepared, "analysis_note"), attr(raw, "analysis_note"))
  for (details in c(FALSE, TRUE)) {
    out <- add_metadata(raw, metadata_details = details)
    expect_identical(nrow(out), 0L)
    expect_identical(out$unit_metadata, list())
    expect_identical(out$item_metadata, list())
    expect_identical(out$metadata_original, list())
    expect_identical(all(c("unit_metadata_details", "item_metadata_details") %in% names(out)), details)
    expect_identical(attr(out, "analysis_note"), attr(raw, "analysis_note"))
    if (details) {
      expect_identical(out$unit_metadata_details, list())
      expect_identical(out$item_metadata_details, list())
    }
  }
  expect_identical(serialize(raw, NULL), original)
})
