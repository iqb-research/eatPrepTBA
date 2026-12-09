test_that("get_units preserves manual annotations and repairs legacy cached vocabulary labels", {
  vocabulary_url <- "https://w3id.org/iqb/v51/im"
  ids <- paste0(vocabulary_url, c("/z4s", "/z6d"))
  current_label <- "Leitidee Daten und Zufall"
  other_label <- "Leitidee Raum und Form"
  annotation <- "4:Leitidee Raum und Form"
  vocabulary_available <- TRUE
  leitidee_profile <- function(profile_id, saved_label, annotation = NULL) {
    list(profileId = profile_id, order = 0L, entries = list(list(
      id = "iqb_competence",
      label = list(list(lang = "de", value = "Leitidee")),
      value = list(list(
        id = ids[1],
        label = list(list(lang = "de", value = saved_label)),
        annotation = annotation
      ))
    )))
  }
  unit <- list(
    id = 10L, key = "U1", name = "Unit 1", groupName = "Group A", state = 1L,
    lastChangedDefinition = "2026-01-01T00:00:00Z",
    lastChangedScheme = "2026-01-01T00:00:00Z",
    lastChangedMetadata = "2026-01-01T00:00:00Z",
    metadata = list(
      profiles = list(leitidee_profile(
        "unit-profile", current_label, list(list(lang = "de", value = annotation))
      )),
      items = list(
        list(id = "item-1", profiles = list(leitidee_profile("item-profile", "4:Leitidee Daten und Zufall"))),
        list(id = "item-2", profiles = list(leitidee_profile("item-profile", current_label)))
      )
    )
  )
  testthat::local_mocked_bindings(
    get_settings = function(workspace, metadata = TRUE) {
      tibble::tibble(
        ws_id = 1L, ws_label = "Workspace 1", wsg_id = 10L, wsg_label = "Workspace Group",
        states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff"))
      )
    },
    prepare_profile_list = function(url, timeout = NULL) {
      if (!vocabulary_available) stop("Vocabulary unavailable")
      tibble::tibble(id = ids, notation = c("5", "4"), prefLabel.de = c(current_label, other_label))
    },
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) list(unit),
    .package = "httr2"
  )

  workspace <- fake_studio_workspace()
  fresh <- get_units(workspace)
  expected <- rep("5 Leitidee Daten und Zufall", 2)
  expect_identical(fresh$unit_profiles[[1]]$value_text, annotation)
  expect_identical(fresh$items_profiles[[1]]$value_text, expected)

  legacy <- fresh
  legacy$unit_profiles[[1]]$value_is_annotation <- NULL
  legacy$unit_profiles[[1]]$value_text <- "5 Leitidee Daten und Zufall"
  legacy$items_profiles[[1]]$value_is_annotation <- NULL
  vocabulary_available <- FALSE
  restored <- get_units(workspace, units = legacy)
  expect_identical(restored$unit_profiles[[1]]$value_text, annotation)
  expect_identical(restored$items_profiles[[1]]$value_text, expected)
  vocabulary_available <- TRUE

  legacy$items_profiles[[1]]$value_is_annotation <- c(NA, FALSE)
  legacy$items_profiles[[1]]$value_text <- c("5 4:Leitidee Daten und Zufall", "{4} 4 Leitidee Raum und Form")
  repaired <- get_units(workspace, units = legacy)
  expect_identical(repaired$unit_profiles[[1]]$value_text, annotation)
  expect_identical(repaired$unit_profiles[[1]]$value_is_annotation, TRUE)
  expect_identical(repaired$items_profiles[[1]]$value_text, expected)
  expect_identical(repaired$items_profiles[[1]]$value_is_annotation, c(FALSE, FALSE))

  different_text <- legacy
  different_text$items_profiles[[1]]$value_text[1L] <- annotation
  unverified <- get_units(workspace, units = different_text)
  expect_identical(unverified$items_profiles[[1]]$value_text, c(annotation, expected[2L]))
  expect_identical(unverified$items_profiles[[1]]$value_is_annotation, c(NA, FALSE))

  item_annotations <- c("First item annotation", "Second item annotation")
  for (i in seq_along(item_annotations)) {
    unit$metadata$items[[i]]$profiles <- list(leitidee_profile(
      "item-profile", current_label, list(list(lang = "de", value = item_annotations[i]))
    ))
  }
  unit$metadata$items <- rev(unit$metadata$items)
  reordered_cache <- legacy
  reordered_cache$items_profiles[[1]]$value_is_annotation <- c(NA, NA)
  reordered <- get_units(workspace, units = reordered_cache)
  expect_identical(reordered$items_list, reordered_cache$items_list)
  expect_identical(reordered$items_profiles[[1]]$value_text, item_annotations)
  expect_identical(reordered$items_profiles[[1]]$value_is_annotation, c(TRUE, TRUE))

  reordered_cache$items_list[[1]]$item_id[] <- "duplicate-id"
  for (i in seq_along(item_annotations)) {
    unit$metadata$items[[i]]$id <- "duplicate-id"
  }
  ambiguous <- get_units(workspace, units = reordered_cache)
  expect_identical(ambiguous$items_profiles, reordered_cache$items_profiles)

  item_uuids <- c("3b8bb988-c351-4f27-b5b1-92ef6fbe7098", "3b8bb988-c351-4f27-b5b1-92ef6fbe7099")
  reordered_cache$items_list[[1]]$item_uuid <- item_uuids
  for (i in seq_along(item_uuids)) {
    unit$metadata$items[[i]]$uuid <- rev(item_uuids)[i]
  }
  reordered_by_uuid <- get_units(workspace, units = reordered_cache)
  expect_identical(reordered_by_uuid$items_profiles[[1]]$value_text, item_annotations)
  expect_identical(reordered_by_uuid$items_profiles[[1]]$value_is_annotation, c(TRUE, TRUE))

  # A legacy text can be a manual annotation even when it matches a published label.
  unit$metadata <- NULL
  legacy$unit_profiles[[1]]$value_text <- annotation
  legacy$items_profiles[[1]]$value_text[1] <- annotation
  preserved <- get_units(workspace, units = legacy)
  expect_identical(preserved$unit_profiles, legacy$unit_profiles)
  expect_identical(preserved$items_profiles[[1]]$value_text, c(annotation, expected[2]))
  expect_identical(preserved$items_profiles[[1]]$value_is_annotation, c(NA, FALSE))

  preserved_again <- get_units(workspace, units = preserved)
  expect_identical(preserved_again$unit_profiles, preserved$unit_profiles)
  expect_identical(preserved_again$items_profiles, preserved$items_profiles)
})

test_that("get_units verifies both prefixed labels against the Studio vocabulary title", {
  ids <- paste0("https://w3id.org/iqb/v51/im/test-", 1:3)
  titles <- c("4 Farben", "4 Formen", "Anmerkung")
  displayed <- c("1.1 4 Farben", "4 Formen", "1.3 Anmerkung")
  note <- "  7 Anmerkung  "
  notation <- c("2.1", "2.2", "2.3")
  studio_text <- function(text) list(list(lang = "de", value = text))
  profile <- list(profileId = "standards", order = 0L, entries = lapply(seq_along(ids), function(i) {
    list(
      id = paste0("Bildungsstandard_", i),
      valueAsText = studio_text(displayed[i]),
      value = list(list(id = ids[i], label = studio_text(titles[i])))
    )
  }))
  unit <- list(
    id = 10L, key = "U1", name = "Unit 1", groupName = "Group A", state = 1L,
    lastChangedDefinition = "2026-01-01T00:00:00Z",
    lastChangedScheme = "2026-01-01T00:00:00Z",
    lastChangedMetadata = "2026-01-01T00:00:00Z",
    metadata = list(profiles = list(profile), items = list(list(id = "item-1", profiles = list(profile))))
  )
  testthat::local_mocked_bindings(
    get_settings = function(workspace, metadata = TRUE) {
      tibble::tibble(
        ws_id = 1L, ws_label = "Workspace 1", wsg_id = 10L, wsg_label = "Workspace Group",
        states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff"))
      )
    },
    prepare_profile_list = function(url, timeout = NULL) {
      tibble::tibble(id = ids, notation = notation, prefLabel.de = titles)
    },
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) list(unit),
    .package = "httr2"
  )

  workspace <- fake_studio_workspace()
  legacy <- get_units(workspace)
  columns <- c("unit_profiles", "items_profiles")
  for (column in columns) {
    values <- legacy[[column]][[1L]]
    expect_identical(values$value_text, paste(notation, titles))
    values$value_text[2L] <- "7 Formen"
    legacy[[column]][[1L]] <- dplyr::select(values, -dplyr::any_of(c(
      "value_is_annotation", "value_annotation_label", "value_resolved_notation", "value_saved_label", "value_raw_annotation"
    )))
  }

  notation <- c("3.1", "3.2", "3.3")
  profile$entries[[3L]]$value[[1L]]$annotation <- studio_text(note)
  unit$metadata$profiles <- list(profile)
  unit$metadata$items[[1L]]$profiles <- list(profile)
  fresh <- get_units(workspace)
  repaired <- get_units(workspace, units = legacy)
  for (column in columns) {
    values <- repaired[[column]][[1L]]
    expect_identical(fresh[[column]][[1L]]$value_text, c("3.1 4 Farben", "3.2 4 Formen", note))
    expect_identical(values$value_text, c("3.1 4 Farben", "7 Formen", note))
    expect_identical(values$value_is_annotation, c(FALSE, NA, TRUE))
    expect_identical(values$value_saved_label, titles)
    expect_identical(values$value_raw_annotation, c(NA_character_, NA_character_, note))
  }

  # Older snapshots keep the annotation decision but discard its source evidence.
  for (i in 1:2) {
    code <- paste0("1.", i)
    profile$entries[[i]]$valueAsText <- studio_text(paste0("{", code, "} ", titles[i]))
    profile$entries[[i]]$value[[1L]]$annotation <- studio_text(code)
  }
  unit$metadata$profiles <- list(profile)
  unit$metadata$items[[1L]]$profiles <- list(profile)
  notation <- c("1.1", "3.2", "3.3")
  cached <- get_units(workspace)
  for (column in columns) {
    values <- cached[[column]][[1L]]
    expect_false(values$value_is_annotation[1L])
    # Simulate the former resolver's negative decision for the stale second notation.
    values$value_text[2L] <- "1.2"
    values$value_is_annotation[2L] <- TRUE
    values$value_resolved_notation[2L] <- NA_character_
    cached[[column]][[1L]] <- dplyr::select(values, -value_saved_label, -value_raw_annotation)
  }

  notation[1L] <- "3.1"
  restored <- get_units(workspace, units = cached)
  restored_again <- get_units(workspace, units = restored)
  for (column in columns) {
    values <- restored[[column]][[1L]]
    expect_identical(values$value_text, c("3.1 4 Farben", "3.2 4 Formen", note))
    expect_identical(values$value_is_annotation, c(FALSE, FALSE, TRUE))
    expect_identical(values$value_saved_label, titles)
    expect_identical(values$value_raw_annotation, c("1.1", "1.2", note))
    expect_identical(restored_again[[column]], restored[[column]])
  }

  # Distinct profile entries can have the same normalized name and concept ID.
  unit$metadata$profiles[[1L]]$entries[[2L]]$id <- profile$entries[[1L]]$id
  unit$metadata$profiles[[1L]]$entries[[2L]]$value[[1L]]$id <- ids[1L]
  duplicate_keys <- c("profile_name", "value_id")
  legacy$unit_profiles[[1L]][2L, duplicate_keys] <- legacy$unit_profiles[[1L]][1L, duplicate_keys]
  ambiguous <- get_units(workspace, units = legacy)
  expect_identical(ambiguous$unit_profiles, legacy$unit_profiles)
})
