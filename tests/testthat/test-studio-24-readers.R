test_that("a Studio 24 refresh replaces migrated metadata even with unchanged timestamps", {
  profile <- "https://example.test/profile"
  vocab <- "https://example.test/terms"
  term <- paste0(vocab, "/a")
  fields <- tibble::tibble(
    profile_entry_id = c("topic", "count", "time", "empty", "flag"),
    profile_name = profile_entry_id, profile_label = profile_entry_id,
    profile_type = c("vocabulary", "number", "number", "text", "boolean"),
    multiple = FALSE, vocabulary_url = c(vocab, rep(NA_character_, 4L))
  )
  snapshot <- new_metadata_snapshot(
    profiles = stats::setNames(list(fields), profile),
    vocabularies = stats::setNames(list(
      tibble::tibble(id = term, label = "Alpha", notations = list("2"))
    ), vocab)
  )
  settings <- tibble::tibble(
    ws_id = 1L, ws_label = "Workspace", wsg_id = 10L, wsg_label = "Group",
    states = list(tibble::tibble(state_id = 1L)), unit_md_profile = profile,
    item_md_profile = profile
  )
  text <- function(value) list(list(lang = "de", value = value))
  entry <- function(id, value) list(id = id, label = id, value = value)
  profiles <- function(...) list(list(profileId = profile, order = 0L, entries = list(...)))
  count <- entry("count", list(raw = "0", asText = text("0")))
  unit <- list(
    id = 10L, key = "ABC", name = "Unit", groupName = "Group", state = 1L,
    lastChangedDefinition = "same", lastChangedScheme = "same", lastChangedMetadata = "same",
    metadata = list(
      profiles = profiles(
        entry("topic", list(list(id = term, label = text("Alpha"), annotation = text("1")))),
        count, entry("time", list(raw = "0", asText = text("00:00"))), entry("empty", list())
      ),
      items = list(list(id = "I1", profiles = profiles(entry("flag", list(raw = "false")))))
    )
  )
  testthat::local_mocked_bindings(
    get_settings = function(...) settings, load_metadata_snapshot = function(...) snapshot,
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req, resp_body_json = function(...) list(unit),
    .package = "httr2"
  )
  old <- add_metadata(get_units(fake_studio_workspace()))
  expect_true(all(c("time", "empty") %in% names(old$unit_metadata[[1L]])))
  expect_true("flag" %in% names(old$item_metadata[[1L]]))

  unit$key <- "ABC (b)"
  topic <- entry("topic", list(list(id = term, label = text("Alpha"), annotation = text("2"))))
  topic$valueAsText <- text("2 Alpha")
  unit$metadata$profiles <- profiles(topic, count)
  unit$metadata$items[[1L]]$profiles <- list()
  ws <- fake_studio_workspace(fake_studio_login(app_version = "24.0.0"))
  expect_warning(current <- get_units(ws, units = old, metadata_details = TRUE),
                 class = "eatPrepTBA_possible_unit_renames")
  expect_warning(fresh <- get_units(ws), class = "eatPrepTBA_possible_unit_renames")
  expect_identical(current$metadata_original, fresh$metadata_original)
  expect_identical(current$unit_key, unit$key)
  expect_identical(current$unit_profiles[[1L]]$value_raw_annotation[1L], "2")
  out <- add_metadata(current)
  expect_identical(out$unit_metadata, add_metadata(fresh)$unit_metadata)
  expect_named(out$unit_metadata[[1L]], c("topic", "count"))
  expect_identical(out$unit_metadata[[1L]]$topic, "2 Alpha")
  expect_identical(out$unit_metadata[[1L]]$count, "0")
  expect_false("flag" %in% names(out$item_metadata[[1L]]))
  expect_identical(out$item_metadata[[1L]]$item_id, "I1")
})

test_that("a reduced Studio 24 coding report retains the keys of reported problems", {
  # Studio omits an information unit with only NO_VALUE variables. A unit
  # with no variables can still need a scheme. An unreadable one stays in
  # the report even when the workspace hides the coding tab.
  units <- list(list(id = 1L, key = "INFO", name = "Instructions"),
                list(id = 2L, key = "EMPTY", name = "Empty"),
                list(id = 3L, key = "ABC (a)", name = "Renamed"))
  report <- list(
    list(unit = "<a href=#/a/1/2>EMPTY: Empty</a>", validation = "SCHEME_MISSING_OR_TOO_OLD"),
    list(unit = "<a href=#/a/1/3>ABC (a): Renamed</a>", validation = "SCHEME_UNREADABLE")
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) if (length(resp$endpoint) == 3L) units else report,
    .package = "httr2"
  )
  ws <- fake_studio_workspace(fake_studio_login(app_version = "24.0.0"))
  expect_length(list_units(ws)[[1L]]$units, 3L)
  out <- get_coding_report(ws)
  expect_identical(out$unit_key, c("EMPTY", "ABC (a)"))
  expect_identical(out$unit_id, c(2L, 3L))
  report <- report[2L]
  expect_identical(get_coding_report(ws), out[2L, ])
  report <- list()
  expect_identical(get_coding_report(ws), out[0, ])
})
