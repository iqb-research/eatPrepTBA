output_compatibility_fixture <- function(empty = FALSE) {
  url <- "https://w3id.org/iqb/v51/im"
  fields <- tibble::tibble(
    profile_entry_id = c("title", "empty", "standards", "second", "unused"),
    profile_name = c("Titel", "Leer", "Standards", "Nur_zweite_Aufgabe", "Nur_Definition"),
    profile_label = profile_name,
    profile_type = c("text", "text", "vocabulary", "text", "vocabulary"),
    multiple = c(FALSE, FALSE, TRUE, FALSE, TRUE),
    vocabulary_url = c(NA_character_, NA_character_, url, NA_character_, url)
  )
  vocabulary <- tibble::tibble(id = paste0(url, c("/a", "/b")), label = c("Alpha", "Beta"),
                              notations = list("1", "2"))
  entry <- function(id, value = list()) list(
    id = id, label = fields$profile_label[match(id, fields$profile_entry_id)], value = value
  )
  standards <- function(index) entry("standards", lapply(index, function(i) {
    list(id = vocabulary$id[i], label = paste("Old", i))
  }))
  profile <- function(entries) list(profileId = "https://example.org/metadata-profile", order = 0L, entries = entries)
  item <- function(id, entries = list()) list(id = id, profiles = list(profile(entries)))
  raw <- if (empty) list(list(items = list(item("I0")))) else list(
    list(profiles = list(profile(list(entry("title", "Erste Aufgabe"), entry("empty")))),
         items = list(item("I1", list(entry("title", "Erstes Item"), entry("empty"))),
                      item("I2", list(entry("title", "Zweites Item"), entry("standards"))))),
    list(profiles = list(profile(list(standards(1:2), entry("second", "Nur hier")))),
         items = list(item("I3", list(standards(2:1), entry("second", "Nur hier"))), item("I4")))
  )
  prepared <- lapply(raw, prepare_metadata)
  units <- export_fixture(fields = fields, entries = list(), vocabulary = vocabulary)[rep(1L, length(raw)), ]
  units$unit_id <- seq_along(raw)
  units$unit_key <- paste0("U", seq_along(raw))
  for (column in c("unit_profiles", "items_profiles", "items_list")) {
    units[[column]] <- lapply(prepared, function(value) value[[column]][[1L]])
  }
  metadata_project_profiles(units, FALSE)
}

test_that("observed fields define the global export schema and preserve missing versus empty selections", {
  units <- output_compatibility_fixture()
  expected_fields <- c("Titel", "Leer", "Standards", "Nur_zweite_Aufgabe")
  exported <- lapply(c(FALSE, TRUE), function(details) add_metadata(units, metadata_details = details))
  expect_identical(exported[[1L]]$unit_metadata, exported[[2L]]$unit_metadata)
  expect_identical(exported[[1L]]$item_metadata, exported[[2L]]$item_metadata)
  for (out in exported) {
    for (scope in c("unit", "item")) {
      tables <- out[[paste0(scope, "_metadata")]]
      for (table in tables) {
        actual_fields <- setdiff(names(table), c("item_no", "item_id", "variable_id", "variable_ref"))
        expect_setequal(actual_fields, expected_fields)
        expect_true(all(is.na(table$Leer)))
      }
      definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
      expect_identical(definitions$profile_entry_id, c("title", "empty", "standards", "second", "unused"))
      unused <- which(definitions$profile_entry_id == "unused")
      expect_identical(levels(definitions$metadata_levels[[unused]]$value_label), c("1 Alpha", "2 Beta"))
    }
    expect_identical(out$unit_metadata[[1L]]$Standards, list(NULL))
    expect_identical(out$unit_metadata[[2L]]$Standards, list(c("1 Alpha", "2 Beta")))
    expect_identical(out$unit_metadata[[2L]]$Titel, NA_character_)
    expect_identical(out$unit_metadata[[1L]]$Nur_zweite_Aufgabe, NA_character_)
    expect_identical(out$item_metadata[[1L]]$Standards, list(NULL, NA_character_))
    expect_identical(out$item_metadata[[2L]]$Standards, list(c("2 Beta", "1 Alpha"), NULL))
    expect_identical(out$item_metadata[[1L]]$Nur_zweite_Aufgabe, rep(NA_character_, 2L))
  }
  expect_identical(add_metadata(exported[[1L]]), exported[[1L]])
  expect_identical(add_metadata(exported[[2L]]), exported[[1L]])
  expect_identical(add_metadata(exported[[1L]], metadata_details = TRUE), exported[[2L]])
})

test_that("filtering units removes fields observed only in discarded units independently for each scope", {
  units <- output_compatibility_fixture()
  exported <- add_metadata(units)
  first <- add_metadata(units[1L, ])
  expect_setequal(names(first$unit_metadata[[1L]]), c("Titel", "Leer"))
  expect_setequal(setdiff(names(first$item_metadata[[1L]]), c("item_no", "item_id", "variable_id", "variable_ref")),
                  c("Titel", "Leer", "Standards"))
  expect_identical(first$item_metadata[[1L]]$Standards, list(NULL, NA_character_))
  second <- add_metadata(units[2L, ])
  expect_setequal(names(second$unit_metadata[[1L]]), c("Standards", "Nur_zweite_Aufgabe"))
  expect_setequal(setdiff(names(second$item_metadata[[1L]]), c("item_no", "item_id", "variable_id", "variable_ref")),
                  c("Standards", "Nur_zweite_Aufgabe"))
  repeated <- add_metadata(exported[1L, ])
  expect_identical(repeated$unit_metadata, first$unit_metadata)
  expect_identical(repeated$item_metadata, first$item_metadata)
  expect_identical(nrow(extract_metadata(first)$unit_md_profile), 5L)
  expect_identical(nrow(extract_metadata(second)$item_md_profile), 5L)
})

test_that("pure profile definitions create no output fields when there are no active entries", {
  units <- output_compatibility_fixture(empty = TRUE)
  for (details in c(FALSE, TRUE)) {
    out <- add_metadata(units, metadata_details = details)
    expect_identical(nrow(out$unit_metadata[[1L]]), 1L)
    expect_identical(ncol(out$unit_metadata[[1L]]), 0L)
    expect_identical(out$item_metadata[[1L]]$item_id, "I0")
    expect_setequal(names(out$item_metadata[[1L]]), c("item_no", "item_id", "variable_id", "variable_ref"))
    expect_identical(nrow(extract_metadata(out)$unit_md_profile), 5L)
    expect_identical(nrow(extract_metadata(out)$item_md_profile), 5L)
    expect_identical(add_metadata(out, metadata_details = details), out)
  }
})
