cardinality_fixture <- function(entries, multiple = FALSE, scope = "both", copies = 1L,
                                vocabulary = NULL) {
  units <- export_fixture(entries = entries, vocabulary = vocabulary)
  snapshot <- attr(units, "metadata_snapshot")
  snapshot$profiles[[1L]]$multiple <- multiple
  attr(units, "metadata_snapshot") <- snapshot
  profile <- list(profileId = names(snapshot$profiles)[1L], order = 0L, entries = entries)
  profiles <- rep(list(profile), copies)
  prepared <- prepare_metadata(list(
    profiles = if (scope %in% c("both", "unit")) profiles else list(),
    items = list(list(id = "I1", profiles = if (scope %in% c("both", "item")) profiles else list()))
  ))
  for (column in names(prepared)) units[[column]] <- prepared[[column]]
  units
}

test_that("scalar exports collapse repeated selections but retain every original source", {
  id <- "https://w3id.org/iqb/v51/im/known"
  repeated <- export_entry("topic", "Thema", rep(id, 2L), c("Old title A", "Old title B"))
  repeated$value[[1L]]$annotation <- "First note"
  repeated$value[[2L]]$annotation <- "Second note"
  fixtures <- list(
    cardinality_fixture(list(repeated)),
    cardinality_fixture(list(export_entry("topic", "Thema", id, "Old title", annotation = "Note")), copies = 2L)
  )
  for (units in fixtures) {
    original <- serialize(units, NULL)
    out <- add_metadata(units, metadata_details = TRUE)
    for (scope in c("unit", "item")) {
      expect_identical(out[[paste0(scope, "_metadata")]][[1L]]$Thema, "5 Bekannt")
      details <- out[[paste0(scope, "_metadata_details")]][[1L]]
      sources <- units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]
      expect_identical(nrow(details), 2L)
      expect_identical(details$value_source, sources$value_source)
      expect_identical(details$value_raw_annotation, sources$value_raw_annotation)
      expect_identical(details$value_saved_label, sources$value_saved_label)
    }
    expect_identical(serialize(units, NULL), original)
  }
})

test_that("scalar empty field entries do not hide a value in either ordering", {
  filled <- export_entry("topic", "Thema", "https://w3id.org/iqb/v51/im/known", "Old")
  empty <- list(id = "topic", label = "Thema", value = list())
  missing <- list(id = "topic", label = "Thema")
  blank <- list(id = "topic", label = "Thema", value = list(raw = "", asText = " \t "))
  cases <- list(list(empty, filled, missing), list(filled, empty, blank), list(empty, missing, blank))
  for (i in seq_along(cases)) {
    units <- cardinality_fixture(cases[[i]])
    out <- add_metadata(units, metadata_details = TRUE)
    for (scope in c("unit", "item")) {
      expected <- if (i == 3L) NA_character_ else "5 Bekannt"
      expect_identical(out[[paste0(scope, "_metadata")]][[1L]]$Thema, expected)
      details <- out[[paste0(scope, "_metadata_details")]][[1L]]
      sources <- units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]
      expect_identical(nrow(details), 3L)
      expect_identical(details$value_source, sources$value_source)
      definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
      levels <- levels(definitions$metadata_levels[[1L]]$value_label)
      expect_false(any(is.na(levels) | !nzchar(trimws(levels))))
    }
  }
})

test_that("real scalar conflicts report field and item context without value payloads", {
  ids <- paste0("https://w3id.org/iqb/v51/im/", c("known", "other", "private-missing"))
  vocabulary <- tibble::tibble(id = ids[1:2], label = "Same title", notations = list("5", "5"))
  different_ids <- export_entry("topic", "Thema", ids[1:2], rep("PRIVATE_OLD_VALUE", 2L))
  unknown_id <- export_entry("topic", "Thema", ids[c(1L, 3L)], c("PRIVATE_OLD_VALUE", NA_character_))
  aliases <- export_entry("topic", "Thema", rep(ids[1L], 2L), rep("PRIVATE_OLD_VALUE", 2L))
  aliases$value[[1L]]$annotation <- "A"
  aliases$value[[2L]]$annotation <- "B"
  alias_vocabulary <- tibble::tibble(id = ids[1L], label = "Same title", notations = list(c("A", "B")))
  cases <- list(
    list(entry = different_ids, vocabulary = vocabulary),
    list(entry = unknown_id, vocabulary = vocabulary),
    list(entry = aliases, vocabulary = alias_vocabulary)
  )
  for (case in cases) {
    repeated_first <- case$entry
    repeated_first$value <- repeated_first$value[1L]
    entries <- list(list(id = "topic", label = "Thema", value = list()), case$entry, repeated_first)
    for (scope in c("unit", "item")) {
      units <- cardinality_fixture(entries, scope = scope, vocabulary = case$vocabulary)
      original <- serialize(units, NULL)
      error <- tryCatch(add_metadata(units), error = identity)
      expect_s3_class(error, "metadata_cardinality_error")
      expect_identical(error$ws_id, 1L)
      expect_identical(error$unit_id, 1L)
      expect_identical(error$unit_key, "U1")
      expect_identical(error$item_no, if (scope == "item") 1L else NA_integer_)
      expect_identical(error$item_id, if (scope == "item") "I1" else NA_character_)
      expect_identical(error$profile_entry_id, "topic")
      expect_identical(error$profile_url, "https://example.org/metadata-profile")
      expect_identical(error$selection_count, 2L)
      expect_match(conditionMessage(error), "topic", fixed = TRUE)
      expect_match(conditionMessage(error), "U1", fixed = TRUE)
      if (scope == "item") expect_match(conditionMessage(error), "I1", fixed = TRUE)
      expect_false(grepl("PRIVATE_OLD_VALUE|private-missing|Same title", conditionMessage(error)))
      expect_false(any(c("value_id", "value_text", "value_source", "value_annotation") %in% names(error)))
      expect_identical(serialize(units, NULL), original)
    }
  }
})

test_that("multiple fields keep selection ordering duplicates and empty entries", {
  url <- "https://w3id.org/iqb/v51/im"
  vocabulary <- tibble::tibble(id = paste0(url, c("/a", "/b")), label = c("A", "B"), notations = list("1", "2"))
  entries <- list(
    list(id = "topic", label = "Thema", value = list()),
    export_entry("topic", "Thema", vocabulary$id[c(2L, 1L, 1L)], c("Old B", "Old A", "Old A"))
  )
  units <- cardinality_fixture(entries, multiple = TRUE, vocabulary = vocabulary)
  out <- add_metadata(units, metadata_details = TRUE)
  for (scope in c("unit", "item")) {
    expect_identical(out[[paste0(scope, "_metadata")]][[1L]]$Thema,
                     list(c(NA_character_, "2 B", "1 A", "1 A")))
    details <- out[[paste0(scope, "_metadata_details")]][[1L]]
    sources <- units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]
    expect_identical(nrow(details), 4L)
    expect_identical(details$value_source, sources$value_source)
  }
})
