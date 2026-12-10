annotation_review_units <- function(saved_label = NA_character_, published_label = NA_character_,
                                    notations = character(), annotation = "  Eigener Hinweis  ",
                                    display = "Eigener Hinweis") {
  profile_url <- "https://example.test/annotation-profile"
  vocabulary_url <- "https://example.test/annotation-vocabulary"
  concept_id <- paste0(vocabulary_url, "/selected")
  profile <- list(profileId = profile_url, order = 0L, entries = list(list(
    id = "topic", label = "Thema", valueAsText = display,
    value = list(list(id = concept_id, label = saved_label, annotation = annotation))
  )))
  raw <- list(profiles = list(profile), items = list(list(id = "I1", profiles = list(profile))))
  units <- dplyr::bind_cols(tibble::tibble(ws_id = 1L, unit_id = 1L), prepare_metadata(raw))
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, unit_md_profile = profile_url, item_md_profile = profile_url
  )
  attr(units, "metadata_snapshot") <- new_metadata_snapshot(
    profiles = stats::setNames(list(tibble::tibble(
      profile_entry_id = "topic", profile_name = "Thema", profile_label = "Thema",
      profile_type = "vocabulary", multiple = FALSE, vocabulary_url = vocabulary_url
    )), profile_url),
    vocabularies = stats::setNames(list(tibble::tibble(
      id = concept_id, label = published_label, notations = list(notations)
    )), vocabulary_url)
  )
  units
}

test_that("a blank published title never promotes an annotation-only display to a factor level", {
  testthat::local_mocked_bindings(
    read_metadata_json = function(...) stop("Synthetic snapshot needs no network access"),
    .package = "eatPrepTBA"
  )
  units <- annotation_review_units(published_label = "")
  original <- serialize(units, NULL)
  expect_identical(units$unit_profiles[[1L]]$value_text, NA_character_)
  resolved <- resolve_metadata_profiles(units, attr(units, "metadata_snapshot"))
  expect_identical(resolved$unit_profiles[[1L]]$value_text, NA_character_)
  out <- add_metadata(resolved, metadata_details = TRUE)
  for (scope in c("unit", "item")) {
    expect_identical(out[[paste0(scope, "_metadata")]][[1L]]$Thema, NA_character_)
    details <- out[[paste0(scope, "_metadata_details")]][[1L]]
    expect_identical(details$value_status, "label_missing")
    expect_identical(details$value_annotation, "  Eigener Hinweis  ")
    expect_identical(details$value_saved_display, "Eigener Hinweis")
    expect_identical(details$value_source,
                     units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]$value_source)
    definition <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
    expect_identical(levels(definition$metadata_levels[[1L]]$value_label), character())
  }
  expect_identical(serialize(units, NULL), original)
})

test_that("published titles and codes remain separate from annotation-only saved displays", {
  testthat::local_mocked_bindings(
    read_metadata_json = function(...) stop("Synthetic snapshot needs no network access"),
    .package = "eatPrepTBA"
  )
  cases <- tibble::tribble(
    ~saved, ~published, ~code, ~expected,
    NA_character_, NA_character_, NA_character_, NA_character_,
    NA_character_, NA_character_, "7", "7",
    "Gespeicherter Titel", NA_character_, NA_character_, "Gespeicherter Titel",
    "Gespeicherter Titel", NA_character_, "7", "7 Gespeicherter Titel",
    NA_character_, "Aktueller Titel", NA_character_, "Aktueller Titel",
    NA_character_, "Aktueller Titel", "7", "7 Aktueller Titel",
    "Gespeicherter Titel", "Aktueller Titel", NA_character_, "Aktueller Titel",
    "Gespeicherter Titel", "Aktueller Titel", "7", "7 Aktueller Titel"
  )
  for (i in seq_len(nrow(cases))) {
    code <- if (is.na(cases$code[i])) character() else cases$code[i]
    units <- annotation_review_units(cases$saved[i], cases$published[i], code)
    out <- add_metadata(units, metadata_details = TRUE)
    for (scope in c("unit", "item")) {
      value <- out[[paste0(scope, "_metadata")]][[1L]]$Thema
      expect_identical(value, cases$expected[i], info = paste("case", i, scope))
      details <- out[[paste0(scope, "_metadata_details")]][[1L]]
      expect_identical(details$value_raw_annotation, "  Eigener Hinweis  ")
      expect_identical(details$value_annotation, "  Eigener Hinweis  ")
      expect_identical(details$value_saved_label, cases$saved[i])
      expect_identical(details$value_saved_display, "Eigener Hinweis")
      expect_identical(details$value_source,
                       units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]$value_source)
      definition <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
      levels <- levels(definition$metadata_levels[[1L]]$value_label)
      expect_false("Eigener Hinweis" %in% levels)
      expect_identical(is.na(factor(value, levels = levels)), is.na(value))
    }
  }
})

test_that("a confirmed title equal to an annotation remains a controlled title", {
  testthat::local_mocked_bindings(
    read_metadata_json = function(...) stop("Synthetic snapshot needs no network access"),
    .package = "eatPrepTBA"
  )
  for (published in c(NA_character_, "Eigener Hinweis")) {
    units <- annotation_review_units(saved_label = "Eigener Hinweis", published_label = published)
    out <- add_metadata(units, metadata_details = TRUE)
    expect_identical(out$unit_metadata[[1L]]$Thema, "Eigener Hinweis")
    expect_identical(out$unit_metadata_details[[1L]]$value_annotation, "  Eigener Hinweis  ")
    definition <- extract_metadata(out)$unit_md_profile
    expect_identical(levels(definition$metadata_levels[[1L]]$value_label), "Eigener Hinweis")
  }
})
