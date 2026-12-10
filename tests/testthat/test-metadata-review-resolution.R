review_resolution_units <- function(urls, labels, codes, saved, annotations = NA_character_,
                                    displays = NA_character_) {
  profile_url <- "https://example.test/review-profile"
  concept_id <- "https://external.test/shared-concept"
  names <- paste0("Field", seq_along(urls))
  annotations <- rep_len(annotations, length(urls))
  displays <- rep_len(displays, length(urls))
  entries <- lapply(seq_along(urls), function(i) list(
    id = names[i], label = names[i], valueAsText = displays[i],
    value = list(list(id = concept_id, label = saved[i], annotation = annotations[i]))
  ))
  profile <- list(profileId = profile_url, entries = entries)
  raw <- list(profiles = list(profile), items = list(list(id = "I1", profiles = list(profile))))
  units <- dplyr::bind_cols(tibble::tibble(ws_id = 1L, unit_id = 1L), prepare_metadata(raw))
  fields <- tibble::tibble(
    profile_entry_id = names, profile_name = names, profile_label = names,
    profile_type = "vocabulary", multiple = FALSE, vocabulary_url = urls
  )
  vocabularies <- stats::setNames(lapply(seq_along(urls), function(i) {
    tibble::tibble(id = concept_id, label = labels[i], notations = list(codes[[i]]))
  }), urls)
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, unit_md_profile = profile_url, item_md_profile = profile_url
  )
  attr(units, "metadata_snapshot") <- new_metadata_snapshot(
    stats::setNames(list(fields), profile_url), vocabularies
  )
  units
}

test_that("missing published titles use a chosen alias exactly once", {
  testthat::local_mocked_bindings(
    read_metadata_json = function(...) stop("No network access in synthetic review"), .package = "eatPrepTBA"
  )
  cases <- list(
    list(codes = c("A", "B"), saved = "A Original title", annotation = "B", expected = "B Original title"),
    list(codes = c("A", "5"), saved = "A 5 Farben", annotation = "5", expected = "5 5 Farben")
  )
  for (case in cases) {
    units <- review_resolution_units("https://example.test/vocab", NA_character_, list(case$codes),
                                    case$saved, case$annotation)
    out <- add_metadata(units, metadata_details = TRUE)
    for (scope in c("unit", "item")) {
      expect_identical(out[[paste0(scope, "_metadata")]][[1L]]$Field1, case$expected)
      details <- out[[paste0(scope, "_metadata_details")]][[1L]]
      expect_identical(details$value_saved_label, case$saved)
      expect_identical(details$value_status, "label_missing")
      expect_identical(details$value_raw_annotation, case$annotation)
      expect_identical(details$value_annotation, NA_character_)
      expect_identical(details$value_source,
                       units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]$value_source)
      definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
      levels <- levels(definitions$metadata_levels[[1L]]$value_label)
      expect_false(anyNA(factor(case$expected, levels = levels)))
    }
  }
})

test_that("missing published titles retain saved displays while excluding annotation-only text", {
  testthat::local_mocked_bindings(
    read_metadata_json = function(...) stop("No network access in synthetic review"), .package = "eatPrepTBA"
  )
  cases <- tibble::tribble(
    ~saved, ~display, ~annotation, ~code, ~expected,
    NA_character_, "Original title", NA_character_, "B", "B Original title",
    NA_character_, "B Original title", NA_character_, "B", "B Original title",
    NA_character_, "Note", "Note", "B", "B",
    NA_character_, "Note", "Note", NA_character_, NA_character_,
    "Confirmed title", "Note", "Note", "B", "B Confirmed title"
  )
  for (i in seq_len(nrow(cases))) {
    codes <- if (is.na(cases$code[i])) character() else cases$code[i]
    units <- review_resolution_units("https://example.test/vocab", NA_character_, list(codes),
                                    cases$saved[i], cases$annotation[i], cases$display[i])
    original <- serialize(units, NULL)
    out <- add_metadata(units, metadata_details = TRUE)
    for (scope in c("unit", "item")) {
      expect_identical(out[[paste0(scope, "_metadata")]][[1L]]$Field1, cases$expected[i])
      details <- out[[paste0(scope, "_metadata_details")]][[1L]]
      expect_identical(details$value_saved_display, cases$display[i])
      expect_identical(details$value_annotation, cases$annotation[i])
      expect_identical(details$value_source,
                       units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]$value_source)
      definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
      levels <- levels(definitions$metadata_levels[[1L]]$value_label)
      expect_false("Note" %in% levels)
      expect_identical(is.na(factor(cases$expected[i], levels = levels)), is.na(cases$expected[i]))
    }
    expect_identical(serialize(units, NULL), original)
  }
})

test_that("a trailing slash in a URL query keeps distinct vocabulary resources separate", {
  testthat::local_mocked_bindings(
    read_metadata_json = function(...) stop("No network access in synthetic review"), .package = "eatPrepTBA"
  )
  units <- review_resolution_units(
    c("https://example.test/vocab?edition=/", "https://example.test/vocab?edition="),
    c("First current", "Second current"), list("A", "B"), c("First saved", "Second saved")
  )
  out <- add_metadata(units, metadata_details = TRUE)
  for (scope in c("unit", "item")) {
    values <- out[[paste0(scope, "_metadata")]][[1L]]
    expect_identical(values$Field1, "A First current")
    expect_identical(values$Field2, "B Second current")
    details <- out[[paste0(scope, "_metadata_details")]][[1L]]
    expect_identical(details$value_status, rep("resolved", 2L))
    expect_identical(details$value_source,
                     units[[if (scope == "unit") "unit_profiles" else "items_profiles"]][[1L]]$value_source)
    definitions <- extract_metadata(out)[[paste0(scope, "_md_profile")]]
    expect_identical(levels(definitions$metadata_levels[[1L]]$value_label), "A First current")
    expect_identical(levels(definitions$metadata_levels[[2L]]$value_label), "B Second current")
  }
})
