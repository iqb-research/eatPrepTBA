review_resource_document <- function(labels = list(de = "Formen")) {
  list(hasTopConcept = list(list(id = "https://example.test/vocabulary/forms",
                                prefLabel = labels, notation = "1")))
}

test_that("resource scalar fields reject arrays and wrong types without coercion", {
  entry <- list(id = "topic", type = "vocabulary", parameters = list(url = "https://example.test/vocabulary"))
  invalid_text <- list(list(NULL), list(), list("topic"), c("first", "second"), 1, TRUE, list(value = "topic"))
  for (value in invalid_text) {
    for (field in c("id", "type", "url")) {
      invalid <- entry
      if (field == "url") invalid$parameters[[field]] <- value else invalid[[field]] <- value
      expect_error(parse_metadata_fields(list(entries = list(invalid))), class = "metadata_invalid")
    }
    document <- review_resource_document()
    document$hasTopConcept[[1L]]$id <- value
    expect_error(parse_metadata_vocabulary(document), class = "metadata_invalid")
  }
  for (value in list(list(NULL), list(), list(TRUE), c(TRUE, FALSE), 1, "true")) {
    invalid <- entry
    invalid$parameters$allowMultipleValues <- value
    expect_error(parse_metadata_fields(list(entries = list(invalid))), class = "metadata_invalid")
  }
  for (value in list(NULL, FALSE, TRUE)) {
    valid <- entry
    valid$parameters$allowMultipleValues <- value
    expect_identical(parse_metadata_fields(list(entries = list(valid)))$multiple, isTRUE(value))
  }
  expect_identical(parse_metadata_fields(list(entries = list(list(id = "note", type = "text"))))$multiple, FALSE)
})

test_that("profile label translations validate resource scalars before reading them", {
  entry <- list(id = "topic", type = "text")
  for (label in list(list(NULL), list(list(value = list(NULL))),
                     list(list(lang = list(NULL), value = "Thema")), TRUE)) {
    entry$label <- label
    expect_error(parse_metadata_fields(list(entries = list(entry))), class = "metadata_invalid")
  }
  for (label in list("Thema", list(value = "Thema"), list(list(lang = "de", value = "Thema")))) {
    entry$label <- label
    expect_identical(parse_metadata_fields(list(entries = list(entry)))$profile_label, "Thema")
  }
  entry$label <- list(list(lang = "de", value = NULL))
  expect_identical(parse_metadata_fields(list(entries = list(entry)))$profile_label, "topic")
  vocabulary <- review_resource_document()
  vocabulary$hasTopConcept[[1L]]$notation <- list(1, "2")
  expect_identical(parse_metadata_vocabulary(vocabulary)$notations[[1L]], c("1", "2"))
})

test_that("invalid remote scalar fields preserve a complete compatible snapshot", {
  profile_url <- "https://example.test/profile.json"
  vocabulary_url <- "https://example.test/vocabulary"
  valid_profile <- list(entries = list(list(id = "topic", type = "vocabulary",
                                          parameters = list(url = vocabulary_url))))
  valid_vocabulary <- review_resource_document()
  profile <- valid_profile
  vocabulary <- valid_vocabulary
  units <- tibble::tibble(ws_id = 1L, unit_id = 1L, unit_profiles = list(tibble::tibble(
    profile_id = profile_url, profile_entry_id = "topic", profile_name = "topic",
    value_id = valid_vocabulary$hasTopConcept[[1L]]$id
  )))
  attr(units, "ws_settings") <- tibble::tibble(ws_id = 1L, unit_md_profile = profile_url)
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = if (httr2::req_get_url(req) == profile_url) profile else vocabulary)
  })
  previous <- load_metadata_snapshot(units, strict = TRUE)
  expect_true(metadata_snapshot_compatible(previous, units, require_fields = TRUE))
  before <- serialize(previous, NULL)
  expected <- previous
  expected$stale <- TRUE
  for (field in c("concept.id", "id", "type", "url", "allowMultipleValues", "label.value")) {
    profile <- valid_profile
    vocabulary <- valid_vocabulary
    if (field == "concept.id") {
      vocabulary$hasTopConcept[[1L]]$id <- list(NULL)
    } else if (field == "label.value") {
      profile$entries[[1L]]$label <- list(list(lang = "de", value = list(NULL)))
    } else if (field %in% c("url", "allowMultipleValues")) {
      profile$entries[[1L]]$parameters[[field]] <- list(NULL)
    } else {
      profile$entries[[1L]][[field]] <- list(NULL)
    }
    expect_warning(fallback <- load_metadata_snapshot(units, previous = previous, strict = TRUE),
                   class = "metadata_snapshot_stale")
    expect_identical(fallback, expected)
    expect_error(load_metadata_snapshot(units, strict = TRUE), class = "metadata_snapshot_invalid")
  }
  expect_identical(serialize(previous, NULL), before)
  expect_warning(missing <- load_metadata_snapshot(units), class = "metadata_snapshot_invalid")
  expect_null(missing)
})

test_that("invalid preferred labels produce typed metadata errors", {
  invalid <- list(list(NULL), list("Erstes", "Zweites"), c("Erstes", "Zweites"),
                  1, TRUE, list(value = "Formen"), list(list("Formen")))
  for (label in invalid) {
    expect_error(parse_metadata_vocabulary(review_resource_document(list(de = label)),
                                            resource = "https://example.test/vocabulary"),
                 class = "metadata_invalid")
  }
  expect_error(parse_metadata_vocabulary(review_resource_document("Formen")),
               class = "metadata_invalid")
  expect_error(parse_metadata_vocabulary(review_resource_document(list(de = "Formen", en = 1))),
               class = "metadata_invalid")
  error <- tryCatch(parse_metadata_vocabulary(review_resource_document(list(de = list(NULL))),
                                               resource = "https://example.test/vocabulary"),
                    error = identity)
  expect_identical(error$resource, "https://example.test/vocabulary")
})

test_that("missing labels use another language without confusing empty and invalid arrays", {
  for (label in list(NULL, character(), list(), "", " \t ")) {
    result <- parse_metadata_vocabulary(review_resource_document(list(de = label, en = "Shapes")))
    expect_identical(result$label, "Shapes")
  }
  expect_identical(parse_metadata_vocabulary(review_resource_document(list(de = list("Formen"))))$label,
                   "Formen")
  expect_identical(parse_metadata_vocabulary(review_resource_document(NULL))$label, NA_character_)
  flat <- review_resource_document(NULL)
  flat$hasTopConcept[[1L]][["prefLabel.de"]] <- "Formen"
  flat$hasTopConcept[[1L]]$prefLabel <- NULL
  expect_identical(parse_metadata_vocabulary(flat)$label, "Formen")
  flat$hasTopConcept[[1L]]["prefLabel.de"] <- list(list(NULL))
  expect_error(parse_metadata_vocabulary(flat), class = "metadata_invalid")
})

test_that("a null array label uses the complete snapshot fallback", {
  profile_url <- "https://example.test/profile.json"
  vocabulary_url <- "https://example.test/vocabulary?lang=de"
  units <- tibble::tibble(ws_id = 1L, unit_id = 1L)
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, unit_md_profile = profile_url, item_md_profile = profile_url
  )
  profile <- list(entries = list(list(id = "topic", type = "vocabulary",
                                    parameters = list(url = vocabulary_url))))
  labels <- list(de = "Formen")
  calls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    calls <<- c(calls, url)
    httr2::response_json(body = if (url == profile_url) profile else review_resource_document(labels), url = url)
  })
  previous <- load_metadata_snapshot(units, strict = TRUE)
  expect_identical(calls, c(profile_url, "https://example.test/vocabulary/index.json?lang=de"))
  expect_identical(names(previous$vocabularies), vocabulary_url)
  before <- serialize(previous, NULL)
  labels <- list(de = list(NULL))
  expect_warning(fallback <- load_metadata_snapshot(units, previous = previous, strict = TRUE),
                 class = "metadata_snapshot_stale")
  expect_true(fallback$stale)
  expect_identical(fallback$vocabularies, previous$vocabularies)
  expect_identical(serialize(previous, NULL), before)
  expect_error(load_metadata_snapshot(units, strict = TRUE), class = "metadata_snapshot_invalid")
  expect_warning(missing <- load_metadata_snapshot(units), class = "metadata_snapshot_invalid")
  expect_null(missing)
})

test_that("vocabulary URLs normalize only the path and preserve query and fragment", {
  suffixes <- c("", "?lang=de", "#section", "?lang=de&token=a%2Fb&tag=one&tag=two#section")
  urls <- unlist(lapply(suffixes, function(suffix) {
    paste0("https://example.test/vocabulary", c("", "/", "/index.json", "/index.json/"), suffix)
  }), use.names = FALSE)
  expected <- rep(paste0("https://example.test/vocabulary", suffixes), each = 4L)
  expect_identical(canonical_vocabulary_url(urls), expected)
  expect_identical(canonical_vocabulary_url(c(NA_character_, "", " \t")), rep(NA_character_, 3L))
  expect_identical(canonical_vocabulary_url(character()), character())
  escaped <- "https://example.test/a%2Fb/index.json?redirect=%2Findex.json%2F#part/index.json"
  expect_identical(canonical_vocabulary_url(escaped),
                   "https://example.test/a%2Fb?redirect=%2Findex.json%2F#part/index.json")
  distinct <- c("http://example.test/vocabulary?lang=de", "https://example.test/vocabulary?lang=de",
                "https://example.test/another?lang=de", "https://example.test/vocabulary?lang=en")
  expect_identical(canonical_vocabulary_url(distinct), distinct)
  expect_error(canonical_vocabulary_url("not a URL"), class = "metadata_invalid")
  calls <- character()
  testthat::local_mocked_bindings(
    read_metadata_json = function(url, ...) {
      calls <<- c(calls, url)
      review_resource_document()
    }, .package = "eatPrepTBA"
  )
  invisible(lapply(urls, read_metadata_vocabulary))
  expect_identical(calls, rep(paste0("https://example.test/vocabulary/index.json", suffixes), each = 4L))
})
