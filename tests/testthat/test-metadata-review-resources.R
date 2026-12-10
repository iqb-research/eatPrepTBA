review_resource_document <- function(labels = list(de = "Formen")) {
  list(hasTopConcept = list(list(id = "https://example.test/vocabulary/forms",
                                prefLabel = labels, notation = "1")))
}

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
