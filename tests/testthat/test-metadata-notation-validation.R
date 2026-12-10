notation_document <- function(notation) {
  list(hasTopConcept = list(list(id = "https://w3id.org/iqb/v51/im/known",
                                prefLabel = list(de = "Title"), notation = notation)))
}

test_that("notation scalars and flat arrays retain valid codes and numeric legacy forms", {
  cases <- list(
    list(value = NULL, expected = character()),
    list(value = list(), expected = character()),
    list(value = " \t ", expected = character()),
    list(value = "01", expected = "01"),
    list(value = 1, expected = "1"),
    list(value = list(1, "2"), expected = c("1", "2")),
    list(value = list(" 3.1.1 ", "IV", "L 5", "IV", ""), expected = c("3.1.1", "IV", "L 5"))
  )
  for (case in cases) {
    # Match the unsimplified JSON shape used by the resource reader.
    document <- jsonlite::fromJSON(jsonlite::toJSON(notation_document(case$value), auto_unbox = TRUE, null = "null"),
                                   simplifyVector = FALSE)
    expect_identical(parse_metadata_vocabulary(document)$notations[[1L]], case$expected)
  }
  document <- notation_document(NULL)
  document$hasTopConcept[[1L]]$notationInfo <- TRUE
  document$hasTopConcept[[1L]]$notation <- NULL
  expect_identical(parse_metadata_vocabulary(document)$notations[[1L]], character())
})

test_that("malformed notation shapes are rejected before coercion", {
  invalid <- list(TRUE, FALSE, list(value = TRUE), list(value = "1"),
                  list("1", TRUE), list(NULL), list(list("1")), NA_character_, Inf, NaN)
  for (value in invalid) {
    error <- tryCatch(parse_metadata_vocabulary(notation_document(value), resource = "synthetic-vocabulary"),
                      error = identity)
    expect_s3_class(error, "metadata_invalid")
    expect_identical(error$resource, "synthetic-vocabulary")
  }
})

test_that("invalid notations retain the complete snapshot and cannot enter exports or levels", {
  units <- export_fixture()
  previous <- attr(units, "metadata_snapshot")
  before <- serialize(previous, NULL)
  expected <- add_metadata(units)
  profile_url <- names(previous$profiles)[1L]
  vocabulary_url <- names(previous$vocabularies)[1L]
  profile <- list(entries = list(list(id = "topic", label = "Thema", type = "vocabulary",
                                    parameters = list(url = vocabulary_url))))
  notation <- list(value = TRUE)
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    body <- if (url == profile_url) profile else if (url == paste0(vocabulary_url, "/index.json")) {
      notation_document(notation)
    } else stop(paste("Unexpected synthetic request", url))
    httr2::response_json(body = body, url = url)
  })
  for (invalid in list(list(value = TRUE), TRUE, list("1", list("2")))) {
    notation <- invalid
    expect_warning(fallback <- load_metadata_snapshot(units, previous = previous, strict = TRUE),
                   class = "metadata_snapshot_stale")
    stale <- previous
    stale$stale <- TRUE
    expect_identical(fallback, stale)
    attr(units, "metadata_snapshot") <- fallback
    actual <- add_metadata(units)
    expect_identical(actual$unit_metadata, expected$unit_metadata)
    expect_identical(actual$item_metadata, expected$item_metadata)
    expect_identical(extract_metadata(actual)$unit_md_profile$metadata_levels,
                     extract_metadata(expected)$unit_md_profile$metadata_levels)
    expect_identical(extract_metadata(actual)$item_md_profile$metadata_levels,
                     extract_metadata(expected)$item_md_profile$metadata_levels)
    without_snapshot <- units
    attr(without_snapshot, "metadata_snapshot") <- NULL
    expect_error(add_metadata(without_snapshot), class = "metadata_snapshot_invalid")
  }
  expect_identical(serialize(previous, NULL), before)
})
