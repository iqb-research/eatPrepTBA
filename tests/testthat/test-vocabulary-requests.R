test_that("vocabulary requests retry a transport error or a short service outage", {
  url <- "https://w3id.org/iqb/v51/im"
  concept_id <- paste0(url, "/8.01")
  available <- httr2::response_json(
    body = list(hasTopConcept = list(list(
      id = concept_id,
      notation = c("", " L 5 ", "alternative"),
      prefLabel = list(de = "Daten und Zufall")
    )))
  )
  failures <- list(
    simpleError("Connection reset"),
    httr2::response(status_code = 429L, headers = list("Retry-After" = "3")),
    httr2::response(status_code = 503L)
  )
  requested_urls <- character()
  waits <- numeric()

  testthat::local_mocked_bindings(
    req_perform1 = function(req, ...) {
      requested_urls <<- c(requested_urls, httr2::req_get_url(req))
      responses[[length(requested_urls)]]
    },
    sys_sleep = function(seconds, ...) {
      if (seconds > 0) waits <<- c(waits, seconds)
    },
    .package = "httr2"
  )

  for (failure in failures) {
    requested_urls <- character()
    waits <- numeric()
    responses <- list(failure, available)
    result <- read_vocabulary_notations(url)

    expect_identical(requested_urls, rep(paste0(url, "/index.json"), 2L))
    expect_identical(result$id, concept_id)
    expect_identical(result$notation, "L 5")
    expect_length(waits, 1L)
    if (inherits(failure, "httr2_response") && httr2::resp_status(failure) == 429L) {
      expect_equal(waits, 3)
    } else {
      expect_true(all(waits >= 1 & waits <= 2))
    }
  }
})

test_that("vocabulary requests abandon long backoffs and stop after two attempts", {
  url <- "https://w3id.org/iqb/v51/im"
  attempts <- 0L
  waits <- numeric()
  response <- httr2::response(status_code = 503L, headers = list("Retry-After" = "3600"))

  testthat::local_mocked_bindings(
    req_perform1 = function(...) {
      attempts <<- attempts + 1L
      response
    },
    sys_sleep = function(seconds, ...) {
      if (seconds > 0) waits <<- c(waits, seconds)
    },
    .package = "httr2"
  )

  expect_null(read_vocabulary_notations(url))
  expect_identical(attempts, 1L)
  expect_length(waits, 0L)

  attempts <- 0L
  response <- httr2::response(status_code = 503L, headers = list("Retry-After" = "1"))
  expect_null(read_vocabulary_notations(url))
  expect_identical(attempts, 2L)
  expect_equal(waits, 1)
})
