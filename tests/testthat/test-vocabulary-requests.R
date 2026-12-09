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
  response <- NULL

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

  expect_retry <- function(retry_after, expected_attempts, expected_waits, date = NULL) {
    attempts <<- 0L
    waits <<- numeric()
    headers <- list("Retry-After" = retry_after)
    headers$Date <- date
    response <<- httr2::new_response(
      method = "GET", url = url, status_code = 503L, headers = headers, body = raw()
    )

    expect_null(read_vocabulary_notations(url))
    expect_identical(attempts, expected_attempts)
    expect_equal(waits, expected_waits)
  }

  expect_retry("3600", 1L, numeric())
  expect_retry("1", 2L, 1)
  expect_retry("Wed, 01 Jan 2020 00:00:01 GMT", 2L, 1, date = "Wed, 01 Jan 2020 00:00:00 GMT")
  expect_retry("Wed, 01 Jan 2020 00:00:01 GMT", 2L, numeric())
  expect_retry("Fri, 01 Jan 2100 00:00:00 GMT", 1L, numeric())
})
