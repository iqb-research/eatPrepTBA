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
    expect_identical(result$notations, list(c("L 5", "alternative")))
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

test_that("add_metadata joins a concept with multiple parents only once", {
  url <- "https://w3id.org/iqb/v51/im"
  ids <- paste0(url, c("/a", "/shapes", "/other-shapes", "/b", "/c"))
  fields <- c(classification = "Thema", category = "Kategorie")
  entries <- Map(function(id, label) list(
    id = id, label = list(list(lang = "de", value = label)),
    type = "VOCABULARY", parameters = list(url = url, allowMultipleValues = FALSE)
  ), names(fields), unname(fields))
  definition <- list(groups = list(list(entries = unname(entries))))
  tree <- list(hasTopConcept = list(
    list(id = ids[1L], prefLabel = list(de = "A"), narrower = list(
      list(id = ids[2L]),
      list(id = ids[3L], prefLabel = list(de = "K Formen"))
    )),
    list(id = ids[4L], prefLabel = list(de = "B"), narrower = list(
      list(id = ids[2L], prefLabel = list(de = "K Formen"), notation = c("N", "K"))
    )),
    list(id = ids[5L], prefLabel = list(de = "C"), narrower = list(
      list(id = ids[2L], prefLabel = list(de = "Andere Formen"), notation = c("K", "X"))
    ))
  ))
  requests <- 0L
  testthat::local_mocked_bindings(read_json = function(...) definition, .package = "jsonlite")
  testthat::local_mocked_bindings(
    req_perform = function(...) {
      requests <<- requests + 1L
      httr2::response_json(body = tree)
    },
    .package = "httr2"
  )

  vocabulary <- prepare_profile_list(url)
  expect_identical(vocabulary$id, ids)
  expect_identical(vocabulary$notations[[2L]], c("N", "K", "X"))
  profile <- get_metadata_profile("profile")$data[[1L]]
  expect_identical(profile$value_id, ids)
  expect_identical(as.character(profile$value_label), c("A", "K Formen", "K Formen", "B", "C"))
  expect_identical(profile$value_notation[[2L]], "K")
  expect_identical(requests, 2L)

  selected <- tibble::tibble(
    profile_id = "profile", profile_name = "Thema", value_id = ids[2L],
    value_text = "K Formen", value_is_annotation = FALSE
  )
  units <- tibble::tibble(
    ws_id = 1L, unit_id = 1L, unit_profiles = list(selected),
    items_profiles = list(dplyr::mutate(selected, item_no = 1L)),
    items_list = list(tibble::tibble(item_no = 1L, item_id = "item-1"))
  )
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, unit_md_profile = "profile", item_md_profile = "profile"
  )
  out <- add_metadata(units)

  expect_identical(out$item_metadata[[1L]]$item_no, 1L)
  expect_identical(out$item_metadata[[1L]]$Thema, "K Formen")
  expect_identical(out$unit_metadata[[1L]]$Thema, "K Formen")
})
