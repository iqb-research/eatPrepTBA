studio_lock_mock <- function(replies, version = "24.0.0", env = parent.frame()) {
  state <- new.env(parent = emptyenv())
  state$calls <- character()
  state$requests <- list()
  req <- eatPrepTBA:::generate_base_req("studio", "https://studio.example/", "token", version)
  state$ws <- fake_studio_workspace(fake_studio_login(req, version))
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      state$requests <- c(state$requests, list(req))
      path <- sub("^https://studio.example/api/(workspaces/1/units/)?", "", req$url)
      state$calls <- c(state$calls, paste(req$method, path))
      reply <- replies[[length(state$calls)]]
      if (is.function(reply)) return(reply())
      if (is.numeric(reply)) reply <- list(reply, "")
      response <- httr2::response(
        status_code = as.integer(reply[[1]]), url = req$url,
        headers = list("Content-Type" = "application/json"), body = charToRaw(reply[[2]])
      )
      httr2::resp_check_status(response)
      response
    }, .package = "httr2", .env = env
  )
  state
}

studio_lock_ok <- function(id = 10) {
  list(201, sprintf('{"unitId":%d,"ownSession":true}', id))
}

test_that("a batch preserves existing session locks and only releases new ones", {
  s <- studio_lock_mock(list(list(200, "[11]"), studio_lock_ok(), 200, 200, 200), "24.0.0-rc.2")
  result <- withVisible(change_units_settings(s$ws, 10:11, player = "2.3.4"))
  expect_false(result$visible)
  expect_identical(result$value, 10:11)
  expect_equal(s$calls, c("GET my-unit-locks", "POST 10/lock", "PATCH 10/properties",
                          "DELETE 10/lock", "PATCH 11/properties"))
  for (request in s$requests) {
    expect_equal(httr2::req_get_headers(request)[["app-version"]], "24.0.0-rc.2")
  }
  expect_equal(s$requests[[3]]$body$data$player, glue::glue("iqb-player-aspect@2.3"))
})

test_that("legacy releases write directly and a backported lock guard is detected once", {
  s <- studio_lock_mock(list(200, 200), "23.0.1")
  expect_equal(change_units_settings(s$ws, 10:11, editor = "3.2"), 10:11)
  expect_equal(s$calls, c("PATCH 10/properties", "PATCH 11/properties"))
  s <- studio_lock_mock(list(
    list(423, '{"custom":{"unitId":10}}'), list(200, "[11]"),
    studio_lock_ok(), 200, 200, 200
  ), "23.0.1")
  expect_equal(change_units_settings(s$ws, 10:11, editor = "3.2"), 10:11)
  expect_equal(s$calls, c("PATCH 10/properties", "GET my-unit-locks", "POST 10/lock",
                          "PATCH 10/properties", "DELETE 10/lock", "PATCH 11/properties"))
})

test_that("a 423 in the middle records two successes and never takes another session's lock", {
  s <- studio_lock_mock(list(list(200, "[]"), studio_lock_ok(), 200, 200,
                             list(423, '{"custom":{"unitId":11,"ownSession":false,"userId":99}}'),
                             studio_lock_ok(12), 200, 200))
  err <- tryCatch(change_units_settings(s$ws, 10:12, editor = "3.2"), error = identity)
  expect_s3_class(err, "eatPrepTBA_unit_settings_error")
  expect_match(conditionMessage(err), "11")
  expect_equal(err$results$unit_id, 10:12)
  expect_equal(err$results$result, c("saved", "locked", "saved"))
  expect_equal(err$results$status, c(200, 423, 200))
  expect_equal(err$results$step, c("patch", "lock", "patch"))
  expect_equal(err$results$release, c("released", "not_needed", "released"))
  expect_equal(grep("11/", s$calls, value = TRUE), "POST 11/lock")
})

test_that("unclear lock discovery never falls through to a PATCH", {
  for (reply in list(401, 403, 404, 521, 500, list(200, "{}"), list(200, "null"),
                     list(200, "[null]"), list(200, "[\"10\"]"), list(200, "1"))) {
    s <- studio_lock_mock(list(reply), "23.0.2-dev")
    err <- tryCatch(change_units_settings(s$ws, 10:11, editor = "3.2"), error = identity)
    expect_s3_class(err, "eatPrepTBA_unit_settings_error")
    expect_equal(s$calls, "GET my-unit-locks")
    expect_equal(err$results$step[1], "locks")
    expect_equal(err$results$result[2], "pending")
    if (identical(reply, 521)) expect_match(conditionMessage(err), "log in again")
  }
})

test_that("lost PATCH responses are checked without repeating the change", {
  s <- studio_lock_mock(list(list(200, "[]"), studio_lock_ok(), function() stop("timed out"),
                             list(200, "[10]"), list(200, '{"id":10,"editor":"iqb-editor-aspect@3.2"}'), 200))
  err <- tryCatch(change_units_settings(s$ws, 10:11, editor = "3.2"), error = identity)
  expect_s3_class(err, "eatPrepTBA_unit_settings_error")
  expect_equal(err$results$result, c("uncertain", "pending"))
  expect_true(err$results$matches[1])
  expect_equal(err$results$release[1], "released")
  expect_equal(s$calls, c("GET my-unit-locks", "POST 10/lock", "PATCH 10/properties",
                          "GET my-unit-locks", "GET 10/properties", "DELETE 10/lock"))
})

test_that("a release failure keeps the original error and names pending units", {
  s <- studio_lock_mock(list(list(200, "[]"), studio_lock_ok(), 521, 401))
  err <- tryCatch(change_units_settings(s$ws, 10:11, editor = "3.2"), error = identity)
  expect_s3_class(err, "eatPrepTBA_unit_settings_error")
  expect_s3_class(err$parent, "httr2_http_521")
  expect_equal(err$results$status[1], 521)
  expect_equal(err$results$release_status[1], 401)
  expect_equal(err$results$result, c("failed", "pending"))
  expect_equal(err$results$release[1], "failed")
  expect_match(conditionMessage(err), "log in again")
  expect_match(conditionMessage(err), "11")
  expect_equal(tail(s$calls, 1), "DELETE 10/lock")
})

test_that("a local interruption still releases the acquired lock", {
  interrupt <- function() signalCondition(structure(list(message = "stop"), class = c("interrupt", "condition")))
  s <- studio_lock_mock(list(list(200, "[]"), studio_lock_ok(), interrupt, 200))
  result <- tryCatch(change_units_settings(s$ws, 10:11, editor = "3.2"), interrupt = identity)
  expect_s3_class(result, "interrupt")
  expect_equal(s$calls, c("GET my-unit-locks", "POST 10/lock", "PATCH 10/properties", "DELETE 10/lock"))
})

test_that("a lock request with a lost or invalid grant never leads to a write", {
  for (reply in list(function() stop("timed out"), 503, list(201, '{"unitId":20,"ownSession":true}'))) {
    s <- studio_lock_mock(list(list(200, "[]"), reply, list(200, "[10]"), 200))
    err <- tryCatch(change_units_settings(s$ws, 10:11, editor = "3.2"), error = identity)
    expect_s3_class(err, "eatPrepTBA_unit_settings_error")
    expect_equal(err$results$result, c("uncertain", "pending"))
    expect_equal(err$results$release[1], "released")
    expect_equal(s$calls, c("GET my-unit-locks", "POST 10/lock", "GET my-unit-locks", "DELETE 10/lock"))
  }
})

test_that("an uncertain release after a confirmed write checks ownership and stops the batch", {
  s <- studio_lock_mock(list(list(200, "[]"), studio_lock_ok(), 200,
                             function() stop("timed out"), list(200, "[10]")))
  err <- tryCatch(change_units_settings(s$ws, 10:11, editor = "3.2"), error = identity)
  expect_s3_class(err, "eatPrepTBA_unit_settings_error")
  expect_match(conditionMessage(err), "Settings were saved")
  expect_match(conditionMessage(err), "logout_studio")
  expect_equal(err$results$result, c("saved", "pending"))
  expect_equal(err$results$release[1], "failed")
  expect_equal(s$calls, c("GET my-unit-locks", "POST 10/lock", "PATCH 10/properties",
                          "DELETE 10/lock", "GET my-unit-locks"))
})

test_that("key conflicts are specific to the PATCH even if cleanup also fails", {
  s <- studio_lock_mock(list(list(200, "[]"), studio_lock_ok(), 409, 403))
  err <- tryCatch(eatPrepTBA:::change_unit_settings(s$ws, 10, unit_key = "KEY"), error = identity)
  expect_s3_class(err, "eatPrepTBA_unit_key_conflict")
  expect_s3_class(err$parent, "httr2_http_409")
  expect_equal(err$results$release_status, 403L)
  expect_equal(err$results$step, "patch")
  s <- studio_lock_mock(list(list(200, "[]"), 409))
  err <- tryCatch(eatPrepTBA:::change_unit_settings(s$ws, 10, unit_key = "KEY"), error = identity)
  expect_s3_class(err, "eatPrepTBA_unit_settings_error")
  expect_false(inherits(err, "eatPrepTBA_unit_key_conflict"))
  expect_equal(err$results$step, "lock")
  expect_equal(s$calls, c("GET my-unit-locks", "POST 10/lock"))
})

test_that("foreign and lost locks cannot trigger a second PATCH", {
  for (version in c("23.0.1", "24.0.0")) {
    foreign <- list(423, '{"custom":{"unitId":10,"userId":99,"ownSession":false}}')
    replies <- if (version == "23.0.1") list(foreign) else list(list(200, "[10]"), foreign)
    s <- studio_lock_mock(replies, version)
    err <- tryCatch(change_units_settings(s$ws, 10, editor = "3.2"), error = identity)
    expect_equal(err$results$result, "locked")
    expect_equal(err$results$status, 423L)
    expect_equal(grep("10/", s$calls, value = TRUE), "PATCH 10/properties")
  }
})

test_that("invalid options fail before any writes", {
  s <- studio_lock_mock(list())
  for (ids in list(NA, numeric(), c(10, 10), 0, -1, 10.1, c(10, NA))) {
    expect_error(change_units_settings(s$ws, ids, editor = "3.2"))
  }
  expect_error(change_units_settings(s$ws, 10), "setting")
  expect_error(change_units_settings(s$ws, 10, player = "2.4", editor = "latest"), "editor")
  expect_error(change_units_settings(s$ws, 10, state = 1:2), "state")
  testthat::local_mocked_bindings(
    list_groups = function(workspace) "Group A",
    get_states = function(workspace) tibble::tibble(id = 1:2, label = c("A", "A")),
    .package = "eatPrepTBA"
  )
  expect_error(change_units_settings(s$ws, 10, player = "2.4", group_name = "B"), "group_name")
  expect_error(change_units_settings(s$ws, 10, player = "2.4", state = "A"), "state")
  s$ws@ws_id <- 1:2
  expect_error(change_units_settings(s$ws, 10, editor = "3.2"))
  expect_length(s$calls, 0)
})
