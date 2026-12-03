test_that("read_logs reads one or multiple CSV files and normalizes unit aliases", {
  file1 <- tempfile(fileext = ".csv")
  file2 <- tempfile(fileext = ".csv")
  writeLines(
    c(
      "groupname;loginname;code;bookletname;unitname;originalUnitId;timestamp;logentry",
      "G1;L1;C1;B1;Alias1;U1;1000;PLAYER = RUNNING"
    ),
    file1
  )
  writeLines(
    c(
      "groupname;loginname;code;bookletname;unitname;originalUnitId;timestamp;logentry",
      "G2;L2;C2;B2;Alias2;;2000;PLAYER = LOADING"
    ),
    file2
  )

  out <- read_logs(c(file1, file2))

  expect_equal(out$file, c(file1, file2))
  expect_equal(out$unit_key, c("U1", "Alias2"))
  expect_equal(out$unit_alias, c("Alias1", "Alias2"))
  expect_equal(out$log_entry, c("PLAYER = RUNNING", "PLAYER = LOADING"))
})

test_that("reader functions validate file paths", {
  missing_file <- file.path(tempdir(), "does-not-exist.csv")

  expect_error(read_logs(missing_file), "do not exist")
  expect_error(read_responses(missing_file), "do not exist")
  expect_error(read_system_checks(missing_file), "do not exist")
})

test_that("read_responses expands response and last-state JSON columns", {
  file <- tempfile(fileext = ".csv")
  responses <- jsonlite::toJSON(
    list(list(id = "elementCodes", content = "[{\"id\":\"V1\",\"value\":\"A\"}]", ts = 10)),
    auto_unbox = TRUE
  )
  laststate <- jsonlite::toJSON(
    list(list(PLAYER = "RUNNING", RESPONSE_PROGRESS = "complete", PRESENTATION_PROGRESS = "some")),
    auto_unbox = TRUE
  )

  writeLines(
    c(
      "groupname;loginname;code;bookletname;unitname;responses;laststate",
      paste("G1", "L1", "C1", "B1", "U1", responses, laststate, sep = ";")
    ),
    file
  )

  out <- read_responses(file)

  expect_equal(out$group_id, "G1")
  expect_equal(out$unit_key, "U1")
  expect_equal(out$responses, "[{\"id\":\"V1\",\"value\":\"A\"}]")
  expect_equal(out$player, "RUNNING")
  expect_equal(out$response_progress, "complete")
})

test_that("CSV and API runtime unit names are matched as aliases when the original ID is absent", {
  design <- tibble::tibble(login_name = "L", booklet_id = "B", variable_id = "V1",
                           unit_key = c("U1", "U2"), unit_alias = c("U2", "U3"))
  slots <- list(list(id = "elementCodes", content = '[{"id":"V1","value":"A","status":"VALUE_CHANGED"}]', ts = 1))
  row <- list(groupname = "G", loginname = "L", code = "C", bookletname = "B",
              unitname = "U2", responses = slots, laststate = '[{"PLAYER":"RUNNING"}]')
  file <- tempfile(fileext = ".csv")
  csv <- row
  csv$responses <- as.character(jsonlite::toJSON(slots, auto_unbox = TRUE))
  readr::write_delim(tibble::as_tibble(csv), file, delim = ";")
  raw <- read_responses(file, diagnostics = "none")
  old <- prepare_responses(raw)

  current <- row
  current$originalUnitId <- "U2"
  current$unitname <- "U3"
  row$originalUnitId <- ""
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) list(row, current),
    .package = "httr2"
  )
  mixed <- prepare_responses(get_responses(fake_testcenter_workspace(), groups = "G",
                                           diagnostics = "none"))
  expect_identical(join_design_responses(design, old)$booklet_id_report, c("B", NA_character_))
  expect_identical(join_design_responses(design, mixed)$booklet_id_report, c("B", "B"))
  duplicate_alias <- dplyr::mutate(design, unit_alias = "U2")
  expect_error(join_design_responses(duplicate_alias, old), "Multiple reference rows")
  saved <- dplyr::select(old, -unit_alias, -unit_key_is_alias)
  expect_error(join_design_responses(design, saved), "Re-import")
  expect_error(code_responses(raw, minimal_units(), prepare = TRUE), "design")

  # The other unit's original ID equals the runtime name in the legacy CSV.
  # Only the assigned unit's scheme and manual code may supply its score.
  units <- minimal_units()
  units$coding_scheme <- autocoder_contract_scheme(list(autocoder_contract_variable("v1")))
  other <- dplyr::mutate(units, unit_key = "U2", unit_id = 20L,
                         coding_scheme = autocoder_contract_scheme(list(autocoder_contract_variable("v2"))))
  other$unit_codes[[1]]$variable_id <- other$unit_variables[[1]]$variable_id <- "V2"
  other$items_list[[1]]$variable_id <- "V2"
  units <- dplyr::bind_rows(units, other)
  design <- dplyr::mutate(design, variable_id = c("V1", "V2"), group_id = "G",
                          login_code = "C", booklet_no = 1L, testlet_no = 1L, unit_booklet_no = 1:2)
  manual <- dplyr::mutate(dplyr::select(raw, group_id, login_name, login_code, booklet_id),
                          unit_key = "U1", variable_id = "V1", code_id = 1L)
  local_codes <- code_responses(raw, units, prepare = TRUE, codes_manual = manual, design = design)
  expect_identical(local_codes$unit_key, "U1")
  out <- complete_design(local_codes, units, design)
  expect_equal(out$code_id, c(1, -96))
  expect_equal(out$code_score, c(1, NA_real_))
  manual$unit_key <- manual$unit_alias <- "U2"
  manual$unit_key_is_alias <- TRUE
  expect_equal(code_responses(raw, units, prepare = TRUE, codes_manual = manual, design = design)$code_score, 1)

  # Previously saved local results can already contain output from the wrong scheme.
  saved_raw <- dplyr::select(raw, -unit_key_is_alias)
  wrong <- code_responses(saved_raw, other, prepare = TRUE)
  expect_identical(wrong$variable_id, "V2")
  expect_error(complete_design(wrong, units, design), "(?i)alias|original unit|re-import")
  mixed_cache <- dplyr::mutate(saved_raw, unit_key_is_alias = NA)
  expect_error(complete_design(code_responses(mixed_cache, other, prepare = TRUE), units, design),
               "(?i)alias|original unit|re-import")

  raw$unit_key <- "U1"
  local_codes <- code_responses(raw, minimal_units(), prepare = TRUE)
  expect_identical(join_design_responses(design, local_codes)$booklet_id_report, c("B", NA_character_))
})

test_that("unresolved legacy aliases outside the coding design leave assigned scores intact", {
  answer <- '[{"id":"V1","value":-999,"status":"VALUE_CHANGED"}]'
  slot <- function(x) as.character(jsonlite::toJSON(list(list(id = "elementCodes", content = x, ts = 1)), auto_unbox = TRUE))
  csv <- tibble::tibble(groupname = "G", loginname = c("P", "P", "Preview"), code = "C",
                        bookletname = "THA#form:x", unitname = c("Task", "Intro", "Task"),
                        originalUnitId = c("U1", "", ""), responses = vapply(c(answer, "[ ]", answer), slot, character(1)),
                        laststate = '[{"PLAYER":"RUNNING"}]')
  file <- tempfile(fileext = ".csv")
  readr::write_delim(csv, file, delim = ";")
  raw <- read_responses(file, diagnostics = "none")
  units <- minimal_units()
  units$coding_scheme <- autocoder_contract_scheme(list(autocoder_contract_variable("v1")))
  design <- tibble::tibble(group_id = "G", login_name = "P", login_code = "C", booklet_id = "THa", state = "form:x",
                           unit_key = "U1", unit_alias = "Task", variable_id = "V1",
                           booklet_no = 1L, testlet_no = 1L, unit_booklet_no = 1L)
  expect_warning(coded <- code_responses(raw, units, prepare = TRUE, design = design), "G/Preview/C - THA#form:x/Task")
  expect_identical(coded$login_name, "P")
  expect_equal(complete_design(coded, units, design)$code_score, 1)

  intro <- raw[raw$unit_alias == "Intro", ]
  unit_design <- dplyr::bind_rows(design, dplyr::mutate(design, unit_key = "Intro", unit_alias = "Intro"))
  unit_design$variable_id <- NULL
  expect_no_warning(coded <- code_responses(raw[raw$login_name == "P", ], units, prepare = TRUE, design = unit_design))
  expect_equal(coded$code_score, 1)
  expect_error(code_responses(dplyr::mutate(intro, responses = answer), units, design = design), "Intro")
  expect_error(code_responses(dplyr::mutate(intro, login_code = "C/session"), units, design = design), "Intro")
  expect_error(code_responses(dplyr::mutate(intro, booklet_id = "THA#form:y"), units, design = design), "Intro")
  expect_error(code_responses(dplyr::mutate(intro, login_name = "", responses = answer), units, design = design), "Intro")
  incomplete_person <- dplyr::mutate(design, group_id = "")
  expect_error(code_responses(dplyr::mutate(intro, responses = answer), units, design = incomplete_person), "Intro")

  # A matched empty response still goes through its coding scheme and manual override.
  empty_task <- dplyr::mutate(intro, unit_key = "Task", unit_alias = "Task")
  manual <- dplyr::mutate(dplyr::select(empty_task, group_id, login_name, login_code, booklet_id),
                          unit_key = "U1", variable_id = "V1", code_id = 1L)
  expect_equal(code_responses(empty_task, units, prepare = TRUE, codes_manual = manual, design = design)$code_score, 1)
})

test_that("read_system_checks unnests JSON response content from semicolon CSV", {
  file <- tempfile(fileext = ".csv")
  response_content <- jsonlite::toJSON(
    list(list(id = "V1", value = "A", status = "VALUE_CHANGED")),
    auto_unbox = TRUE
  )
  responses <- jsonlite::toJSON(
    list(list(content = response_content)),
    auto_unbox = TRUE
  )
  writeLines(
    c(
      "Name;Responses",
      paste("check1", gsub("\"", "`", responses), sep = ";")
    ),
    file
  )

  out <- read_system_checks(file)

  expect_equal(out$Name, "check1")
  expect_equal(out$variable_id, "V1")
  expect_equal(out$value, "A")
  expect_equal(out$status, "VALUE_CHANGED")
})

test_that("read_system_checks keeps system check rows with missing responses", {
  file <- tempfile(fileext = ".csv")
  response_content <- jsonlite::toJSON(
    list(list(id = "download_speed", value = "20", status = "VALUE_CHANGED")),
    auto_unbox = TRUE
  )
  responses <- jsonlite::toJSON(
    list(list(content = response_content)),
    auto_unbox = TRUE
  )
  writeLines(
    c(
      "Name;groupname;downlink;rtt;Responses",
      paste("check1", "G1", "12.5", "50", gsub("\"", "`", responses), sep = ";"),
      "check2;;10;40;NA"
    ),
    file
  )

  out <- read_system_checks(file)
  summary <- summarise_system_checks(out)
  check2 <- summary[summary$Name == "check2", ]

  expect_equal(out$Name, c("check1", "check2"))
  expect_true(is.na(out$groupname[2]))
  expect_equal(out$variable_id[1], "download_speed")
  expect_true(is.na(out$variable_id[2]))
  expect_equal(check2$n_system_check_rows, 1L)
  expect_true(check2$has_network_metrics)
  expect_equal(check2$system_check_download_value, "10")
  expect_equal(check2$system_check_rtt_value, "40")
})

test_that("prepare_responses and prepare_coded unnest response JSON", {
  responses <- tibble::tibble(
    login_name = "L1",
    responses = jsonlite::toJSON(
      list(list(id = "V1", value = "A", status = "VALUE_CHANGED")),
      auto_unbox = TRUE
    )
  )
  coded <- tibble::tibble(
    login_name = "L1",
    coded = jsonlite::toJSON(
      list(list(id = "V1", value = list("A"), code = 1, score = 1, status = "CODING_COMPLETE")),
      auto_unbox = TRUE
    )
  )

  responses_out <- prepare_responses(responses)
  coded_out <- prepare_coded(coded)

  expect_equal(responses_out$variable_id, "V1")
  expect_equal(responses_out$variable_status, "VALUE_CHANGED")
  expect_equal(coded_out$variable_id, "V1")
  expect_equal(coded_out$code_id, 1)
  expect_equal(coded_out$value, "A")

  expect_error(prepare_responses(tibble::tibble(x = "[]")), "responses")
  expect_error(prepare_coded(tibble::tibble(x = "[]")), "coded")
})

test_that("stored multivalue responses keep their original records for the design join", {
  responses <- tibble::tibble(
    login_name = "L1", booklet_id = "B", unit_key = "U",
    coded = c('[{"id":"V1","value":["A","C"],"code":1},{"id":"V2","value":["B","D"]}]',
              '[{"id":"V3","value":false},{"id":"V4","value":null},{"id":"V5","value":[]}]',
              '[{"id":"V6","value":[42,null]},{"id":"V7","value":[42]}]')
  )
  design <- tibble::tibble(login_name = "L1", booklet_id = "B", unit_key = "U",
                           variable_id = paste0("V", 1:7))
  observed <- prepare_coded(responses, unnest_value = FALSE)
  out <- join_design_responses(design, observed)
  expect_identical(out$value, list(list("A", "C"), list("B", "D"), FALSE, NULL,
                                   list(), list(42L, NULL), list(42L)))
  expect_identical(out$booklet_id_report, rep("B", 7))
  expect_equal(out$code_id, c(1L, rep(NA_integer_, 6)))

  responses$coded <- '[{"id":"V1","value":["A","C"]}]'
  expect_identical(prepare_coded(responses[1, ])$value, c("A", "C"))
  expect_error(join_design_responses(design, prepare_coded(responses[1:2, ], unnest_value = FALSE)),
               "Multiple responses")
  responses$coded <- "[]"
  empty <- prepare_coded(responses, unnest_value = FALSE)
  expect_identical(empty$variable_id, character())
  expect_identical(empty$value, list())
})

test_that("prepare_logs parses selected log event types", {
  logs <- tibble::tibble(
    group_id = "G1",
    login_name = "L1",
    ts = c("1", "2", "3", "4"),
    log_entry = c(
      "CURRENT_PAGE_ID = 12",
      "PLAYER = RUNNING",
      "CONNECTION : \"LOST\"",
      "FOCUS : \"HAS_NOT\""
    )
  )

  out <- prepare_logs(logs, log_events = c("current_page_id", "player", "connection", "focus"))

  expect_equal(out$current_page_id[1], "12")
  expect_equal(out$player[2], "running")
  expect_equal(out$connection[3], "LOST")
  expect_equal(out$focus[4], "HAS_NOT")

  expect_error(prepare_logs(tibble::tibble(x = "PLAYER = RUNNING")), "log_entry")
})

test_that("unnest helpers handle legacy response shapes and duplicated last states", {
  old_response <- list(list(id = "lastSeenPageIndex", content = "2"))
  latest_response <- list(
    list(id = "V1", content = "old", ts = 1),
    list(id = "V1", content = "new", ts = 2)
  )
  laststate <- c(
    jsonlite::toJSON(list(list(PLAYER = "LOADING", RESPONSE_PROGRESS = "none")), auto_unbox = TRUE),
    jsonlite::toJSON(list(list(PLAYER = "RUNNING", RESPONSE_PROGRESS = "complete")), auto_unbox = TRUE)
  )

  expect_equal(eatPrepTBA:::unnest_responses(old_response)$id, "elementCodes")
  expect_equal(eatPrepTBA:::unnest_responses(latest_response)$content, "new")
  expect_equal(eatPrepTBA:::unnest_laststate(laststate)$PLAYER, "RUNNING")
  expect_equal(eatPrepTBA:::update_laststate("RESPONSE_PROGRESS", c("none", "complete")), "complete")
})

test_that("CSV and API keep the latest response and other slots across a missing original ID", {
  first <- '[{"id":"V1","value":"A","status":"VALUE_CHANGED"}]'
  latest <- '[{"id":"V1","value":"B","status":"VALUE_CHANGED"}]'
  early <- list(groupname = "G", loginname = "L", code = "C", bookletname = "B",
                unitname = "Alias", originalUnitId = "U1", laststate = '[{"PLAYER":"RUNNING"}]',
                responses = list(list(id = "elementCodes", content = first, ts = 1),
                                 list(id = "stateVariableCodes", content = "[]", ts = 1)))
  late <- early
  late$originalUnitId <- ""
  late$responses <- list(list(id = "elementCodes", content = latest, ts = 2))
  history <- list(late, early)
  file <- tempfile(fileext = ".csv")
  csv <- dplyr::bind_rows(lapply(history, function(row) {
    row$responses <- as.character(jsonlite::toJSON(row$responses, auto_unbox = TRUE))
    tibble::as_tibble_row(row)
  }))
  readr::write_delim(csv, file, delim = ";")
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(...) history,
    .package = "httr2"
  )

  api <- get_responses(fake_testcenter_workspace(), groups = "G", diagnostics = "none")
  design <- tibble::tibble(group_id = "G", login_name = "L", login_code = "C", booklet_id = "B",
                           unit_key = "U1", unit_alias = "Alias", variable_id = "V1",
                           booklet_no = 1L, testlet_no = 1L, unit_booklet_no = 1L)
  for (out in list(api, read_responses(file, diagnostics = "none"))) {
    expect_identical(out$unit_key, "U1")
    expect_identical(out$responses, latest)
    expect_identical(out$state_variables, "[]")
    units <- minimal_units()
    result <- complete_design(code_responses(out, units, prepare = TRUE), units, design)
    expect_identical(result$value, "B")
  }
  expect_equal(nrow(get_responses(fake_testcenter_workspace(), groups = "G",
                                  diagnostics = "none", units_filter_off = "U1")), 0L)
  conflict <- early
  conflict$originalUnitId <- "U2"
  history <- c(history, list(conflict))
  expect_equal(nrow(get_responses(fake_testcenter_workspace(), groups = "G",
                                  diagnostics = "none", units_filter_off = "Alias")), 0L)
})

test_that("a missing original ID uses only a unique observation in the same response history", {
  input <- tibble::tibble(file = c("a", "a", "b", "a"), loginname = c("L", "L", "L", "other"),
                          unitname = "unit", originalUnitId = c("unit", "", "", ""))
  resolved <- response_unit_keys(input)
  expect_identical(resolved$unit_key_is_alias, c(FALSE, FALSE, TRUE, TRUE))
  conflict <- dplyr::mutate(input[1, ], originalUnitId = "otherUnit")
  expect_error(response_unit_keys(dplyr::bind_rows(input, conflict)), "Multiple original unit IDs.*unit")
})
