test_that("exact booklet spellings take precedence and keep the design order", {
  design <- tibble::tibble(
    login_code = "C1", booklet_id = c("TH01a", "TH01A", "other"),
    unit_key = "U1", variable_id = "V1", booklet_no = 1:3
  )
  responses <- design[2:1, c("login_code", "booklet_id", "unit_key", "variable_id")]
  responses$value <- c("upper", "lower")

  expect_no_message(out <- join_design_responses(design, responses))
  expect_identical(out$booklet_id, design$booklet_id)
  expect_identical(out$booklet_no, design$booklet_no)
  expect_identical(out$booklet_id_report, c("TH01a", "TH01A", NA_character_))
  expect_identical(out$value, c("lower", "upper", NA_character_))
  expect_identical(.row_names_info(out, type = 1L), -nrow(design))
})

test_that("fallback considers every shared key and reports multiple matches once", {
  # Each of the last six rows differs from the first in just one shared key.
  # An unscoped booklet lookup would see both XML spellings of the same ID.
  design <- tibble::tribble(
    ~group_id, ~login_name, ~login_code, ~unit_key, ~unit_alias, ~variable_id, ~booklet_id,
    "G1",      "L1",        "C1",        "U1",      "A1",        "V1",         "th01a",
    "G2",      "L1",        "C1",        "U1",      "A1",        "V1",         "Th01a",
    "G1",      "L2",        "C1",        "U1",      "A1",        "V1",         "Th01a",
    "G1",      "L1",        "C2",        "U1",      "A1",        "V1",         "Th01a",
    "G1",      "L1",        "C1",        "U2",      "A1",        "V1",         "Th01a",
    "G1",      "L1",        "C1",        "U1",      "A2",        "V1",         "Th01a",
    "G1",      "L1",        "C1",        "U1",      "A1",        "V2",         "Th01a"
  )
  responses <- dplyr::mutate(design, booklet_id = "TH01A", score = seq_len(nrow(design)))
  messages <- character()
  out <- withCallingHandlers(
    join_design_responses(design, responses[7:1, ]),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_length(messages, 1L)
  expect_match(messages, "TH01A", fixed = TRUE)
  expect_match(messages, "th01a", fixed = TRUE)
  expect_match(messages, "Th01a", fixed = TRUE)
  expect_identical(out$score, seq_len(nrow(design)))
  expect_identical(out$booklet_id, design$booklet_id)
  expect_identical(out$booklet_id_report, responses$booklet_id)
})

test_that("fallback preserves the state suffix and matches reports without aliases", {
  design <- tibble::tibble(
    login_code = "C1", unit_key = "U1", unit_alias = "alias", variable_id = "V1",
    booklet_id = c("th01a", "th01a#variant:A", "th01a"),
    state = factor(c("variant:x;variant:a", "variant:A", NA_character_))
  )
  responses <- tibble::tibble(
    login_code = "C1", unit_key = "U1", variable_id = "V1",
    booklet_id = "TH01A#variant:a", score = 1L
  )

  out <- suppressMessages(join_design_responses(design, responses))
  expect_identical(out$score, c(1L, NA_integer_, NA_integer_))
  expect_identical(out$booklet_id, design$booklet_id)
  expect_identical(out$unit_alias, design$unit_alias)
  expect_identical(out$booklet_id_report, c("TH01A#variant:a", NA_character_, NA_character_))
  design$unit_alias[1] <- NA_character_
  responses$unit_alias <- "U1"
  expect_identical(suppressMessages(join_design_responses(design, responses))$score, out$score)
})

test_that("ambiguous booklet spellings and duplicate responses abort", {
  design <- tibble::tibble(
    login_code = "C1", unit_key = "U1", variable_id = "V1", booklet_id = "Th01a"
  )
  two_spellings <- design[c(1L, 1L), ]
  two_spellings$booklet_id <- c("th01a", "TH01A")

  expect_error(join_design_responses(two_spellings, design), "(?i)ambiguous|multiple|more than one")
  expect_error(join_design_responses(design, two_spellings), "(?i)ambiguous|multiple|more than one")
  expect_error(join_design_responses(design, design[c(1L, 1L), ]), "(?i)duplicate|multiple|more than one")
})

test_that("a missing XML code matches the empty API code for the same login", {
  design <- read_testtakers(xml2::read_xml(
    "<Testtakers><Group id='G'><Login name='A' mode='run-hot-return'><Booklet>B</Booklet></Login>
       <Login name='B' mode='run-hot-return'><Booklet codes='C'>B</Booklet></Login></Group></Testtakers>"
  ))
  design <- dplyr::mutate(design, unit_key = "U", variable_id = "V")
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(...) list(list(
      groupname = "G", loginname = "A", code = "", bookletname = "B", unitname = "U",
      originalUnitId = "U", laststate = '[{"PLAYER":"RUNNING"}]',
      responses = list(list(id = "responses", content = '[{"id":"V","value":"x"}]', ts = 1))
    )),
    .package = "httr2"
  )
  report <- prepare_coded(get_responses(fake_testcenter_workspace(), groups = "G", diagnostics = "none"))
  joined <- join_design_responses(design, report)
  expect_identical(joined$value, c("x", NA_character_))
  expect_identical(joined$login_code, c(NA_character_, "C"))
  expect_identical(report$login_code, "")
})

test_that("restart logins require individual sessions in the design", {
  design <- tibble::tibble(group_id = "G", login_name = "L", login_code = "C1",
                           login_mode = "run-hot-restart", booklet_id = "B", unit_key = "U", variable_id = "V")
  report <- dplyr::mutate(design[c(1L, 1L), ], login_code = c("C1/abcd1234", "C1/efgh5678"), value = 1:2)
  expect_error(join_design_responses(design, report), "run-hot-restart.*session")
  sessions <- dplyr::select(report, -value)
  expect_identical(join_design_responses(sessions, report[2:1, ])$value, 1:2)
  expect_identical(join_design_responses(design, dplyr::mutate(report, group_id = "other"))$value, NA_integer_)

  report$login_code <- c("abcd1234", "efgh5678")
  design$login_code <- NA_character_
  expect_error(join_design_responses(design, report), "run-hot-restart.*session")
  expect_error(join_design_responses(dplyr::select(design, -login_code), report), "run-hot-restart.*session")
})

test_that("a variable-level key is required on both inputs", {
  design <- tibble::tibble(
    login_code = "C1", unit_key = "U1", variable_id = "V1", booklet_id = "B1"
  )
  unit_level <- dplyr::select(design, -variable_id)

  expect_error(join_design_responses(unit_level, design), "variable_id")
  expect_error(join_design_responses(design, unit_level), "variable_id")
})

test_that("alias checks identify the unit before matching any coded variables", {
  design <- tibble::tibble(login_name = "L", booklet_id = c("THa", "THa", "Other"),
                           state = c("form:a", "form:a", NA_character_),
                           unit_key = c("U1", "U2", "U2"), unit_alias = c("U2", "U3", "U2"),
                           variable_id = c("V1", "V2", "V2"))
  report <- tibble::tibble(login_name = "L", booklet_id = "THA#form:a", unit_key = "U2",
                           unit_alias = "U2", unit_key_is_alias = TRUE, variable_id = "V2",
                           coding_from_not_reached = FALSE, value = 1L)
  expect_error(join_design_responses(design, report), "before calling")
  old <- dplyr::select(report, -unit_key_is_alias)
  expect_error(join_design_responses(design, old), "Re-import")
  expect_error(join_design_responses(design, dplyr::select(old, -unit_alias)), "Re-import")

  old$booklet_id <- "Other"
  expect_identical(join_design_responses(design, old)$value, c(NA_integer_, NA_integer_, 1L))
  raw <- dplyr::select(report, -coding_from_not_reached)
  raw$variable_id <- "V1"
  expect_identical(suppressMessages(join_design_responses(design, raw))$value,
                   c(1L, NA_integer_, NA_integer_))
  expect_error(join_design_responses(dplyr::select(design, -unit_alias), raw), "unit_alias")
  incomplete <- dplyr::mutate(design[1, ], unit_key = NA_character_)
  expect_identical(join_design_responses(incomplete, raw)$value, NA_integer_)
  design$unit_alias[2] <- "U2"
  expect_error(join_design_responses(design, raw), "Multiple reference rows")
})

test_that("XML state assignments match Testcenter's serialized report suffixes", {
  design <- tibble::tibble(
    login_name = "P1", unit_key = "U", variable_id = "V", booklet_id = "TH01a",
    state = c("v:a ", "v:a;", "v:a;x:b;v:c;", NA_character_)
  )
  responses <- tibble::tibble(
    login_name = "P1", unit_key = "U", variable_id = "V",
    booklet_id = c("TH01a", "TH01a#v:c;x:b;:", "TH01a#v:a;:", "TH01a#v:a"),
    value = 4:1
  )

  expect_no_message(out <- join_design_responses(design, responses))
  expect_identical(out$value, 1:4)
  expect_identical(out$state, design$state)
})
