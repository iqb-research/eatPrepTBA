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

test_that("a variable-level key is required on both inputs", {
  design <- tibble::tibble(
    login_code = "C1", unit_key = "U1", variable_id = "V1", booklet_id = "B1"
  )
  unit_level <- dplyr::select(design, -variable_id)

  expect_error(join_design_responses(unit_level, design), "variable_id")
  expect_error(join_design_responses(design, unit_level), "variable_id")
})
