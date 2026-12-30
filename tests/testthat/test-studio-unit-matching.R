matching_responses <- function(keys) {
  tibble::tibble(
    group_id = "G1", login_name = "P1", login_code = "C1", booklet_id = "B1",
    unit_key = keys, unit_alias = keys,
    responses = '[{"id":"V1","status":"VALUE_CHANGED","value":"A"}]'
  )
}

matching_booklets <- function(keys, .env = parent.frame()) {
  testthat::local_mocked_bindings(
    get_testtakers = function(...) tibble::tibble(
      group_id = "G1", login_name = "P1", login_code = "C1", booklet_no = 1L,
      booklet_id = c("B1", "B2"), login_mode = c("run-hot-return", "run-review")
    ),
    get_booklets = function(...) tibble::tibble(
      booklet_id = c(rep("B1", length(keys)), "B2"),
      unit_key = c(keys, "PREVIEW"), unit_alias = unit_key, testlet_no = 1L,
      unit_booklet_no = seq_along(unit_key)
    ),
    .package = "eatPrepTBA", .env = .env
  )
}

test_that("only exact unit keys from the selected booklets contribute variables", {
  matching_booklets(c("ABC", "U1", "ABC", "abc", "U1", "EMPTY"))
  units <- minimal_units()[rep(1L, 4L), ]
  units$unit_key <- c("U1", "ABC (a)", "ABC (b)", "EMPTY")
  units$unit_codes[[4]] <- tibble::tibble()
  ws <- fake_testcenter_workspace()
  expect_no_warning(get_design(ws))
  warning <- expect_warning(design <- get_design(ws, units),
                            class = "eatPrepTBA_unmatched_unit_keys")
  expect_identical(warning$unit_keys, c("ABC", "abc"))
  expect_identical(warning$source, "booklets")
  expect_identical(design$unit_key, c("U1", "U1"))
  expect_identical(design$variable_id, c("V1", "V1"))
})

test_that("unmatched keys are reported once before coding and matched scores are unchanged", {
  matching_booklets(c("ABC", "U1"))
  units <- minimal_units()[rep(1L, 4L), ]
  units$unit_key <- c("U1", "ABC (a)", "ABC (b)", "NO_SCHEME")
  units$coding_scheme[4] <- NA_character_
  input <- matching_responses(c("ABC", "U1", "ABC", "abc", "NO_SCHEME", "NO_PAYLOAD"))
  input$responses[6] <- NA_character_
  for (prepare in c(FALSE, TRUE)) {
    expect_no_warning(control <- code_responses(input[2, ], units, prepare = prepare))
    warning <- expect_warning(coded <- code_responses(input, units, prepare = prepare),
                              class = "eatPrepTBA_unmatched_unit_keys")
    expect_identical(warning$source, "responses")
    expect_identical(warning$unit_keys, c("ABC", "abc"))
    expect_identical(coded, control)
    expect_identical(coded$unit_key, "U1")
    expect_warning(empty <- code_responses(input[1, ], units, prepare = prepare),
                   class = "eatPrepTBA_unmatched_unit_keys")
    expect_equal(nrow(empty), 0L)
  }

  expect_warning(design <- get_design(fake_testcenter_workspace(), units),
                 class = "eatPrepTBA_unmatched_unit_keys")
  completed <- complete_design(coded, units, design)
  expect_identical(completed$unit_key, "U1")
  expect_equal(completed$code_score, control$code_score)
  rows <- tibble::tibble(unit_key = c("ABC", "U1"), variable_id = "V1")
  expect_identical(add_item_id(rows, units)$item_id, c(NA_character_, "I1"))
})

test_that("only ambiguous matches to the selected Testcenter data block processing", {
  matching_booklets("U1")
  units <- minimal_units()[rep(1L, 3L), ]
  units$ws_id <- 1:3
  units$unit_key <- c("U1", "OTHER", "OTHER")
  ws <- fake_testcenter_workspace()
  responses <- matching_responses("U1")
  expect_no_warning(get_design(ws, units))
  expect_no_warning(code_responses(responses, units))

  units$unit_key[2] <- "U1"
  design_error <- expect_error(get_design(ws, units), class = "eatPrepTBA_ambiguous_unit_keys")
  coding_error <- expect_error(code_responses(responses, units), class = "eatPrepTBA_ambiguous_unit_keys")
  expect_identical(design_error$unit_keys, "U1")
  expect_identical(coding_error$unit_keys, "U1")
})

test_that("blank and missing identifiers cannot match an empty Studio key", {
  units <- tibble::tibble(unit_key = c("ABC (b)", " ", NA_character_))
  warning <- expect_warning(
    selected <- match_studio_units(units, c(" ", NA_character_, "ABC"), "responses"),
    class = "eatPrepTBA_unmatched_unit_keys"
  )
  expect_identical(warning$unit_keys, c(" ", NA_character_, "ABC"))
  expect_equal(nrow(selected), 0L)
})
