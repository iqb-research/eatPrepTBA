test_that("the Studio key report recognizes migration suffixes, including a single survivor", {
  marked <- c("ABC (a)", "abc (b)", "LONE (z)", "(a)", "(27)", "X (28)",
              "Y (99)", "ABC (202)", "1234567890123456 (b)", "A (c) (b)")
  ordinary <- c("ABC", "A(b)", "A (A)", "A (aa)", "A (a) note", "A (a) ",
                "A (26)", "A (1)", "A (027)", "A (a)\n", NA_character_, "")
  keys <- c(marked, ordinary)
  units <- tibble::tibble(ws_id = 1L, unit_id = seq_along(keys), unit_key = keys)
  attr(units, "metadata_snapshot") <- list(example = TRUE)
  before <- units
  report <- get_unit_key_report(units)

  expect_identical(report$unit_key, marked)
  expect_identical(report$key_stem, c("ABC", "abc", "LONE", "", "", "X", "Y",
                                     "ABC", "1234567890123456", "A (c)"))
  expect_identical(report$suffix, c("(a)", "(b)", "(z)", "(a)", "(27)", "(28)",
                                   "(99)", "(202)", "(b)", "(b)"))
  expect_null(attr(report, "metadata_snapshot"))
  expect_identical(before, units)
  expect_identical(get_unit_key_report(units[0, ]), report[0, ])
  expect_identical(get_unit_key_report(units[-seq_along(marked), ]), report[0, ])
  expect_error(get_unit_key_report(units["unit_key"]), "unit_id")
})

test_that("Studio reads warn once across workspaces without extra requests or return changes", {
  ws <- access_workspace(fake_studio_login(), c(1, 2))
  calls <- 0L
  suffix <- ""
  testthat::local_mocked_bindings(
    get_settings = function(workspace) tibble::tibble(
      ws_id = 1:2, ws_label = c("First", "Second"), wsg_id = 10L, wsg_label = "Group",
      states = list(tibble::tibble(state_id = 1L, state_label = "Open"))
    ),
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      req
    },
    resp_body_json = function(resp, ...) {
      id <- as.integer(resp$endpoint[2L])
      list(list(id = id, key = paste0("U", id, suffix), name = "Title",
                state = 1L, groupName = "Group", metadata = list()))
    },
    .package = "httr2"
  )

  expect_no_warning(old <- get_units(ws, metadata = FALSE))
  suffix <- " (b)"
  warnings <- list()
  updated <- withCallingHandlers(
    get_units(ws, units = old, metadata = FALSE),
    eatPrepTBA_possible_unit_renames = function(cnd) {
      warnings[[length(warnings) + 1L]] <<- cnd
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(calls, 4L)
  expect_length(warnings, 1)
  msg <- conditionMessage(warnings[[1]])
  expect_match(msg, "2 unit keys")
  expect_match(msg, "IQB Studio 24 (January 2027)", fixed = TRUE)
  expect_match(msg, "duplicate")
  expect_match(msg, "Testcenter")
  expect_identical(names(updated), names(old))
  expect_identical(updated$unit_key, c("U1 (b)", "U2 (b)"))
  report <- get_unit_key_report(updated)
  expect_identical(warnings[[1]]$report, report)
  expect_identical(report$ws_label, c("First", "Second"))
  expect_identical(report$unit_label, rep("Title", 2L))
  expect_identical(report$unit_id, 1:2)
})

test_that("export warnings are scoped to the selection and never map an old key", {
  x <- data.frame(ws_id = 1, unit_id = 1:3, unit_key = c("U1", "U2 (a)", "U2 (b)"))
  expect_no_warning(warn_studio_unit_keys(x, "U1"))
  expect_warning(warn_studio_unit_keys(x, "U2"), "2 unit keys",
                 class = "eatPrepTBA_possible_unit_renames")
  expect_warning(warn_studio_unit_keys(x, "U2 (b)"), "1 unit key ",
                 class = "eatPrepTBA_possible_unit_renames")
  expect_identical(x$unit_key, c("U1", "U2 (a)", "U2 (b)"))
})

test_that("a missing export key may have been shortened to accommodate the suffix", {
  units <- data.frame(
    ws_id = 1, unit_id = 1:4,
    unit_key = c("ABCDEFGHIJKLMNOP (a)", "ABCDEFGHIJKLMNO (27)",
                 "ABCDEFGHIJKLMNO (a)", "ABCDEFGHIJKLM (a)")
  )
  w <- rlang::catch_cnd(warn_studio_unit_keys(units, "abcdefghijklmnopqrst"), classes = "warning")
  expect_s3_class(w, "eatPrepTBA_possible_unit_renames")
  expect_identical(w$report$unit_id, 1:2)
  expect_no_warning(warn_studio_unit_keys(units, "ABCDEFGH"))
})
