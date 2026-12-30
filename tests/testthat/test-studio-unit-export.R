studio_export_listing <- function(keys, ws_id = 1L) {
  list(ws_id = ws_id, ws_label = paste("Workspace", ws_id),
       units = lapply(seq_along(keys), function(i) {
         list(unit_id = ws_id * 10L + i, unit_key = keys[[i]])
       }))
}

test_that("Studio XML IDs follow libxml2 including non-ASCII names and whitespace", {
  # Studio #2266, xml-name.utils.spec.ts
  valid <- c("A", "_ALT", "Aufgabe.1", "\u00dcbung1", "\u00dftra\u00dfe", "\u4e2d\u6587",
             "a\u00b7b", "a\u0308", " UNIT_09\t", "A")
  invalid <- c("", " ", "00ALT", "-ALT", ".ALT", "A B", "MA:01", "Ma/01", "Preis\u20ac",
               "A\u2122", "A\U0001f600", "UNIT\u00a0", "\u00a0UNIT", "UNIT\ufeff",
               "ABC (a)", "(27)", "A&B", NA_character_)
  expect_true(all(studio_xml_ids_valid(valid)))
  expect_false(any(studio_xml_ids_valid(invalid)))
})

test_that("both exports reject a failed listing before downloading any workspace", {
  ws <- fake_studio_workspace()
  ws@ws_id <- 1:2
  ws@ws_label <- c("First", "Second")
  downloads <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      if (!is.null(path)) downloads <<- downloads + 1L
      if ("2" %in% req$endpoint) stop("HTTP 403")
      list(list(id = 1, key = "U1", name = "Unit 1"))
    },
    resp_body_json = function(resp, ...) resp, .package = "httr2"
  )
  for (export in list(download_units, download_codebook)) {
    error <- tryCatch(export(ws, tempdir()), error = identity)
    expect_s3_class(error, "studio_units_unavailable")
    expect_match(conditionMessage(error), "workspace 2")
    expect_match(conditionMessage(error$parent), "403")
  }
  expect_equal(downloads, 0)
})

test_that("ZIP preflight covers all workspaces, exact keys and empty selections", {
  listing <- list(studio_export_listing("U1"), studio_export_listing("A:B", 2L))
  calls <- 0L
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(...) {
    calls <<- calls + 1L
    stop("unexpected download")
  }, .package = "httr2")
  ws <- fake_studio_workspace()
  for (keys in list(character(), "", NA_character_, 10, c("U1", "u1"))) {
    expect_error(download_units(ws, tempdir(), keys), "unit_keys")
  }
  expect_error(download_units(ws, tempdir()), "workspace 2.*21.*A:B")
  listing <- list(studio_export_listing(character()))
  expect_error(download_units(ws, tempdir()), "No units are available")
  expect_equal(calls, 0L)
})

test_that("migration diagnostics run once before filtering and XML checks apply only to ZIPs", {
  listing <- list(studio_export_listing(c("ABC (a)", "ABC (b)")))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(...) invisible(NULL), .package = "httr2")
  ws <- fake_studio_workspace()
  warnings <- list()
  record <- function(cnd) {
    warnings[[length(warnings) + 1L]] <<- cnd
    invokeRestart("muffleWarning")
  }
  withCallingHandlers({
    expect_error(download_units(ws, tempdir(), "ABC"), "Unknown.*ABC")
    expect_error(download_units(ws, tempdir(), "ABC (a)"), "workspace 1.*11.*ABC")
    download_codebook(ws, tempdir(), unit_keys = "ABC (a)")
  }, warning = record)
  expect_length(warnings, 3L)
})

test_that("Studio downloads are saved unchanged with or without requested logins", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  dest <- file.path(dir, "2.zip")
  listing <- list(studio_export_listing("A:B"), studio_export_listing(c("U1", "U2"), 2L))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")

  # An opaque binary response makes any attempt to open it as a ZIP fail.
  payload <- as.raw(c(0x50, 0x4b, 0x00, 0x01, 0xff))
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    expect_identical(dirname(path), dirname(dest))
    expect_false(file.exists(path))
    expect_equal(readLines(dest), "old")
    settings <- jsonlite::fromJSON(req$query$settings)
    expect_equal(settings$unitIdList, 21:22)
    expect_equal(c(settings$addTestTakersHot, settings$addTestTakersMonitor,
                   settings$addTestTakersReview), c(0, 0, count))
    writeBin(payload, path)
    httr2::response(status_code = 200L, headers = list("content-type" = "text/html"))
  }, .package = "httr2")

  ws <- fake_studio_workspace()
  for (count in 0:1) {
    writeLines("old", dest)
    expect_no_warning(result <- download_units(ws, dir, c("U2", "U1"),
                                                add_testtakers_review = count))
    expect_identical(result$status, "downloaded")
    expect_identical(result$path, dest)
    expect_identical(readBin(dest, "raw", n = 100L), payload)
    expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "2.zip")
  }
})

test_that("failed or partial transfers preserve existing files and report progress", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  dest <- file.path(dir, "2.zip")
  writeLines("old", dest)
  listing <- lapply(1:3, function(id) studio_export_listing(c("U1", "U2"), id))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    if ("1" %in% req$endpoint) {
      writeLines("first", path)
      return(httr2::response(status_code = 200L))
    }
    writeLines("partial", path)
    if (kind == "http") stop("HTTP 403")
    httr2::response(status_code = 206L)
  }, .package = "httr2")
  ws <- fake_studio_workspace()
  for (kind in c("http", "partial")) {
    err <- tryCatch(download_units(ws, dir, add_testtakers_hot = 1), error = identity)
    expect_s3_class(err, "eatPrepTBA_unit_download_error")
    expect_match(conditionMessage(err$parent), if (kind == "http") "403" else "206")
    expect_equal(err$results$status, c("downloaded", "failed", "pending"))
    expect_equal(readLines(file.path(dir, "1.zip")), "first")
    expect_equal(readLines(dest), "old")
    expect_equal(list.files(dir, all.files = TRUE, no.. = TRUE), c("1.zip", "2.zip"))
  }
})

test_that("a failed replacement restores the prior ZIP from its backup", {
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  staged <- file.path(folder, "new.zip")
  dest <- file.path(folder, "1.zip")
  writeLines("old", dest)
  writeLines("new", staged)
  fail_install <- function(from, to) {
    if (identical(from, staged)) return(FALSE)
    file.rename(from, to)
  }
  expect_error(studio_install_zip(staged, dest, rename = fail_install), "replace")
  expect_equal(readLines(dest), "old")
  expect_equal(list.files(folder, all.files = TRUE, no.. = TRUE), c("1.zip", "new.zip"))
})
