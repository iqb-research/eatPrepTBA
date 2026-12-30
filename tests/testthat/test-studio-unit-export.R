studio_export_listing <- function(keys, ws_id = 1L) {
  list(ws_id = ws_id, ws_label = paste("Workspace", ws_id),
       units = lapply(seq_along(keys), function(i) {
         list(unit_id = ws_id * 10L + i, unit_key = keys[[i]])
       }))
}

studio_zip_fixture <- function(path, keys, ids = keys, booklet = NULL) {
  skip_if_not(nzchar(Sys.which(Sys.getenv("R_ZIPCMD", "zip"))))
  folder <- tempfile()
  dir.create(folder)
  old <- setwd(folder)
  on.exit({ setwd(old); unlink(folder, recursive = TRUE) })
  for (i in seq_along(keys)) {
    writeLines(c("<Unit><Metadata>", sprintf("<Id>%s</Id>", ids[i]),
                 paste0("<Description>", strrep("x", 70000), "</Description></Metadata></Unit>")),
               paste0(keys[i], ".xml"), useBytes = TRUE)
  }
  if (!is.null(booklet)) {
    writeLines(c("<Booklet><Metadata><Id>booklet1</Id></Metadata><Units>",
                 sprintf('<Unit id="%s"/>', booklet), "</Units></Booklet>"), "booklet1.xml")
    writeLines("<Testtakers/>", "booklet1_testtaker.xml")
  }
  writeLines("<Resource/>", "auxiliary.xml")
  writeLines("{}", "player.voud")
  stopifnot(utils::zip(path, list.files(), flags = "-q") == 0L)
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

test_that("a regular download needs only unit files, even when a booklet label is set", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  keys <- c("U1", "U2")
  testthat::local_mocked_bindings(
    list_units = function(workspace) list(studio_export_listing(keys)),
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    settings <- jsonlite::fromJSON(req$query$settings)
    expect_equal(c(settings$addTestTakersHot, settings$addTestTakersMonitor,
                   settings$addTestTakersReview), c(0, 0, 0))
    studio_zip_fixture(path, keys, booklet = optional)
    httr2::response(status_code = 200L)
  }, .package = "httr2")
  # A booklet that Studio includes unasked must not affect a unit-only download.
  for (optional in list(NULL, "OTHER")) {
    expect_no_warning(result <- download_units(fake_studio_workspace(), dir,
                                               booklet_label = "Test"))
    expect_identical(result$status, "downloaded")
  }
})

test_that("verified ZIPs replace prior exports using the selected unit IDs", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  dest <- file.path(dir, "2.zip")
  writeLines("old", dest)
  listing <- list(studio_export_listing("A:B"), studio_export_listing(c("U1", "U2"), 2L))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    expect_equal(dirname(path), dirname(dest))
    expect_false(file.exists(path))
    expect_equal(jsonlite::fromJSON(req$query$settings)$unitIdList, 21:22)
    studio_zip_fixture(path, c("U2", "U1"), booklet = c("U1", "U2"))
    httr2::response(status_code = 200L, headers = list("content-type" = "text/html"))
  }, .package = "httr2")
  ws <- fake_studio_workspace(fake_studio_login(app_version = "24.0.0-beta.1"))
  result <- download_units(ws, dir, c("U2", "U1"), add_testtakers_hot = 1)
  expect_equal(result$status, "downloaded")
  expect_equal(list.files(dir, all.files = TRUE, no.. = TRUE), "2.zip")
  expect_true("U1.xml" %in% utils::unzip(dest, list = TRUE)$Name)
})

test_that("a different booklet order is preserved without any diagnostic", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  previous <- options(warn = 2)
  on.exit(options(previous), add = TRUE)
  keys <- c("U1", "U2")
  listing <- lapply(1:2, function(id) studio_export_listing(keys, id))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    order <- if ("1" %in% req$endpoint) rev(keys) else keys
    studio_zip_fixture(path, keys, booklet = order)
    httr2::response(status_code = 200L)
  }, .package = "httr2")

  for (version in c("24.0.0", "23.0.1", "24.0.0-beta.1", "25.0.0")) {
    ws <- fake_studio_workspace(fake_studio_login(app_version = version))
    dest <- file.path(dir, "1.zip")
    writeLines("old", dest)
    expect_no_message(
      result <- download_units(ws, dir, add_testtakers_hot = 1),
      message = "different order|booklet for workspace"
    )
    expect_identical(result$status, c("downloaded", "downloaded"))
    expect_true(all(file.exists(result$path)))
    doc <- xml2::read_xml(unz(dest, "booklet1.xml"), options = "NONET")
    ids <- xml2::xml_attr(xml2::xml_find_all(doc, "/Booklet/Units/Unit"), "id")
    expect_identical(ids, rev(keys))
  }
})

test_that("bad references in a Studio booklet warn after saving and allow the next download", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  keys <- c("U1", "U2")
  listing <- lapply(1:2, function(id) studio_export_listing(keys, id))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    ids <- if ("1" %in% req$endpoint) refs else keys
    studio_zip_fixture(path, keys, booklet = ids)
    httr2::response(status_code = 200L)
  }, .package = "httr2")
  ws <- fake_studio_workspace(fake_studio_login(app_version = "24.0.0"))
  for (refs in list("U1", c(keys, "U3"), c(keys, "U1"), c("U1", "U1", "U3", ""))) {
    notices <- list()
    result <- withCallingHandlers(
      download_units(ws, dir, add_testtakers_review = 1),
      eatPrepTBA_studio_booklet_problem = function(w) {
        expect_true(file.exists(w$path))
        notices[[length(notices) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(result$status, c("downloaded", "downloaded"))
    expect_length(notices, 1L)
    w <- notices[[1L]]
    expect_equal(w$ws_id, 1)
    expect_identical(w$missing, setdiff(keys, refs))
    expect_identical(w$unexpected, setdiff(refs, c(keys, "")))
    expect_identical(w$duplicates, unique(refs[duplicated(refs)]))
    expect_equal(w$unidentified, sum(refs == ""))
    expect_match(conditionMessage(w), "workspace 1")
    for (key in c(w$missing, w$unexpected, w$duplicates)) {
      expect_match(conditionMessage(w), key)
    }
    expect_true(all(paste0(keys, ".xml") %in% utils::unzip(result$path[1], list = TRUE)$Name))
    doc <- xml2::read_xml(unz(result$path[1], "booklet1.xml"), options = "NONET")
    expect_identical(xml2::xml_attr(xml2::xml_find_all(doc, "/Booklet/Units/Unit"), "id"), refs)
  }
})

test_that("UTF-8 member names remain readable in non-UTF-8 locales", {
  # A ZIP containing just \u00dcbung1.xml with the matching Unit/Metadata/Id.
  # A fixed fixture avoids the platform-dependent filename encoding of zip.exe.
  zip <- jsonlite::base64_dec(paste0(
    "UEsDBBQACAgIADuQnl0AAAAAAAAAAAAAAAALAAAAw5xidW5nMS54bWwBMgDN/zxVbml0PjxN",
    "ZXRhZGF0YT48SWQ+w5xidW5nMTwvSWQ+PC9NZXRhZGF0YT48L1VuaXQ+UEsHCCZbw203AAAA",
    "MgAAAFBLAQIAABQACAgIADuQnl0mW8NtNwAAADIAAAALAAAAAAAAAAAAAAAAAAAAAADDnGJ1",
    "bmcxLnhtbFBLBQYAAAAAAQABADkAAABwAAAAAAA="
  ))
  path <- tempfile(fileext = ".zip")
  on.exit(unlink(path))
  writeBin(zip, path)
  expect_no_error(studio_check_zip(path, "\u00dcbung1", booklet = FALSE))
})

test_that("failed or inconsistent downloads preserve existing files and report progress", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  dest <- file.path(dir, "2.zip")
  writeLines("old", dest)
  listing <- lapply(1:3, function(id) studio_export_listing(c("U1", "U2"), id))
  testthat::local_mocked_bindings(list_units = function(workspace) listing, .package = "eatPrepTBA")
  testthat::local_mocked_bindings(req_perform = function(req, path, ...) {
    keys <- c("U1", "U2")
    if ("1" %in% req$endpoint) {
      studio_zip_fixture(path, keys, booklet = keys)
    } else {
      switch(kind,
             http = { writeLines("failed", path); stop("HTTP 403") },
             broken = writeLines("invalid zip", path),
             missing = studio_zip_fixture(path, "U1", booklet = "U1"),
             changed = studio_zip_fixture(path, keys, ids = c("U1", "U3"), booklet = keys),
             extra = studio_zip_fixture(path, c(keys, "U3"), booklet = keys),
             incomplete = studio_zip_fixture(path, keys))
    }
    httr2::response(status_code = if (kind == "partial" && "2" %in% req$endpoint) 206L else 200L)
  }, .package = "httr2")
  ws <- fake_studio_workspace(fake_studio_login(app_version = "24.0.0"))
  for (kind in c("http", "partial", "broken", "missing", "changed", "extra", "incomplete")) {
    err <- tryCatch(download_units(ws, dir, add_testtakers_hot = 1),
                    error = identity)
    expect_s3_class(err, "eatPrepTBA_unit_download_error")
    if (kind == "partial") expect_match(conditionMessage(err$parent), "206")
    if (kind == "missing") expect_match(conditionMessage(err$parent), "U2.xml", fixed = TRUE)
    if (kind == "changed") expect_match(conditionMessage(err$parent), "U2")
    if (kind == "extra") expect_match(conditionMessage(err$parent), "U3.xml", fixed = TRUE)
    if (kind == "incomplete") expect_match(conditionMessage(err$parent), "testtakers XML")
    expect_equal(err$results$status, c("downloaded", "failed", "pending"))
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
