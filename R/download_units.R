#' Download Studio units with optional Testcenter logins
#'
#' @param workspace [WorkspaceStudio-class]. Workspace information necessary to download files via the API.
#' @param path An existing folder for the ZIP files. Each workspace gets its
#'   own file named `<workspace-id>.zip`, for example `123.zip`.
#' @param unit_keys Character. Exact, case-sensitive short names from [list_units()].
#'   Use `NULL` (default) for all units in the selected workspaces. This
#'   argument selects the units. Their order here does not set the order
#'   in a generated booklet.
#' @param add_players Logical. Should the respective Aspect Player(s) of the selected units be added? Defaults to `TRUE`.
#' @param add_testtakers_review Numeric. Number of Testcenter review logins (`run-review`). Defaults to `0`.
#' @param add_testtakers_monitor Numeric. Number of Testcenter monitor logins (`monitor-group`). Defaults to `0`.
#' @param add_testtakers_hot Numeric. Number of Testcenter testtaker logins (`run-hot-return`). Defaults to `0`.
#' @param password_less Logical. Should passwords be added to the logins? Defaults to `FALSE`.
#' @param booklet_label Character. Optional label for the generated booklet when Testcenter logins are added.
#'   Studio Lite 18.0 uses this top-level download setting for `Booklet/Metadata/Label`.
#' @param booklet_settings List. Settings for booklet parameters. Please refer to: https://pages.cms.hu-berlin.de/iqb/testcenter/pages/booklet-config.html
#'
#' @description
#' Download units from IQB Studio. By default, all three `add_testtakers_*`
#' arguments are zero. Studio exports the units and their resources without
#' creating a test booklet or logins.
#'
#' If you request at least one login, Studio also puts a simple booklet and
#' the login file in the ZIP. For example, `add_testtakers_review = 1` requests
#' one review login. The default files are `booklet1.xml` and
#' `booklet1_testtaker.xml`.
#'
#' @details
#' Before downloading any ZIP, all workspace lists must be available, all
#' requested keys must be present in at least one selected workspace and each
#' selected key must be a valid XML ID. [get_unit_key_report()] explains the
#' warning for keys that Studio may have renamed.
#'
#' **If you create your own booklets**, you can leave all login counts at
#' zero. [prepare_booklets_from_block_design()] and [generate_booklets()]
#' use your test design to determine the order of the units. Use the same
#' `unit_key` in your design as in Studio. The order of files in the ZIP and
#' the optional Studio booklet have no effect on these functions.
#'
#' **If you request logins**, the download must include both the booklet
#' and the login file. The function checks which units Studio listed in the
#' booklet. It accepts any order. If the booklet omits a unit, refers to an
#' extra unit, repeats a key or has an entry without an ID, the ZIP is saved
#' unchanged. You can use the unit files. Check the generated booklet before
#' using it in Testcenter.
#'
#' For example, if the ZIP contains both `U1.xml` and `U2.xml` but the booklet
#' lists only `U1`, a warning names `U2`. The warning has class
#' `eatPrepTBA_studio_booklet_problem` and includes `ws_id`, `path`, the keys
#' in `missing`, `unexpected` and `duplicates`, and the number of entries
#' without an ID in `unidentified`. Other workspaces can still be downloaded.
#'
#' If `U2.xml` itself is missing or contains the wrong unit ID, the download
#' fails. A failed download leaves the existing ZIP for that workspace intact.
#'
#' @return Invisibly, a tibble with `ws_id`, `path` and `status` for each ZIP.
#'   A download or verification failure stops the export. The error
#'   `eatPrepTBA_unit_download_error` includes the original error in `parent`
#'   and the table in `results` with statuses `downloaded`, `failed` or `pending`.
#'
#' @examples
#' \dontrun{
#' # Replace 123, U1 and U2 with your workspace ID and unit keys.
#' login <- login_studio(verbose = TRUE)
#' ws <- access_workspace(login, ws_id = 123)
#'
#' # Download the units for use with your own test design.
#' files <- download_units(ws, path = tempdir(), unit_keys = c("U1", "U2"))
#' files$path
#'
#' # For a review, request a Studio booklet and one login as well.
#' # Save this second ZIP in a separate folder to keep both downloads.
#' review_dir <- tempfile()
#' dir.create(review_dir)
#' review <- download_units(ws, path = review_dir, unit_keys = c("U1", "U2"),
#'                          add_testtakers_review = 1)
#' booklet <- xml2::read_xml(unz(review$path[1], "booklet1.xml"), options = "NONET")
#' read_booklet(booklet)$unit_key
#' }
#' @export
#'
#' @aliases
#' download_units,WorkspaceStudio-method
setGeneric("download_units", function(workspace,
                                      path,
                                      unit_keys = NULL,
                                      add_players = TRUE,
                                      add_testtakers_review = 0,
                                      add_testtakers_monitor = 0,
                                      add_testtakers_hot = 0,
                                      password_less = FALSE,
                                      booklet_label = NULL,
                                      booklet_settings = list()) {
  cli_setting()
  standardGeneric("download_units")
})

setMethod("download_units",
          signature = signature(workspace = "WorkspaceStudio"),
          function(workspace,
                   path,
                   unit_keys = NULL,
                   add_players = TRUE,
                   add_testtakers_review = 0,
                   add_testtakers_monitor = 0,
                   add_testtakers_hot = 0,
                   password_less = FALSE,
                   booklet_label = NULL,
                   booklet_settings = list()) {
            base_req <- workspace@login@base_req
            selected <- studio_export_selection(workspace, unit_keys, xml = TRUE)
            booklet <- add_testtakers_hot + add_testtakers_monitor + add_testtakers_review > 0
            results <- tibble::tibble(
              ws_id = purrr::map_int(selected, "ws_id"),
              path = file.path(path, paste0(ws_id, ".zip")),
              status = "pending"
            )
            for (i in seq_along(selected)) {
              ws <- selected[[i]]
              settings <- list(
                unitIdList = as.list(ws$units),
                addPlayers = add_players,
                addTestTakersReview = add_testtakers_review,
                addTestTakersMonitor = add_testtakers_monitor,
                addTestTakersHot = add_testtakers_hot,
                passwordLess = password_less,
                bookletSettings = booklet_settings
              )
              settings$bookletLabel <- booklet_label
              dest <- results$path[i]
              booklet_ids <- tryCatch({
                req <- base_req(
                  method = "GET", endpoint = c("workspaces", ws$ws_id),
                  query = list(download = TRUE, settings = jsonlite::toJSON(settings, auto_unbox = TRUE))
                )
                studio_download_zip(req, dest, ws$keys, booklet)
              }, error = function(cnd) {
                results$status[i] <- "failed"
                cli::cli_abort(
                  "Units of workspace {ws$ws_id} could not be downloaded to {.file {dest}}.",
                  class = "eatPrepTBA_unit_download_error", results = results, parent = cnd
                )
              })
              results$status[i] <- "downloaded"
              cli::cli_alert_success("Downloaded units of workspace {ws$ws_id} to {.file {dest}}.")
              if (booklet) warn_studio_booklet(booklet_ids, ws$keys, ws$ws_id, dest)
            }
            invisible(results)
          })
