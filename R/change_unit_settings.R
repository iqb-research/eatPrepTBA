#' Change the short name, title or settings of one Studio unit
#'
#' @description
#' Use this internal function to change one unit in IQB Studio. You can give
#' the unit a new short name, change the title or description, select the
#' player, editor or schemer version, move the unit to another group, or
#' change its workflow state. You can change several of these properties
#' in one call.
#'
#' **The function saves your changes directly in Studio.** For example,
#' specifying only `unit_name = "Fractions"` changes the title displayed in
#' Studio. The short name, description, module versions, group and state
#' remain as they were. To see the new title in R, call [get_units()] again.
#'
#' If you only need to change module versions, groups or states, you can use
#' the public function [change_units_settings()] for one unit or several.
#' Its `unit_ids` argument accepts a single ID as well.
#'
#' @inheritParams change_units_settings
#' @param unit_id The positive whole number that identifies the unit in
#'   Studio. Find it in the `unit_id` column of [get_units()]. Use this ID
#'   even if you want to change the unit's short name.
#' @param unit_key The new short name (German *Kurzname*), for example
#'   `"MA_123"`. Use 3 to 20 characters consisting of letters `A` to `Z`
#'   or `a` to `z`, digits or underscores. Spaces and parentheses are not
#'   accepted. Leave this argument out to keep the current short name.
#' @param unit_name The new title, for example `"Comparing fractions"`.
#'   You will find the title in the `unit_label` column of
#'   [get_units()]. A title can contain spaces.
#' @param description The new description or notes for the unit. This text
#'   replaces the previous description. Leave it out to keep existing notes.
#'
#' @details
#' Supply at least one setting. Leaving an argument at `NULL` keeps its
#' current value. For example, `group_name = NULL` leaves the group alone,
#' whereas `group_name = ""` removes the unit from its group.
#'
#' Use quotes for version numbers. In R, `2.10` is the same number as `2.1`,
#' whereas `"2.10"` preserves the intended version. For the player, editor
#' and schemer, only the first two parts of the version are sent to Studio.
#' For example, `player = "2.10.4"` requests `"2.10"`. Choose a version
#' available in your Studio installation.
#'
#' The function checks your input before saving. For example, an invalid
#' short name, a version supplied as a number, an unknown group or a state
#' label that matches several states stops the entire request. If you also
#' supplied a new title, the title stays unchanged.
#'
#' @section When to change the title or the short name:
#' Suppose the row from [get_units()] shows `unit_id = 101`,
#' `unit_key = "MA_123"` and `unit_label = "Fractions"`. To correct the
#' title, pass `unit_id = 101` and `unit_name = "Comparing fractions"`.
#' The short name in `unit_key` will still be `"MA_123"`.
#'
#' Changing `unit_key` affects how the unit is matched to Testcenter data.
#' Previously exported booklets and responses keep the old key. Before
#' renaming a unit, check which key was used in the assessment. If Studio
#' has added a suffix such as `(a)`, use [get_unit_key_report()] to inspect
#' the affected units before deciding which one should receive the old key.
#'
#' From Studio Lite 21, a new key that another unit already uses in the
#' workspace causes a conflict (HTTP 409). Changing only the letter case
#' of the other unit's key will still cause a conflict. Studio rejects all
#' settings sent with the conflicting key. Keeping the current key is possible
#' when editing other settings. The `eatPrepTBA_unit_key_conflict`
#' error contains `ws_id`, `unit_id`, the requested `unit_key` and the
#' original HTTP error in `parent`.
#'
#' @section What happens if a unit is being edited?:
#' On Studio versions with edit locks, the function locks the unit while
#' saving and then tries to release the lock, even if saving fails. A lock
#' that your R session already held stays in place. Avoid editing the same
#' unit concurrently through the same R session.
#'
#' If another session holds the unit, Studio refuses the change (HTTP 423).
#' Your own browser can hold such a lock, even when you use the same account
#' in R. Finish editing in that session and release the unit before retrying.
#'
#' @section How to check what happened after an error:
#' The second example catches an `eatPrepTBA_unit_settings_error` and prints
#' its one-row table, `e$results`. Read `result` and `release` separately.
#' For example, `result = "saved"`
#' and `release = "failed"` means Studio saved your change but the lock may
#' still be in place. Check the lock and use [logout_studio()] once you have
#' finished working with the session. Repeating the change will not resolve
#' a lock problem.
#'
#' If `result` is `"uncertain"`, check the values in Studio before trying
#' again. After an uncertain save, `matches` tells you whether a fresh read
#' showed the requested values. `NA` means no comparison was available.
#' The `step`, `status` and `message` columns help identify the cause.
#'
#' @return On success, the HTTP response from Studio for the change.
#'   To inspect the updated properties, retrieve the unit with [get_units()].
#'
#' @examples
#' \dontrun{
#' # Use a test workspace and a unit that you are allowed to edit.
#' # Replace 123 and 101 with your workspace ID and unit ID.
#' login <- login_studio(verbose = TRUE)
#' ws <- access_workspace(login, ws_id = 123)
#' before <- get_units(ws, metadata = FALSE)
#' before[, c("unit_id", "unit_key", "unit_label")]
#'
#' # Example 1. Change the title and notes. Keep the existing short name.
#' # The three colons give access to this internal package function.
#' eatPrepTBA:::change_unit_settings(
#'   ws, unit_id = 101,
#'   unit_name = "Comparing fractions",
#'   description = "Checked the diagrams for the pilot study."
#' )
#'
#' # Read the unit again to compare its short name and title.
#' after <- get_units(ws, metadata = FALSE)
#' after[after$unit_id == 101, c("unit_id", "unit_key", "unit_label")]
#'
#' # Example 2. Remove only the group assignment. The unit stays in Studio.
#' # If a request fails, show the result before reporting the error.
#' tryCatch(
#'   eatPrepTBA:::change_unit_settings(ws, unit_id = 101, group_name = ""),
#'   eatPrepTBA_unit_settings_error = function(e) {
#'     print(e$results, width = Inf)
#'     stop(e)
#'   }
#' )
#'
#' # End the session when you are done (Studio 21 or later).
#' logout_studio(login)
#' }
#'
#' @aliases
#' change_unit_settings,WorkspaceStudio-method
#'
#' @keywords internal
setGeneric("change_unit_settings", function(workspace,
                                            unit_id,
                                            unit_key = NULL,
                                            unit_name = NULL,
                                            description = NULL,
                                            player = NULL,
                                            editor = NULL,
                                            schemer = NULL,
                                            group_name = NULL,
                                            state = NULL) {
  cli_setting()

  standardGeneric("change_unit_settings")
})


#' @describeIn change_unit_settings Update one Studio unit
setMethod("change_unit_settings",
          signature = signature(workspace = "WorkspaceStudio"),
          function(workspace,
                   unit_id,
                   unit_key = NULL,
                   unit_name = NULL,
                   description = NULL,
                   player = NULL,
                   editor = NULL,
                   schemer = NULL,
                   group_name = NULL,
                   state = NULL) {
            body <- settings(workspace, unit_id, unit_key, unit_name, description,
                             player, editor, schemer, group_name, state)
            studio_change_settings(workspace, unit_id, body)
          })

settings <- function(workspace, unit_id, unit_key = NULL, unit_name = NULL,
                     description = NULL, player = NULL, editor = NULL,
                     schemer = NULL, group_name = NULL, state = NULL) {
  checkmate::assert_class(workspace, "WorkspaceStudio")
  checkmate::assert_integerish(workspace@ws_id, len = 1, lower = 1, any.missing = FALSE)
  checkmate::assert_integerish(unit_id, len = 1, lower = 1, any.missing = FALSE)
  checkmate::assert_string(unit_key, pattern = "^[a-zA-Z0-9_]{3,20}$", null.ok = TRUE)
  checkmate::assert_string(unit_name, null.ok = TRUE)
  checkmate::assert_string(description, null.ok = TRUE)
  checkmate::assert_string(group_name, null.ok = TRUE)
  if (!is.null(state) && !checkmate::test_string(state)) {
    checkmate::assert_integerish(state, lower = 0, len = 1, any.missing = FALSE)
  }

  module <- function(version, prefix) {
    if (is.null(version)) return(NULL)
    checkmate::assert_string(version, pattern = "^[0-9]+[.][0-9]+([.][0-9]+)?$",
                             .var.name = as.character(substitute(version)))
    minor <- sub("^([0-9]+[.][0-9]+)[.][0-9]+$", "\\1", version)
    glue::glue("{prefix}@{minor}")
  }
  body <- purrr::compact(list(
    id = unit_id, key = unit_key, name = unit_name, description = description,
    player = module(player, "iqb-player-aspect"),
    editor = module(editor, "iqb-editor-aspect"),
    schemer = module(schemer, "iqb-schemer"),
    groupName = group_name
  ))
  if (!is.null(group_name) && nzchar(group_name) && !group_name %in% list_groups(workspace)) {
    stop("Unknown group_name for this workspace: ", group_name, call. = FALSE)
  }
  if (!is.null(state)) {
    checkmate::assert_integerish(workspace@wsg_id, len = 1, lower = 1, any.missing = FALSE)
    states <- get_states(workspace)
    values <- if (is.character(state)) states$label else states$id
    match <- which(values == state)
    if (length(match) != 1L || is.na(states$id[match])) {
      stop("Unknown or ambiguous state for this workspace: ", state, call. = FALSE)
    }
    body$state <- states$id[match]
  }
  if (length(body) == 1L) stop("Supply at least one setting to change.", call. = FALSE)
  body
}
