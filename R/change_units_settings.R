#' Change module versions, groups or states for one or more Studio units
#'
#' @description
#' Use this function when you want to make the same change to one or more
#' units in a single IQB Studio workspace. For example, you can switch three
#' units to the same editor version, move them into an existing group, or
#' mark them as ready for review. You can also do all three in one call.
#'
#' **The function saves changes directly in Studio.** Only the settings you
#' supply are sent. For example, `editor = "3.2"` leaves the player, schemer,
#' group and state of each unit as they were. A table you downloaded earlier
#' still shows the old values. Call [get_units()] again to see what Studio saved.
#'
#' @param workspace A [WorkspaceStudio-class] object for **one** workspace.
#'   Use [login_studio()] to sign in and [access_workspace()] to select the
#'   workspace. Your account needs permission to edit the units.
#' @param unit_ids One or more positive whole numbers, for example `101` or
#'   `c(101, 102, 103)`. Use the `unit_id` column from [get_units()]. Each ID
#'   must occur only once. Use the ID even if you know the
#'   short name (`unit_key`) or the row number in the table.
#' @param player Version of the Aspect Player, which displays the unit to
#'   participants. Supply a quoted version such as `"2.10"`.
#' @param editor Version of the Aspect Editor, which authors use to edit the
#'   content and layout of the unit. For example, `editor = "3.2"`.
#' @param schemer Version of the IQB Schemer, which authors use to define how
#'   responses are coded. For example, `schemer = "2.5"`. Selecting a version
#'   does not run the coding rules on existing responses.
#' @param group_name The exact name of an existing unit group in this
#'   workspace. Use [list_groups()] to see the available names.
#'   `group_name = ""` removes the group assignment and keeps the unit in the
#'   workspace. Leaving out `group_name` keeps the current assignment.
#' @param state The workflow state to assign. Use [get_states()] to look up
#'   the `id` and `label` columns. For example, if the state labelled
#'   `"Ready for review"` has ID 2, both `state = "Ready for review"` and
#'   `state = 2` select it. With quotes, `state = "2"` looks for a label
#'   consisting of the digit 2. A label must identify exactly one state.
#'
#' @details
#' Supply at least one setting. Leaving an argument at `NULL` keeps its
#' current value. To assign different settings to different units, make a
#' separate call for each set of values.
#'
#' For `player`, `editor` and `schemer`, use quotes to preserve the version
#' number. R reads the number `2.10` as `2.1`. The string `"2.10"` keeps
#' both digits. If you enter `"2.10.4"`, the function sends `"2.10"` to
#' Studio. Choose a version available in your Studio installation.
#'
#' The function checks that IDs are positive whole numbers without duplicates,
#' checks version formats and looks up any group or state you specify.
#' If you supply a valid editor version and misspell the group name, it
#' stops before changing any unit. Studio checks access to each unit when
#' the function reaches it.
#'
#' @section What happens if a unit is being edited?:
#' The function visits units in the order you supply. On Studio versions
#' with edit locks, it asks for permission to edit each unit, saves the
#' settings and releases the lock it acquired. A lock already held by your
#' R session stays in place. Avoid editing the same unit concurrently
#' through the same R session.
#'
#' If someone is editing a unit, Studio can refuse the change (HTTP 423).
#' This can even happen when you are editing the unit in your own browser,
#' because the browser and R use separate sessions. Finish editing there
#' and release the unit before trying again.
#'
#' @section How to check a partially completed update:
#' Suppose you request units 101, 102 and 103 and another session holds
#' unit 102. Studio can save 101 and 103. The function then reports an error
#' because 102 was skipped. **The two successful changes stay in Studio.**
#' After the lock is released, you only need to retry 102.
#'
#' If the session expires, the Studio version changes, or the function
#' cannot determine whether a change or a lock release succeeded, it stops
#' before trying the remaining units. After a version mismatch (HTTP 521),
#' sign in again and recreate the workspace object.
#'
#' The example below shows how to print `e$results` when the function raises
#' an `eatPrepTBA_unit_settings_error`. Each row gives the workspace ID
#' (`ws_id`), unit ID (`unit_id`) and a `result`.
#'
#' * `saved` means Studio confirmed the change. Check `release` separately.
#' * `locked` means Studio refused the change because of an edit lock.
#' * `failed` means a request failed. Read `message` for the reason.
#' * `uncertain` means a request may have succeeded despite a missing or
#'   unexpected reply. Check the current values before repeating the change.
#' * `pending` means the function stopped before reaching this unit.
#'
#' For more detail, `step` identifies the operation and `status` gives its
#' HTTP status if available. After an uncertain save, `matches` tells you
#' whether a fresh read showed the requested values. `NA` means no comparison
#' was available. The `release` and `release_status` columns describe the
#' separate attempt to release the lock. If the change was saved but the
#' lock could not be released, check the session and use [logout_studio()]
#' when you have finished working with it.
#'
#' @return On complete success the function returns `unit_ids` invisibly.
#'   Assign the result to a variable to see which IDs were processed. An
#'   input error stops the call before any change. An error during the
#'   update can leave some units changed, as described above.
#'
#' @examples
#' \dontrun{
#' # Use a test workspace in which you are allowed to make changes.
#' # Replace 123 and the example unit IDs with your own IDs.
#' login <- login_studio(verbose = TRUE)
#' ws <- access_workspace(login, ws_id = 123)
#'
#' # First check which units you want to edit. These calls only read data.
#' before <- get_units(ws, metadata = FALSE)
#' before[, c("unit_id", "unit_key", "unit_label")]
#' list_groups(ws)
#' get_states(ws)
#'
#' # Example 1. Change only the editor for one unit.
#' saved_id <- change_units_settings(ws, unit_ids = 101, editor = "3.2")
#' saved_id
#'
#' # Example 2. Assign three units to the same group and state.
#' # Replace both labels with names from the lists above.
#' ids <- c(101, 102, 103)
#' tryCatch(
#'   change_units_settings(ws, unit_ids = ids,
#'                         group_name = "Pilot", state = "Ready for review"),
#'   eatPrepTBA_unit_settings_error = function(e) {
#'     print(e$results, width = Inf)
#'     stop(e)
#'   }
#' )
#'
#' # Read the saved values from Studio. If an error stopped the example,
#' # run these lines separately to check which changes took effect.
#' after <- get_units(ws, metadata = FALSE)
#' after[after$unit_id %in% ids, c("unit_id", "editor", "group_name", "state_id")]
#'
#' # End the session when you are done (Studio 21 or later).
#' logout_studio(login)
#' }
#'
#' @aliases
#' change_units_settings,WorkspaceStudio-method
#' @export
setGeneric("change_units_settings", function(workspace,
                                             unit_ids,
                                             player = NULL,
                                             editor = NULL,
                                             schemer = NULL,
                                             group_name = NULL,
                                             state = NULL) {
  cli_setting()

  standardGeneric("change_units_settings")
})


#' @describeIn change_units_settings Update selected Studio units
setMethod("change_units_settings",
          signature = signature(workspace = "WorkspaceStudio"),
          function(workspace,
                   unit_ids,
                   player = NULL,
                   editor = NULL,
                   schemer = NULL,
                   group_name = NULL,
                   state = NULL) {
            checkmate::assert_integerish(unit_ids, lower = 1, min.len = 1,
                                         unique = TRUE, any.missing = FALSE)
            body <- settings(workspace, unit_ids[[1]], player = player, editor = editor,
                             schemer = schemer, group_name = group_name, state = state)
            studio_change_settings(workspace, unit_ids, body)
            invisible(unit_ids)
          })
