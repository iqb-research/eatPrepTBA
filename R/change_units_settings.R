#' Change settings of multiple units
#'
#' @description
#' Update module versions, groups or states in one Studio workspace. All
#' requested options are validated before the first change.
#'
#' @details
#' On Studio instances with edit locks, each unit is locked for the duration
#' of the change. Locks already held by the session are preserved. Avoid
#' concurrent writes to the same units from the same Studio session.
#' A lock held by another session prevents that unit from being changed.
#' Other units can still be updated. Session, version or unresolved lock
#' errors stop the batch. Completed changes remain in place.
#'
#' On request failure the error class `eatPrepTBA_unit_settings_error`
#' provides a `results` table with workspace and unit IDs, `step`, HTTP
#' `status`, `result`, `message`, and separate `release` and `release_status`
#' fields. Results are `saved`, `failed`, `locked`, `uncertain` or `pending`.
#' For an uncertain write, `matches` reports whether a fresh read matched
#' the requested values, or `NA` when verification was unavailable.
#' Check these units before retrying. If a lock could not be released,
#' close that session with [logout_studio()] once it is safe to do so.
#'
#' @param workspace [WorkspaceStudio-class]. Workspace information necessary to retrieve unit information and resources from the API.
#' @param unit_ids Distinct positive integer IDs in the workspace.
#' @param player,editor,schemer Character module versions, e.g. `"3.2"`.
#'   An optional patch component is discarded.
#' @param group_name Existing group name or an empty string to remove the group.
#' @param state Numeric state ID or an unambiguous state label.
#'
#' @return On complete success, `unit_ids` invisibly.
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
