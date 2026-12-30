#' Change unit settings
#'
#' @description
#' Updates the requested Studio settings of a single unit. For several units
#' use [change_units_settings()]. Validation and lock handling are shared.
#'
#' @details
#' From Studio Lite 21, changing a unit key to one already used in the workspace
#' (ignoring case) rejects the entire settings request with HTTP 409. In this case,
#' this function raises an error of class `eatPrepTBA_unit_key_conflict`; none of
#' the settings submitted in that request were changed. The error includes
#' `unit_id`, `unit_key`, and `ws_id` fields and the original HTTP error as its
#' `parent`. Studio validates the key, so an unchanged key remains editable even
#' if duplicate keys already exist in the workspace.
#'
#' @param workspace [WorkspaceStudio-class]. Workspace information necessary to retrieve unit information and resources from the API.
#' @param unit_id Integer. Unit ID to be changed.
#' @param unit_key Character. New unit key. Please note that this has to be between 3 and 20 characters, whereas only capital and small letters of a-z, digits of 0-9, and underscores _ are allowed.
#' @param unit_name Character. New unit name.
#' @param description Character. New unit description / notes.
#' @param player Character. New minor player version, format `"A.B"` (A = major version, B = minor version). E.g., 2.10 (major release 2, minor version 10). Patch version will be omitted (`"A.B.C"` becomes `"A.B"`, e.g., `"2.10.4"` becomes `"2.10"`).
#' @param editor Character. New minor editor version. Patch version will be omitted.
#' @param schemer Character. New minor schemer version. Patch version will be omitted.
#' @param group_name Character. New group name.
#' @param state Numeric or character. New state id (when numeric) or label (when character).
#'
#' @return The HTTP response to the successful change. See [change_units_settings()]
#'   for failure reporting.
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
