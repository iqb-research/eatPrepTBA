#' List unit files
#'
#' @param workspace [Workspace-class]. Workspace information necessary to retrieve unit list from the API.
#'
#' @return For Studio, a list of workspaces with their units. For Testcenter,
#'   a character vector of unit file names without the XML extension.
#' @export
#'
#' @aliases
#' list_units,WorkspaceStudio-method,WorkspaceTestcenter-method
setGeneric("list_units", function(workspace) {
  standardGeneric("list_units")
})

#' @describeIn list_units List all units in a given IQB Studio workspace
#' @details
#' This function returns a list of all units in a given workspace. A failed
#' Studio request raises `studio_units_unavailable` so an incomplete list
#' cannot be mistaken for an empty workspace.
setMethod("list_units",
          signature = signature(workspace = "WorkspaceStudio"),
          function(workspace) {
            base_req <- workspace@login@base_req
            ws_id <- workspace@ws_id
            ws_label <- workspace@ws_label

            list(ws_id = ws_id, ws_label = ws_label) %>%
              purrr::list_transpose() %>%
              lapply(function(ws) {
                rows <- tryCatch({
                  base_req(method = "GET", endpoint = c("workspaces", ws$ws_id, "units")) %>%
                    httr2::req_perform() %>%
                    httr2::resp_body_json()
                }, error = function(cnd) {
                  rlang::abort(paste("Could not retrieve units for workspace", ws$ws_id),
                               class = "studio_units_unavailable", parent = cnd)
                })
                if (!is.list(rows) || !is.null(names(rows))) {
                  rlang::abort(paste("Invalid unit list for workspace", ws$ws_id),
                               class = "studio_units_unavailable")
                }
                ws_units <-
                  rows %>%
                  purrr::map(function(unit) {
                    list(
                      unit_id = unit[["id"]],
                      unit_key = unit[["key"]],
                      unit_label = unit[["name"]]
                    )
                  })

                c(
                  ws,
                  list(units = ws_units)
                )
              })
          })

#' @describeIn list_units List all units in a given IQB Testcenter workspace
#' @details
#' This function serves as a wrapper for [list_files()].
setMethod("list_units",
          signature = signature(workspace = "WorkspaceTestcenter"),
          function(workspace) {
            ws_units <- list_files(workspace, type = "Unit")

            ws_units %>%
              dplyr::filter(stringr::str_detect(name, "\\.xml")) %>%
              dplyr::pull("name") %>%
              stringr::str_remove("\\.xml")
          })
