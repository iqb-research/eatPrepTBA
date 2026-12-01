#' Download codebook
#'
#' @param workspace [WorkspaceStudio-class]. Workspace information necessary to download codebook via the API.
#' @param path Character. Path of the directory for the codebook files to be downloaded to. The default filename is determined by the id and the label of the IQB Studio workspace.
#' @param file_prefix Character (optional). Path prefix, e.g., a date to keep track of different versions of the codebook.
#' @param unit_keys Character. Exact, case-sensitive unit keys (short names)
#'   returned by [list_units()], not numeric IDs or labels. Use `NULL` (default)
#'   for all units. An empty vector or unknown keys raise an error before export.
#' @param format Character. Either `"docx"` (default) or `"json"`.
#' @param missings_profile Character (optional). Exact, case-sensitive label of
#'   a missing-value profile configured in Studio. With `NULL` (default), no
#'   profile is selected. An unknown label raises an error before downloading.
#' @param only_coded Logical. Should only variables with codes be shown?
#' @param general_instructions Logical. Should the general coding instructions be printed? Defaults to `TRUE`.
#' @param hide_item_var_relation Logocal. Should item-variable relations be printed? Defaults to `FALSE`.
#' @param derived Logical. Should the derived variables be printed? Defaults to `TRUE`.
#' @param manual Logical. Should only items with manual coding be printed? Defaults to `TRUE`.
#' @param closed Logical. Should items that could be automatically coded be printed? Defaults to `TRUE`.
#' @param show_score Logical. Should the score be printed? Defaults to `FALSE`.
#' @param code_label_to_upper Logical. Should the code labels be printed in capital letters? Defaults to `TRUE`.
#'
#' @description
#' This function downloads codebooks from the IQB Studio.
#'
#' @details
#' Unit keys are checked across all selected workspaces before exporting. If no
#' units are available, the function raises an error. A failed download stops
#' further exports and retains the original API error.
#'
#' Missing-value profiles are configured in Studio. Use the exact profile label
#' shown in Studio's codebook export dialog. A selected profile is checked
#' before export using the workspace's login. Studio Lite 23 and later use
#' `settings/missings-profiles`. Earlier versions use `admin/settings/missings-profiles`.
#' The downloaded JSON or DOCX file includes the selected profile's missing-value codes.
#' With `missings_profile = NULL`, no profile lookup is performed.
#'
#' @return NULL
#' @export
#'
#' @aliases
#' download_codebook,WorkspaceStudio-method
setGeneric("download_codebook", function(workspace,
                                         path,
                                         file_prefix = "",
                                         unit_keys = NULL,
                                         # Exportformat
                                         format = c("docx", "json"),
                                         # Missings-Profil
                                         missings_profile = NULL,
                                         # Nur Variablen mit Codes
                                         only_coded = FALSE,
                                         # Allgemeine Hinweise für jede Variable
                                         general_instructions = TRUE,
                                         # Item-Variable-Relation für jede Variable
                                         hide_item_var_relation = TRUE,
                                         # Abgeleitete Variablen
                                         derived = TRUE,
                                         # Manuell kodierte Variablen
                                         manual = TRUE,
                                         # Geschlossen kodierte Variablen
                                         closed = TRUE,
                                         # Bewertung anzeigen
                                         show_score = FALSE,
                                         # Code-Label in Großbuchstaben
                                         code_label_to_upper = TRUE) {
  cli_setting()

  standardGeneric("download_codebook")
})

#' @describeIn download_codebook Download codebooks for the selected Studio workspaces.
setMethod("download_codebook",
          signature = signature(workspace = "WorkspaceStudio"),
          function(workspace,
                   path,
                   file_prefix = "",
                   unit_keys = NULL,
                   format = c("docx", "json"),
                   missings_profile = NULL,
                   only_coded = FALSE,
                   general_instructions = TRUE,
                   hide_item_var_relation = TRUE,
                   derived = TRUE,
                   manual = TRUE,
                   closed = TRUE,
                   show_score = FALSE,
                   code_label_to_upper = TRUE) {
            format <- match.arg(format)
            checkmate::assert_character(unit_keys, null.ok = TRUE, any.missing = FALSE,
                                        min.len = 1, min.chars = 1)
            checkmate::assert_string(missings_profile, null.ok = TRUE, min.chars = 1)

            if (!is.null(missings_profile)) {
              check_studio_missings_profile(workspace@login, missings_profile)
            }

            base_req <- workspace@login@base_req
            ws_id <- workspace@ws_id
            ws_label <- workspace@ws_label

            # Prepare units (with or without filter)
            units <- list_units(workspace)

            if (!is.null(unit_keys)) {
              available_keys <- unlist(purrr::map(units, function(ws) {
                purrr::map_chr(ws$units, "unit_key")
              }), use.names = FALSE)
              unknown_keys <- setdiff(unit_keys, available_keys)
              if (length(unknown_keys)) {
                cli::cli_abort(c(
                  "Unknown {.arg unit_keys} in the selected Studio workspace(s): {.val {unknown_keys}}.",
                  "i" = "Use the exact unit keys (short names) returned by {.fn list_units}, including case; do not use unit IDs or labels."
                ))
              }
              units <-
                units %>%
                purrr::map(
                  function(ws) {
                    ws$units <-
                      ws$units %>%
                      purrr::keep(function(x) x$unit_key %in% unit_keys)

                    return(ws)
                  }
                )
            }

            unit_ids <-
              units %>%
              purrr::discard(function(ws) length(ws$units) == 0) %>%
              purrr::map(
                function(ws) {
                  ws$units <-
                    ws$units %>%
                    purrr::map_int("unit_id")

                  return(ws)
                }
              )

            if (!length(unit_ids)) {
              cli::cli_abort("No units are available for codebook export in the selected Studio workspace(s). Check {.fn list_units} and any preceding API error messages.")
            }

            # Normalize query params
            run_req <- function(ws) {
              query_params <-
                list(
                  format = format,
                  hasOnlyVarsWithCodes = only_coded,
                  generalInstructions = general_instructions,
                  hideItemVarRelation = hide_item_var_relation,
                  derived = derived,
                  onlyManual = manual,
                  closed = closed,
                  showScore = show_score,
                  codeLabelToUpper = code_label_to_upper,
                  id = ws$units
                ) %>%
                purrr::map(stringr::str_to_lower)

              # Studio matches profile labels exactly, including case.
              if (!is.null(missings_profile)) {
                query_params$missingsProfile <- missings_profile
              }

              final_path <- stringr::str_glue("{path}/{file_prefix}{ws$ws_label}.{format}")

              req <- function() {
                base_req(method = "GET",
                         endpoint = c(
                           "workspaces",
                           ws$ws_id,
                           "units",
                           "coding-book"
                         ),
                         query = query_params) %>%
                  httr2::req_perform(path = final_path)

                cli::cli_alert_success("Codebook of workspace {.ws-id {ws$ws_id}}: {.ws-label {ws$ws_label}} was successfully downloaded to {.file {final_path}}", wrap = TRUE)
              }

              return(req)
            }

            unit_ids %>%
              purrr::map(
                function(ws) {
                  final_path <- stringr::str_glue("{path}/{file_prefix}{ws$ws_label}.{format}")
                  tryCatch(
                    run_req(ws)(),
                    error = function(cnd) {
                      cli::cli_abort(
                        "Codebook of workspace {.ws-id {ws$ws_id}}: {.ws-label {ws$ws_label}} could not be downloaded to {.file {final_path}}.",
                        parent = cnd
                      )
                    }
                  )

                })
          })

# Validate against the same profile registry used by Studio's export dialog.
check_studio_missings_profile <- function(login, label) {
  # The new route already applies to the 23.0.0 prerelease.
  version <- numeric_version(sub("[-+].*$", "", login@app_version), strict = FALSE)
  endpoint <- c("settings", "missings-profiles")
  if (!isTRUE(version >= "23.0.0")) {
    endpoint <- c("admin", endpoint)
  }
  profiles <- login@base_req(method = "GET", endpoint = endpoint) %>%
    httr2::req_perform() %>%
    httr2::resp_body_json()

  labels <- vapply(profiles, function(profile) profile$label, character(1))
  if (!label %in% labels) {
    available <- if (length(labels)) paste(shQuote(labels), collapse = ", ") else "none"
    cli::cli_abort(
      "Unknown Studio missing-value profile {.val {label}}. Available profiles: {available}. Profile labels are case-sensitive."
    )
  }
  invisible(NULL)
}
