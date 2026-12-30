#' Find Studio unit keys that may have been renamed to resolve duplicates
#'
#' The IQB Studio 24 migration for duplicate unit keys adds a suffix to each
#' affected key within a workspace. Suffixes run from `(a)` through `(z)`,
#' then `(27)`, `(28)` and so on. A suffix can also occur in a manually
#' assigned name. A single match is reported even if other members of the
#' original group have already been renamed or removed.
#'
#' @param units A data frame from [get_units()] with `ws_id`, `unit_id` and
#'   `unit_key`. The report uses only the supplied rows and makes no requests.
#' @return A tibble with the workspace and unit IDs, their labels (where
#'   available), the current `unit_key`, the visible `key_stem` and `suffix`.
#'   Studio can truncate the stem when adding a suffix. Verify which unit was
#'   used in the original Testcenter booklet before matching responses.
#' @examples
#' units <- data.frame(ws_id = 1, unit_id = 1:3,
#'                     unit_key = c("ABC (a)", "abc (b)", "DEF"))
#' get_unit_key_report(units)
#' @export
get_unit_key_report <- function(units) {
  assert_cols(units, c("ws_id", "unit_id", "unit_key"), "units")
  # Studio #2335 trims an empty key to the suffix alone.
  pattern <- "(^| )\\(([a-z]|2[7-9]|[3-9][0-9]|[1-9][0-9]{2,})\\)\\z"
  keys <- as.character(units[["unit_key"]])
  hit <- !is.na(keys) & grepl(pattern, keys, perl = TRUE)
  matched <- keys[hit]
  stem <- sub(pattern, "", matched, perl = TRUE)
  label <- function(name) {
    if (name %in% names(units)) as.character(units[[name]][hit]) else rep(NA_character_, sum(hit))
  }
  tibble::tibble(
    ws_id = units[["ws_id"]][hit],
    ws_label = label("ws_label"),
    unit_id = units[["unit_id"]][hit],
    unit_key = matched,
    unit_label = label("unit_label"),
    key_stem = stem,
    suffix = trimws(substring(matched, nchar(stem) + 1L))
  )
}

warn_studio_unit_keys <- function(units, unit_keys = NULL) {
  if (!nrow(units) || !"unit_key" %in% names(units)) return(invisible(NULL))
  report <- get_unit_key_report(units)
  if (!is.null(unit_keys)) {
    # Studio #2335 reserves one space and the suffix within 20 characters.
    # Use this only to flag possible matches, never to select a unit.
    missing <- trimws(setdiff(unit_keys, units[["unit_key"]]))
    keep <- report$unit_key %in% unit_keys
    widths <- 19L - nchar(report$suffix)
    for (width in unique(widths)) {
      stems <- trimws(substr(missing, 1L, width), which = "right")
      keep <- keep | (widths == width & toupper(report$key_stem) %in% toupper(stems))
    }
    report <- report[keep, ]
  }
  n <- nrow(report)
  if (!n) return(invisible(NULL))
  examples <- paste(encodeString(head(report$unit_key, 3L), quote = '"'), collapse = ", ")
  rlang::warn(
    c(
      paste0(n, if (n == 1L) " unit key matches" else " unit keys match",
             " the suffix pattern used by IQB Studio 24 (January 2027) to rename ",
             "duplicate unit keys within a workspace."),
      i = paste0("Check ", examples, if (n > 3L) " and others",
                 " against the original Testcenter booklets and response data."),
      i = "Use get_unit_key_report(units) to review the affected workspace and unit IDs."
    ),
    class = "eatPrepTBA_possible_unit_renames",
    report = report
  )
  invisible(NULL)
}
