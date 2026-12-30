# The same key may occur many times in Testcenter, but it must identify
# exactly one row in the selected Studio data. Check before filtering out
# units without a scheme or variables so those are not reported as missing.
match_studio_units <- function(units, keys, source) {
  assert_cols(units, "unit_key", "units")
  requested <- as.character(unique(keys))
  available <- as.character(units$unit_key)
  selected <- !is.na(available) & nzchar(trimws(available)) & available %in% requested
  matched <- available[selected]
  ambiguous <- unique(matched[duplicated(matched)])
  if (length(ambiguous)) {
    cli::cli_abort(
      c("Multiple rows in {.arg units} match {length(ambiguous)} unit key{?s} from {source} ({.val {ambiguous}}).",
        "i" = "Select one Studio unit per key before continuing."),
      class = "eatPrepTBA_ambiguous_unit_keys", source = source, unit_keys = ambiguous
    )
  }

  missing <- setdiff(requested, matched)
  if (length(missing)) {
    cli::cli_warn(
      c("Omitting {length(missing)} unit key{?s} from {source} ({.val {missing}}) with no exact match in {.arg units}.",
        "i" = "Check your selection and whether unit keys have changed in Studio."),
      class = "eatPrepTBA_unmatched_unit_keys", source = source, unit_keys = missing
    )
  }
  units[selected, , drop = FALSE]
}
