#' Join variable-level responses to the assigned design
#'
#' @param design A variable-level design from [get_design()].
#' @param responses Responses unpacked by [prepare_coded()], [prepare_responses()]
#'   or [eatPrepTBA::code_responses()] with `prepare = TRUE`.
#'   Use `prepare_coded(..., unnest_value = FALSE)` to retain array-valued answers.
#' @return A tibble with one row per design row, in design order. Unobserved
#'   responses have missing values. `booklet_id` retains the design spelling and
#'   `booklet_id_report` the report spelling. Additional response columns that
#'   share a name with design columns receive a numeric suffix.
#' @details Matching uses `unit_key`, `variable_id`, and the shared Testcenter
#'   identifiers `group_id`, `login_name`, `login_code` and `unit_alias`.
#'   An omitted unit alias denotes the unit key, as in Testcenter.
#'   Reports without an original unit ID are matched on their runtime alias.
#'   Re-import older prepared data when their unit keys could identify different
#'   units by ID and alias. For local coding, resolve aliases to original unit
#'   IDs before calling `code_responses()` to select the correct coding scheme.
#'   At least one login identifier must be shared. Empty and missing login codes
#'   compare as equal. For `run-hot-restart`, the design
#'   must identify each observed session by its full report login code.
#'   Exact booklet IDs take precedence. A unique difference in ASCII letter case before the first
#'   `#` is resolved and reported once. The state suffix must match literally.
#'   A separate design `state` supplies the suffix when the ID has none.
#'   As in Testcenter, whitespace is removed and repeated names take their last value.
#'   Ambiguous assignments and multiple responses for one design row raise an error.
#' @export
join_design_responses <- function(design, responses) {
  required <- c("booklet_id", "unit_key", "variable_id")
  assert_cols(design, required, "design")
  assert_cols(responses, required, "responses")
  shared <- intersect(c("group_id", "login_name", "login_code", "unit_alias"),
                      intersect(names(design), names(responses)))
  login <- intersect(shared, c("login_name", "login_code"))
  if (!length(login)) cli::cli_abort("Design and responses must share a login_name or login_code column.")

  keys <- c(required, shared)
  join_keys <- function(data) {
    out <- as.data.frame(data)[keys]
    if ("login_code" %in% shared) {
      out$login_code <- dplyr::na_if(as.character(out$login_code), "")
    }
    if ("unit_alias" %in% shared) {
      out$unit_alias <- dplyr::coalesce(dplyr::na_if(as.character(out$unit_alias), ""), as.character(out$unit_key))
    }
    out
  }
  design_keys <- join_keys(design)
  report_keys <- join_keys(responses)
  design_keys$booklet_id <- as.character(design_keys$booklet_id)
  state <- as.character(design[["state"]])
  if (length(state)) {
    id <- design_keys$booklet_id
    add <- !is.na(id) & !grepl("#", id, fixed = TRUE) & !is.na(state) & nzchar(state)
    design_keys$booklet_id[add] <- paste0(id[add], "#", booklet_assignment_state(state[add]))
  }
  incomplete <- is.na(report_keys$unit_key) | is.na(report_keys$variable_id) |
    Reduce(`&`, lapply(report_keys[login], function(x) is.na(x) | x == ""))
  report_keys$booklet_id[incomplete] <- NA
  restart <- design[["login_mode"]] %in% "run-hot-restart"
  if (any(restart)) {
    person <- intersect(c("group_id", "login_name", "login_code"), shared)
    assignments <- vctrs::vec_unique(design_keys[restart, person, drop = FALSE])
    sessions <- vctrs::vec_unique(report_keys[!incomplete, person, drop = FALSE])
    if ("login_code" %in% person) {
      identified <- !is.na(sessions$login_code) & vctrs::vec_in(sessions, assignments)
      sessions <- sessions[!identified, , drop = FALSE]
      # Testcenter reports code/session or just session for a login without a code.
      sessions$login_code <- dplyr::na_if(sub("(^|/)[^/]*$", "", sessions$login_code), "")
    }
    if (any(vctrs::vec_in(sessions, assignments))) {
      cli::cli_abort("A run-hot-restart login can represent multiple sessions. Supply one design per session with the full report login_code on each row.")
    }
  }
  rows <- match_response_units(report_keys, design_keys, responses, design)
  repeated <- unique(rows[!is.na(rows) & duplicated(rows)])
  if (length(repeated)) {
    cli::cli_abort("Multiple responses match the same design row for booklet {.val {unique(design_keys$booklet_id[repeated])}}.")
  }
  report_booklet_matches(report_keys$booklet_id, design_keys$booklet_id[rows])

  payload <- tibble::as_tibble(responses)[setdiff(names(responses), c(keys, "unit_key_is_alias"))]
  if (!"booklet_id_report" %in% names(payload)) payload$booklet_id_report <- responses$booklet_id
  dplyr::bind_cols(tibble::as_tibble(design),
                   payload[match(seq_len(nrow(design)), rows), , drop = FALSE],
                   .name_repair = make.unique)
}

# Use the reported unit key as a runtime alias only when the reader established
# that the report omitted the original ID. Older saved data may lack this detail.
match_response_units <- function(query, reference, responses, design) {
  alias <- design[["unit_alias"]]
  if (is.null(alias)) return(match_booklet_rows(query, reference))
  alias_only <- which(responses[["unit_key_is_alias"]] %in% TRUE)
  if (length(alias_only) && "unit_alias" %in% names(query)) {
    # A caller may already have supplied original IDs before local coding.
    alias_only <- alias_only[which(as.character(query$unit_key[alias_only]) == query$unit_alias[alias_only])]
  }
  unknown <- integer()
  if (!"unit_alias" %in% names(responses)) {
    other_aliases <- alias[!is.na(alias) & alias != "" & as.character(alias) != as.character(reference$unit_key)]
    unknown <- setdiff(which(query$unit_key %in% other_aliases), alias_only)
  }
  if (!length(alias_only) && !length(unknown)) return(match_booklet_rows(query, reference))

  rows <- rep(NA_integer_, nrow(query))
  known <- setdiff(seq_len(nrow(query)), alias_only)
  if (length(known)) rows[known] <- match_booklet_rows(query[known, , drop = FALSE], reference)
  reference$unit_key <- dplyr::coalesce(dplyr::na_if(as.character(alias), ""), as.character(reference$unit_key))
  lookup <- c(alias_only, unknown)
  hits <- match_booklet_rows(query[lookup, , drop = FALSE], reference)
  if (any(lookup %in% unknown & !is.na(hits) & (is.na(rows[lookup]) | hits != rows[lookup]))) {
    cli::cli_abort("The reported unit key could be an alias. Re-import the report to distinguish aliases from original unit IDs.")
  }
  rows[alias_only] <- hits[seq_along(alias_only)]
  if ("coding_from_not_reached" %in% names(responses) &&
      any(as.character(design$unit_key[rows[alias_only]]) != as.character(query$unit_key[alias_only]), na.rm = TRUE)) {
    cli::cli_abort("A runtime alias identified a different unit after local coding. Resolve the original unit IDs before calling {.fn code_responses}.")
  }
  rows
}

# Look up rows on all supplied keys, first exactly, then only for unresolved IDs.
match_booklet_rows <- function(query, reference) {
  ids <- as.character(query$booklet_id)
  definitions <- as.character(reference$booklet_id)
  query$booklet_id <- ids
  reference$booklet_id <- definitions
  locate <- function(keys) {
    hits <- vctrs::vec_match(keys, reference)
    ambiguous <- !is.na(hits) & vctrs::vec_duplicate_detect(reference)[hits]
    if (any(ambiguous)) {
      candidates <- vctrs::vec_in(reference, keys[ambiguous, , drop = FALSE])
      cli::cli_abort("Multiple reference rows match booklet ID(s) {.val {unique(definitions[candidates])}} for the same join keys.")
    }
    hits
  }
  rows <- rep(NA_integer_, length(ids))
  valid <- which(!is.na(ids) & nzchar(ids))
  rows[valid] <- locate(query[valid, , drop = FALSE])
  missing <- valid[is.na(rows[valid])]
  if (!length(missing)) return(rows)

  query <- query[missing, , drop = FALSE]
  query$booklet_id <- booklet_case_key(query$booklet_id)
  reference$booklet_id <- booklet_case_key(definitions)
  rows[missing] <- locate(query)
  rows
}

report_booklet_matches <- function(ids, matched) {
  changed <- which(!is.na(matched) & as.character(ids) != matched)
  if (length(changed)) {
    pairs <- unique(paste(ids[changed], "->", matched[changed]))
    cli::cli_inform("Matched booklet IDs differing in case: {.val {pairs}}.")
  }
}

booklet_case_key <- function(id) {
  values <- unique(id)
  base <- sub("(?s)#.*", "", values, perl = TRUE)
  key <- stringr::str_c(chartr("a-z", "A-Z", base), substring(values, nchar(base) + 1L))
  key[match(id, values)]
}

# Testcenter's TestName keeps the first key order and the last value per key.
booklet_assignment_state <- function(state) {
  values <- unique(state)
  resolved <- gsub("\\s+", "", values, perl = TRUE)
  compound <- grepl(";", resolved, fixed = TRUE)
  parts <- stringr::str_split(resolved[compound], stringr::fixed(";"))
  resolved[compound] <- vapply(parts, function(entries) {
    # TestName serializes an empty entry after a trailing semicolon as ":".
    entries[entries == ""] <- ":"
    keys <- sub(":.*", "", entries)
    paste(rev(entries)[match(unique(keys), rev(keys))], collapse = ";")
  }, character(1))
  resolved[match(state, values)]
}
