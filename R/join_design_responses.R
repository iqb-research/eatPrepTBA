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
#'   units by ID and alias. For local coding, use `code_responses(..., design = design)`
#'   to resolve aliases before selecting the coding scheme.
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
      out$unit_alias <- response_runtime_alias(out)
    }
    out
  }
  design_keys <- join_keys(design)
  report_keys <- join_keys(responses)
  design_keys$booklet_id <- design_booklet_id(design_keys$booklet_id, design[["state"]])
  report_keys$unit_key <- resolve_response_unit_keys(responses, design)
  incomplete <- is.na(report_keys$unit_key) | is.na(report_keys$variable_id) |
    Reduce(`&`, lapply(report_keys[login], function(x) is.na(x) | x == ""))
  report_keys$booklet_id[incomplete] <- NA
  check_restart_sessions(design, responses, intersect(c("group_id", "login_name", "login_code"), shared), !incomplete)
  rows <- match_booklet_rows(report_keys, design_keys)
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

check_restart_sessions <- function(design, responses, person, observed) {
  restart <- design[["login_mode"]] %in% "run-hot-restart"
  if (!any(restart)) return(invisible(NULL))
  assignments <- vctrs::vec_unique(as.data.frame(design)[restart, person, drop = FALSE])
  sessions <- vctrs::vec_unique(as.data.frame(responses)[observed, person, drop = FALSE])
  if ("login_code" %in% person) {
    assignments$login_code <- dplyr::na_if(as.character(assignments$login_code), "")
    sessions$login_code <- dplyr::na_if(as.character(sessions$login_code), "")
    identified <- !is.na(sessions$login_code) & vctrs::vec_in(sessions, assignments)
    sessions <- sessions[!identified, , drop = FALSE]
    # Testcenter reports code/session or just session for a login without a code.
    sessions$login_code <- dplyr::na_if(sub("(^|/)[^/]*$", "", sessions$login_code), "")
  }
  if (any(vctrs::vec_in(sessions, assignments))) {
    cli::cli_abort("A run-hot-restart login can represent multiple sessions. Supply one design per session with the full report login_code on each row.")
  }
}

# A runtime alias identifies a unit within a booklet, independently of its variables.
resolve_response_unit_keys <- function(responses, design, coded = "coding_from_not_reached" %in% names(responses),
                                       source = NULL) {
  key <- responses[["unit_key"]]
  alias <- responses[["unit_alias"]]
  provenance <- responses[["unit_key_is_alias"]]
  if (is.null(design) && is.null(provenance)) return(key)
  # A key distinct from the runtime name already identifies the original unit.
  same_key <- if (is.null(alias)) TRUE else is.na(alias) | alias == "" | as.character(alias) == as.character(key)
  marked <- which(provenance %in% TRUE & same_key)
  if (is.null(design)) {
    if (!is.null(source) && length(marked)) {
      cli::cli_abort("These responses only identify runtime unit aliases. Supply {.arg design} to {.fn code_responses} to select their original coding schemes.")
    }
    return(key)
  }
  if (!"unit_alias" %in% names(design)) {
    if (length(marked)) {
      cli::cli_abort("Matching runtime unit names requires the {.field unit_alias} column from {.fn get_design}.")
    }
    return(key)
  }

  # Older prepared tables can contain a runtime name in unit_key without a marker.
  # Only inspect such names if the design actually uses them for a different unit.
  unknown <- if (is.null(provenance)) which(rep_len(same_key, length(key))) else which(is.na(provenance) & same_key)
  if (!length(marked) && !length(unknown)) return(key)
  runtime <- as.character(design[["unit_alias"]])
  original <- as.character(design[["unit_key"]])
  different <- runtime[which(nzchar(runtime) & runtime != original)]
  unknown <- unknown[key[unknown] %in% different]
  candidates <- c(marked, unknown)
  if (!length(candidates)) return(key)

  context <- intersect(c("group_id", "login_name", "login_code"), intersect(names(design), names(responses)))
  keys <- c("booklet_id", context, "unit_key")
  query <- as.data.frame(responses)[candidates, keys, drop = FALSE]
  reference <- as.data.frame(design)[keys]
  reference$booklet_id <- design_booklet_id(reference$booklet_id, design[["state"]])
  if ("login_code" %in% context) {
    query$login_code <- dplyr::na_if(as.character(query$login_code), "")
    reference$login_code <- dplyr::na_if(as.character(reference$login_code), "")
  }
  query$unit_key <- as.character(query$unit_key)
  reference$unit_key <- response_runtime_alias(design)
  reference$original <- original
  reference <- vctrs::vec_unique(reference)
  hits <- match_booklet_rows(query, reference[keys])
  resolved <- reference$original[hits]
  changed <- !is.na(resolved) & resolved != query$unit_key
  if (any(changed & candidates %in% unknown)) {
    cli::cli_abort("The reported unit key could be an alias. Re-import the report to distinguish aliases from original unit IDs.")
  }
  if (coded && any(changed)) {
    cli::cli_abort("A runtime alias identified a different unit after local coding. Resolve the original unit IDs before calling {.fn code_responses}.")
  }
  missing <- if (!is.null(source)) which(is.na(resolved[seq_along(marked)]))
  if (length(missing)) {
    unresolved <- query[missing, , drop = FALSE]
    records <- responses[marked[missing], , drop = FALSE]
    skip <- if (source == "responses") {
      skippable_coding_aliases(unresolved, reference, context, records, is.na(hits[missing]), "variable_id" %in% names(design))
    } else rep(FALSE, length(missing))
    label <- paste0(records$group_id, "/", records$login_name, "/", records$login_code, " - ",
                    unresolved$booklet_id, "/", unresolved$unit_key)
    if (any(!skip)) {
      cli::cli_abort(c("Cannot identify the original unit for {sum(!skip)} row{?s} in {.arg {source}}.",
                       "x" = "Group/login/code and booklet/alias (up to five): {.val {utils::head(unique(label[!skip]), 5L)}}.",
                       "i" = "Supply the full unit-level design from {.code get_design(workspace)} and check the login, session code and booklet assignment."))
    }
    cli::cli_warn(c("Skipping {length(missing)} response row{?s} with unresolved runtime aliases.",
                    "i" = "Group/login/code and booklet/alias (up to five): {.val {utils::head(unique(label), 5L)}}.",
                    "i" = "The group/login is outside the supplied design or its assigned booklet has no variable rows for this empty response."))
  }
  out <- as.character(key)
  out[marked] <- resolved[seq_along(marked)]
  out
}

# A different code for a known login may represent another restart session.
skippable_coding_aliases <- function(query, reference, context, records, unit_absent, variable_design) {
  person <- c("group_id", "login_name")
  identified <- function(x) !(x$group_id %in% c(NA, "") | x$login_name %in% c(NA, ""))
  if (!all(person %in% context) || !nrow(reference) || !all(identified(reference))) return(rep(FALSE, nrow(query)))
  known_person <- identified(query)
  skip <- known_person & !vctrs::vec_in(query[person], reference[person])
  if (!variable_design) return(skip)

  # A variable-level design can omit intro units. Require an empty JSON array
  # and an otherwise matching assignment, including the report's session and state.
  empty <- which(known_person & !skip & unit_absent & grepl("^\\s*\\[\\s*\\]\\s*$", records$responses) &
                   ("login_code" %in% context | is.na(records$login_code) | records$login_code == ""))
  if (length(empty)) {
    assignment <- c("booklet_id", context)
    known <- vctrs::vec_unique(reference[assignment])
    skip[empty] <- !is.na(match_booklet_rows(query[empty, assignment, drop = FALSE], known))
  }
  skip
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

booklet_case_key <- function(id, uppercase = function(x) chartr("a-z", "A-Z", x)) {
  values <- unique(id)
  base <- sub("(?s)#.*", "", values, perl = TRUE)
  key <- stringr::str_c(uppercase(base), substring(values, nchar(base) + 1L))
  key[match(id, values)]
}

design_booklet_id <- function(booklet_id, state = NULL) {
  id <- as.character(booklet_id)
  if (is.null(state)) return(id)
  state <- as.character(state)
  add <- !is.na(id) & !grepl("#", id, fixed = TRUE) & !is.na(state) & nzchar(state)
  id[add] <- paste0(id[add], "#", booklet_assignment_state(state[add]))
  id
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
