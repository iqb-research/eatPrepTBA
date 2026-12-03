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
      out$unit_alias <- dplyr::coalesce(dplyr::na_if(as.character(out$unit_alias), ""), as.character(out$unit_key))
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

# A runtime alias identifies a unit within a booklet, independently of its variables.
resolve_response_unit_keys <- function(responses, design, coded = "coding_from_not_reached" %in% names(responses),
                                       require_match = FALSE) {
  key <- responses[["unit_key"]]
  alias <- responses[["unit_alias"]]
  provenance <- responses[["unit_key_is_alias"]]
  if (is.null(design) && is.null(provenance)) return(key)
  # A key distinct from the runtime name already identifies the original unit.
  same_key <- if (is.null(alias)) TRUE else is.na(alias) | alias == "" | as.character(alias) == as.character(key)
  marked <- which(provenance %in% TRUE & same_key)
  if (is.null(design)) {
    if (require_match && length(marked)) {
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
  reference$unit_key <- dplyr::coalesce(dplyr::na_if(runtime, ""), original)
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
  if (require_match && anyNA(resolved[seq_along(marked)])) {
    cli::cli_abort("The design does not identify the original unit for every reported runtime alias.")
  }
  out <- as.character(key)
  out[marked] <- resolved[seq_along(marked)]
  out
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
