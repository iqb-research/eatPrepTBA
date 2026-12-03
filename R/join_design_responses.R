#' Join variable-level responses to the assigned design
#'
#' @param design A variable-level design from [get_design()].
#' @param responses Responses unpacked by [prepare_coded()], [prepare_responses()]
#'   or [eatPrepTBA::code_responses()] with `prepare = TRUE`.
#' @return A tibble with one row per design row, in design order. Unobserved
#'   responses have missing values. `booklet_id` retains the design spelling and
#'   `booklet_id_report` the report spelling. Additional response columns that
#'   share a name with design columns receive a numeric suffix.
#' @details Matching uses `unit_key`, `variable_id`, and the shared Testcenter
#'   identifiers `group_id`, `login_name`, `login_code` and `unit_alias`.
#'   An omitted unit alias denotes the unit key, as in Testcenter.
#'   At least one login identifier must be shared. Exact booklet IDs take
#'   precedence. A unique difference in ASCII letter case before the first
#'   `#` is resolved and reported once. The state suffix must match literally.
#'   A separate design `state` supplies the suffix when the ID has none.
#'   Testcenter retains the last value for a repeated state name.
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
  rows <- match_booklet_rows(report_keys, design_keys)
  repeated <- unique(rows[!is.na(rows) & duplicated(rows)])
  if (length(repeated)) {
    cli::cli_abort("Multiple responses match the same design row for booklet {.val {unique(design_keys$booklet_id[repeated])}}.")
  }
  report_booklet_matches(report_keys$booklet_id, design_keys$booklet_id[rows])

  payload <- as.data.frame(responses)[setdiff(names(responses), keys)]
  if (!"booklet_id_report" %in% names(payload)) payload$booklet_id_report <- responses$booklet_id
  dplyr::bind_cols(tibble::as_tibble(design),
                   payload[match(seq_len(nrow(design)), rows), , drop = FALSE],
                   .name_repair = make.unique)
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
  compound <- which(grepl(";", state, fixed = TRUE))
  if (!length(compound)) return(state)
  values <- unique(state[compound])
  resolved <- vapply(stringr::str_split(values, stringr::fixed(";")), function(entries) {
    keys <- sub(":.*", "", entries)
    paste(rev(entries)[match(unique(keys), rev(keys))], collapse = ";")
  }, character(1))
  state[compound] <- resolved[match(state[compound], values)]
  state
}
