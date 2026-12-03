# Keep the runtime name before replacing a marked key with the original ID.
preserve_runtime_unit_alias <- function(data) {
  marked <- which(data[["unit_key_is_alias"]] %in% TRUE)
  if (!length(marked)) return(data)
  alias <- rep_len(as.character(data[["unit_alias"]]), nrow(data))
  fill <- marked[is.na(alias[marked]) | alias[marked] == ""]
  if (length(fill)) {
    alias[fill] <- as.character(data$unit_key[fill])
    data$unit_alias <- alias
  }
  data
}

manual_code_keys <- function(manual, codable, responses, design) {
  keys <- c("group_id", "login_code", "login_name", "booklet_id", "unit_key")
  response_keys <- codable[keys]
  alias <- rep_len(as.character(manual[["unit_alias"]]), nrow(manual))
  omitted <- is.na(alias) | alias == ""
  supplied <- any(!omitted)
  response_keys$unit_alias <- response_runtime_alias(codable)
  if (any(omitted)) {
    implicit <- manual[omitted, keys]
    missing <- which(is.na(responses$responses))
    if ("unit_alias" %in% names(design)) {
      match_manual_unit_alias(implicit, design, from_design = TRUE)
      # For marked rows the design identifies the possible occurrences.
      missing <- setdiff(missing, which(responses[["unit_key_is_alias"]] %in% TRUE))
    }
    occurrences <- response_keys
    if (length(missing)) {
      extra <- responses[missing, keys]
      extra$unit_alias <- response_runtime_alias(responses[missing, ])
      occurrences <- dplyr::bind_rows(occurrences, extra)
    }
    alias[omitted] <- match_manual_unit_alias(implicit, occurrences)
  }
  if (!supplied) response_keys$unit_alias <- NULL
  list(manual_alias = if (supplied) alias, response_keys = response_keys)
}

match_manual_unit_alias <- function(manual, assignments, from_design = FALSE) {
  alias <- response_runtime_alias(assignments)
  unit <- as.character(assignments$unit_key)
  if (!any(unit[which(alias != unit)] %in% manual$unit_key)) return(as.character(manual$unit_key))
  relevant <- which(unit %in% manual$unit_key)
  keys <- intersect(names(manual), names(assignments))
  query <- as.data.frame(manual)[keys]
  reference <- as.data.frame(assignments)[relevant, keys, drop = FALSE]
  reference$unit_alias <- alias[relevant]
  if (from_design) {
    reference$booklet_id <- design_booklet_id(reference$booklet_id, assignments[["state"]][relevant])
    if ("login_code" %in% keys) {
      reference$login_code <- dplyr::na_if(as.character(reference$login_code), "")
      query$login_code <- dplyr::na_if(as.character(query$login_code), "")
    }
  }
  reference <- vctrs::vec_unique(reference)
  group <- vctrs::vec_group_id(reference[keys])
  first <- !duplicated(group)
  if (from_design && all(first)) return(invisible(NULL))
  candidates <- reference[first, keys, drop = FALSE]
  rows <- if (from_design) match_booklet_rows(query, candidates) else vctrs::vec_match(query, candidates)
  multiple <- which(rows %in% group[!first])
  if (length(multiple)) {
    cli::cli_abort("The manual code for unit {.val {unique(query$unit_key[multiple])}} could refer to multiple occurrences. Supply {.field unit_alias} in {.arg codes_manual}.")
  }
  reference$unit_alias[first][rows]
}

# Check identifiers before manual records are filtered or serialized.
warn_unmatched_manual_codes <- function(codes_manual, responses, keys) {
  n_manual <- nrow(codes_manual)
  if (n_manual == 0L) return(invisible(NULL))

  manual_keys <- dplyr::select(codes_manual, dplyr::all_of(keys))
  response_keys <- dplyr::select(responses, dplyr::all_of(keys))
  unmatched <- dplyr::anti_join(manual_keys, response_keys, by = keys)
  n_unmatched <- nrow(unmatched)
  if (n_unmatched == 0L) return(invisible(NULL))

  message <- c(
    "{n_unmatched} of {n_manual} manual code records could not be matched to response rows with nonmissing payloads and will not be inserted.",
    "i" = "Matching keys: {.field {keys}}."
  )
  matches_without_key <- numeric()

  if (n_unmatched == n_manual) {
    # Several manual variables can share a response row. Count their records
    # without repeatedly joining identical identifiers or response payloads.
    unmatched_counts <- dplyr::count(
      unmatched, dplyr::across(dplyr::all_of(keys)), name = "n_manual"
    )
    response_keys <- dplyr::distinct(response_keys)
    matches_without_key <- vapply(keys, function(key) {
      candidates <- dplyr::semi_join(
        unmatched_counts, response_keys, by = setdiff(keys, key)
      )
      sum(candidates$n_manual)
    }, numeric(1))

    for (key in keys[matches_without_key > 0]) {
      n_candidates <- matches_without_key[[key]]
      message <- c(message, "i" = paste0(
        "Without {.field ", key, "}, ", n_candidates, " of ", n_manual,
        " manual code records would match the remaining keys."
      ))
    }
    if (any(matches_without_key > 0)) {
      message <- c(message, "i" = paste0(
        "Compare identifier values, including missing values (NA) versus ",
        "empty strings (\"\")."
      ))
    } else {
      message <- c(message, "i" = paste0(
        "Omitting any single key still yields no matches. Check for multiple ",
        "identifier differences or unavailable response payloads."
      ))
    }
  }

  cli::cli_warn(
    message,
    class = "eatPrepTBA_unmatched_manual_codes",
    n_manual = n_manual,
    n_unmatched = n_unmatched,
    keys = keys,
    matches_without_key = matches_without_key
  )
  invisible(NULL)
}
