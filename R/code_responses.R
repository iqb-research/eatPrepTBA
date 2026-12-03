#' Code unit responses with coding schemes
#'
#' @param responses Data frame. Response data retrieved from the IQB Testcenter with setting the argument `prepare = FALSE` for [get_responses()] or [read_responses()].
#' @param units Data frame. Unit data retrieved from the IQB Studio with [get_units()].
#' @param prepare Logical. Whether to unpack the coding results and to add information from the coding schemes.
#' @param codes_manual Data frame (optional). Data frame holding the manual codes. Defaults to `NULL` and does only automatic coding.
#' @param overwrite Logical. Should column `unit_codes` be overwritten if they exist on `units`. Defaults to `FALSE`, i.e., `unit_codes` will be used if they were added to `units` beforehand by applying `add_coding_schemes()`.
#' @param missings Data frame (optional). Provide missing meta data with `code_id`, `code_status`, `code_score`, and `code_type`. Defaults to `NULL` and uses default scheme.
#' @param design Optional assignment table from [get_design()]. Supply it for
#'   legacy reports that contain only runtime unit aliases. The design identifies
#'   the original unit before its coding scheme is selected. A unit-level design
#'   from `get_design(workspace)` includes assignments without variables.
#'   Unresolved aliases outside the design's group/login pairs and unassigned
#'   empty arrays within a known variable-level assignment are skipped with a warning.
#'
#' @description
#' This function automatically codes responses by using the `eatAutoCode`
#' package. It is prepared for the response format returned by [get_responses()]
#' and [read_responses()]. Rows with `responses = NA` are removed before coding
#' schemes are prepared and are not sent to the auto-coder; they represent units
#' with no stored response payload and are left for [complete_design()] to
#' classify against the full test design.
#'
#' @details
#' Manual codes are matched to response rows using `group_id`, `login_code`,
#' `login_name`, `booklet_id`, and the original `unit_key`. Manual records carrying
#' the reader's `unit_key_is_alias` flag use the same design lookup. Supply
#' `unit_alias` when the report or supplied design contains multiple runtime
#' names for that person's original unit in the same booklet, even if only
#' one occurrence has a response payload. A warning reports manual records
#' without a matching response row with a nonmissing payload. If none match,
#' the warning also reports how many records would match the remaining keys
#' when each key is omitted in turn. This diagnostic does not change the keys
#' or check whether a variable-level override takes effect.
#'
#' The logical column `coding_from_not_reached` records whether a response was
#' supplied as `NOT_REACHED` and its own coding rule treated that status as a
#' changed value (`TAKE_NOT_REACHED_AS_VALUE_CHANGED`). It is captured before
#' coding, independently of whether `value` is missing. Manual codes that are
#' applied take precedence: an effective non-NR status override clears the
#' marker even when its variable's processing rule cannot be resolved. A manual
#' NR converted by this function is marked accordingly. Manual records without
#' a status override retain the original status and provenance; an explicit
#' status override with unknown provenance replaces the previous marker with `NA`.
#' Unknown provenance is `NA`; generated derived responses do not inherit the
#' flag from their sources. The flag is returned with either value of `prepare`.
#' [complete_design()] uses confirmed NR provenance only for its not-reached
#' boundary; the response's analytical code and technical status are retained.
#'
#' @return A tibble, including logical `coding_from_not_reached`.
#' @export
code_responses <- function(responses,
                           units,
                           prepare = FALSE,
                           overwrite = FALSE,
                           codes_manual = NULL,
                           missings = NULL,
                           design = NULL
) {
  cli_setting()
  # input validation
  responses_cols <- c("unit_key", "group_id", "login_code", "login_name", "booklet_id")
  checkmate::assert_data_frame(responses)
  responses <- tibble::as_tibble(responses)
  assert_cols(responses, responses_cols, "responses")
  checkmate::assert_data_frame(design, null.ok = TRUE)
  if (!is.null(design)) assert_cols(design, c("booklet_id", "unit_key"), "design")
  units_cols <- c("ws_id", "ws_label", "unit_key", "unit_id", "unit_label", "coding_scheme", "unit_variables")
  checkmate::assert_logical(prepare, len = 1)
  checkmate::assert_logical(overwrite, len = 1)

  codes_manual_cols <- c("group_id", "booklet_id", "login_code", "login_name", "variable_id", "unit_key", "code_id")
  checkmate::assert_data_frame(codes_manual, null.ok = TRUE)
  if (!is.null(codes_manual)) {
    codes_manual <- tibble::as_tibble(codes_manual)
    assert_cols(codes_manual, codes_manual_cols, "codes_manual")
  }
  missings_cols <- c("code_id", "code_status", "code_score", "code_type")
  checkmate::assert_data_frame(missings, null.ok = TRUE)
  if (!is.null(missings)) {
    missings <- tibble::as_tibble(missings)
    assert_cols(missings, missings_cols, "missings")
  }

  if (is.null(missings)) {
    missings <-
      tibble::tribble(
        ~code_id, ~code_status, ~code_score, ~code_type,
        -96, "NOT_REACHED", 0, "MISSING_NOT_REACHED",
        -97, "CODING_ERROR", 0, "MISSING_CODING_IMPOSSIBLE",
        -98, "INVALID", 0, "MISSING_INVALID_RESPONSE",
        -99, "DISPLAYED", 0, "MISSING_BY_OMISSION"
      )
  }

  cli::cli_h2("Automatic coding routine")

  start_time <- Sys.time()

  cli::cli_text("Time started: {start_time}")

  if (!"responses" %in% names(responses)) {
    responses$responses <- NA_character_
  }

  responses <- preserve_runtime_unit_alias(responses)
  responses_codable <-
    responses %>%
    dplyr::filter(!is.na(responses))

  n_missing_response_payloads <- nrow(responses) - nrow(responses_codable)

  if (n_missing_response_payloads > 0) {
    if (nrow(responses_codable) == 0) {
      cli::cli_alert_warning(
        "Every response row ({n_missing_response_payloads}) has a missing payload; automatic coding will return no codes, and missing codes should be completed afterwards with {.fn complete_design}."
      )
    } else {
      cli::cli_alert_info(
        "Skipping automatic coding for {n_missing_response_payloads} row{?s} with missing response payloads; missing codes should be completed afterwards with {.fn complete_design}."
      )
    }
  }

  if (nrow(responses_codable) == 0) {
    cli::cli_alert_info("No response payloads available for automatic coding.")
    cli::cli_text("Time finished: {Sys.time()}")

    return(empty_coded_responses(responses, prepare = prepare))
  }

  checkmate::assert_data_frame(units)
  units <- tibble::as_tibble(units)
  assert_cols(units, units_cols, "units")

  responses_codable$unit_key <- resolve_response_unit_keys(responses_codable, design, coded = FALSE, source = "responses")
  if ("unit_key_is_alias" %in% names(responses_codable)) {
    skipped <- which(responses_codable$unit_key_is_alias & is.na(responses_codable$unit_key))
    if (length(skipped)) responses_codable <- responses_codable[-skipped, , drop = FALSE]
    responses_codable$unit_key_is_alias[which(responses_codable$unit_key_is_alias)] <- FALSE
  }
  if (any(codes_manual[["unit_key_is_alias"]] %in% TRUE)) {
    # Unmarked manual records use the original unit ID.
    codes_manual <- preserve_runtime_unit_alias(codes_manual)
    codes_manual$unit_key_is_alias <- codes_manual$unit_key_is_alias %in% TRUE
    codes_manual$unit_key <- resolve_response_unit_keys(codes_manual, design, coded = FALSE, source = "codes_manual")
  }

  units_prep <-
    units %>%
    dplyr::filter(
      unit_key %in% responses_codable$unit_key
    ) %>%
    dplyr::select(
      dplyr::all_of(c("ws_id", "ws_label", "unit_key", "unit_id", "unit_label", "coding_scheme", "unit_variables")),
      dplyr::any_of(c("unit_codes"))
    )

  no_coding_schemes <-
    units_prep %>%
    dplyr::filter(is.na(coding_scheme))

  coding_schemes <-
    units_prep %>%
    dplyr::filter(!is.na(coding_scheme))

  unit_keys_no_cs <- no_coding_schemes$unit_key
  n_units_no_cs <- length(unique(unit_keys_no_cs))

  if (n_units_no_cs > 0) {
    cli::cli_alert_info("Identified {n_units_no_cs} units with no coding scheme:")
    cli::cli_alert("{.unit-key {unit_keys_no_cs}}")
  }

  unit_keys <- coding_schemes$unit_key
  n_units <- length(unique(unit_keys))
  cli::cli_alert_success("Identified {n_units} units that can be coded.")

  if (n_units == 0) {
    cli::cli_alert_warning("No coding schemes available for the provided response payloads.")
    cli::cli_text("Time finished: {Sys.time()}")

    return(empty_coded_responses(responses, prepare = prepare))
  }

  # Insert manual codes
  if (!is.null(codes_manual) || prepare) {
    cli::cli_h3("Prepare coding schemes")
    coding_schemes_prepared <-
      coding_schemes %>%
      add_coding_scheme(filter_has_codes = TRUE, overwrite = overwrite) %>%
      dplyr::select(unit_key, unit_codes) %>%
      tidyr::unnest(unit_codes) %>%
      dplyr::select(unit_key, variable_id,
                    variable_source_type, variable_codes, variable_source_processing)

    pcs_variables <-
      coding_schemes_prepared %>%
      dplyr::distinct(unit_key, variable_id, variable_source_type, variable_source_processing)

    pcs_codes <-
      coding_schemes_prepared %>%
      tidyr::unnest(variable_codes) %>%
      dplyr::distinct(unit_key, variable_id,
                      code_id, code_type, code_score) #%>%
    # dplyr::filter(!is.na(code_id))
  }

  if (!is.null(codes_manual)) {
    cli::cli_h3("Prepare manual codes")

    occurrences <- manual_code_keys(codes_manual, responses_codable, responses, design)
    codes_manual$unit_alias <- occurrences$manual_alias
    response_keys <- occurrences$response_keys
    manual_join_keys <- names(response_keys)
    warn_unmatched_manual_codes(codes_manual, response_keys, manual_join_keys)

    pcs_variables_insert <-
      pcs_variables %>%
      dplyr::mutate(
        transform_displayed = purrr::map_lgl(variable_source_processing,
                                             function(x) "TAKE_DISPLAYED_AS_VALUE_CHANGED" %in% x),
        transform_not_reached = purrr::map_lgl(variable_source_processing,
                                               function(x) "TAKE_NOT_REACHED_AS_VALUE_CHANGED" %in% x),
      ) %>%
      dplyr::select(-variable_source_type, -variable_source_processing)

    pcs_codes_insert <-
      pcs_codes %>%
      dplyr::mutate(code_status = "CODING_COMPLETE") %>%
      dplyr::select(-code_type)

    codes_manual_prepared <-
      codes_manual %>%
      dplyr::select(dplyr::all_of(c(manual_join_keys, "variable_id", "code_id"))) %>%
      dplyr::filter(unit_key %in% unit_keys) %>%
      dplyr::mutate(
        code_id = as.integer(code_id)
      ) %>%
      dplyr::left_join(
        pcs_variables_insert,
        by = dplyr::join_by("unit_key", "variable_id")
      ) %>%
      dplyr::left_join(
        pcs_codes_insert,
        by = dplyr::join_by("unit_key", "variable_id", "code_id")
      ) %>%
      dplyr::left_join(
        missings %>% dplyr::select(-code_type),
        by = dplyr::join_by("code_id"), suffix = c("", "_miss")
      ) %>%
      dplyr::mutate(
        code_status = dplyr::coalesce(code_status, code_status_miss),
        code_score = dplyr::coalesce(code_score, code_score_miss),
        # Capture the effective manual status before promoting it for coding.
        # Explicit manual codes override provenance on the original response.
        coding_from_not_reached = dplyr::case_when(
          is.na(code_status) ~ NA,
          code_status != "NOT_REACHED" ~ FALSE,
          .default = transform_not_reached
        ),
        # NEW: Transformation of specific missings before coding (only for manual codes)
        code_status = dplyr::case_when(
          transform_displayed & code_status == "DISPLAYED" ~ "CODING_COMPLETE",
          transform_not_reached & code_status == "NOT_REACHED" ~ "CODING_COMPLETE",
          .default = code_status
        ),
        code_score = dplyr::case_when(
          transform_displayed & code_status == "DISPLAYED" ~ 0L,
          transform_not_reached & code_status == "NOT_REACHED" ~ 0L,
          .default = code_score
        ),
      ) %>%
      dplyr::select(-code_status_miss, -code_score_miss,
                    -transform_displayed, -transform_not_reached)

    codes_manual_nested <-
      codes_manual_prepared %>%
      dplyr::rename(id = variable_id, code = code_id, status = code_status, score = code_score) %>%
      tidyr::nest(
        manual = c(id, code, score, status, coding_from_not_reached)
      ) %>%
      dplyr::arrange(unit_key)

    manual_unit_keys <- codes_manual_nested$unit_key

    codes_manual_json <-
      codes_manual_nested %>%
      dplyr::mutate(
        manual = purrr::map_chr(
          manual,
          serialize_manual_response_payload,
          .progress = list(
            type ="custom",
            extra = list(
              unit_keys = pad_ids(manual_unit_keys)
            ),
            format = "Preparing manual code cases for {.unit-key {cli::pb_extra$unit_keys[cli::pb_current+1]}} ({cli::pb_current}/{cli::pb_total}): {cli::pb_bar} {cli::pb_percent} | ETA: {cli::pb_eta}",
            format_done = "Prepared {cli::pb_total} manual code case{?s} in {cli::pb_elapsed}.",
            clear = FALSE
          ))
      )

    responses_inserted <- responses_codable
    responses_inserted$manual <- codes_manual_json$manual[
      vctrs::vec_match(response_keys, codes_manual_json[manual_join_keys])
    ]

  } else {
    responses_inserted <- responses_codable
  }

  coding_schemes_merge <-
    coding_schemes %>%
    dplyr::select(unit_key, coding_scheme)

  responses_for_coding <-
    responses_inserted %>%
    tidyr::nest(unit_responses = -any_of(c("unit_key"))) %>%
    # Filter off units without coding scheme
    dplyr::semi_join(coding_schemes_merge, by = dplyr::join_by("unit_key")) %>%
    dplyr::left_join(coding_schemes_merge, by = dplyr::join_by("unit_key")) %>%
    dplyr::arrange(unit_key)

  final_unit_keys <- responses_for_coding$unit_key

  cli::cli_h3("Start coding")

  progress_bar_format <- "Coding unit {.unit-key {cli::pb_extra$final_unit_keys[cli::pb_current+1]}} ({cli::pb_current}/{cli::pb_total}): {cli::pb_bar} {cli::pb_percent} | ETA: {cli::pb_eta}"

  progress_bar_format_done <- "Coded {cli::pb_total} unit{?s} in {cli::pb_elapsed}."

  # unit_responses <- responses_for_coding %>% dplyr::slice(123) %>% purrr::pluck("unit_responses", 1)
  # coding_scheme <- responses_for_coding %>% dplyr::slice(123) %>% purrr::pluck("coding_scheme")

  # save(unit_responses, coding_scheme, file = "D:/data/test-vera.RData")

  # unit_responses <- test$unit_responses[[1]]
  # coding_scheme <- test$coding_scheme[[1]]

  responses_coded <-
    responses_for_coding %>% #dplyr::slice(2) ->test
    dplyr::mutate(
      unit_codes = purrr::pmap(
        .l = list(coding_scheme, unit_responses),
        .f = function(coding_scheme, unit_responses) {
          annotated <- annotate_nr_response_payloads(
            coding_scheme, unit_responses,
            manual_provenance_prepared = !is.null(codes_manual)
          )
          out <- eatAutoCode::code_responses_array(coding_scheme, annotated)
          if (!"coding_from_not_reached" %in% names(out)) {
            out$coding_from_not_reached <- rep(NA, nrow(out))
          } else {
            # JSON null may be returned as an empty list rather than logical NA.
            out$coding_from_not_reached <- vapply(
              as.list(out$coding_from_not_reached), function(x) {
                if (is.logical(x) && length(x) == 1L) x else NA
              }, logical(1)
            )
          }
          out
        },
        .progress = list(
          type ="custom",
          show_after = 0,
          extra = list(
            final_unit_keys = pad_ids(final_unit_keys),
            n_units = n_units
          ),
          format = progress_bar_format,
          format_done = progress_bar_format_done,
          clear = FALSE
        ))
    ) %>%
    dplyr::select(-dplyr::any_of(c("unit_responses", "coding_scheme"))) %>%
    tidyr::unnest(unit_codes) %>%
    dplyr::rename(any_of(c(
      "variable_id" = "id",
      "code_id" = "code",
      "code_score" = "score",
      "code_status" = "status"
    )))

  # The coder omits these fields when no response has a code or score.
  # Keep missing results explicit so preparation and completion can proceed.
  if (!"code_id" %in% names(responses_coded)) {
    responses_coded$code_id <- rep(NA_integer_, nrow(responses_coded))
  }
  if (!"code_score" %in% names(responses_coded)) {
    responses_coded$code_score <- rep(NA_real_, nrow(responses_coded))
  }

  if (prepare) {
    tryCatch(
      error = function(cnd) {
        cli::cli_alert_danger("Preparation could not be completed. Returning coded data frame.",
                              wrap = TRUE)

        # Default return
        return(responses_coded)
      },
      responses_coded %>%
        tidyr::unnest(value, keep_empty = TRUE) %>%
        dplyr::semi_join(pcs_variables, by = dplyr::join_by("unit_key", "variable_id")) %>%
        dplyr::left_join(pcs_variables %>%
                           dplyr::select(-variable_source_processing),
                         by = dplyr::join_by("unit_key", "variable_id")) %>%
        dplyr::left_join(pcs_codes %>% dplyr::select(unit_key, variable_id, code_id, code_type),
                         by = dplyr::join_by("unit_key", "variable_id", "code_id")) %>%
        dplyr::relocate(
          dplyr::any_of(c("variable_source_type")),
          .after = c("variable_id")
        ) %>%
        dplyr::relocate(
          dplyr::any_of(c("code_id",
                          "code_score",
                          "code_status",
                          "code_type")),
          .after = c("value")
        ),
      finally = cli::cli_text("Time finished: {Sys.time()}")
    )
  } else {
    finish_time <- Sys.time()
    cli::cli_text("Time finished: {Sys.time()}")

    return(responses_coded)
  }
}

empty_coded_responses <- function(responses, prepare = FALSE) {
  response_cols <- c(
    "file", "group_id", "login_name", "login_code", "booklet_id",
    "unit_key", "unit_alias"
  )

  out <-
    responses %>%
    dplyr::slice(0) %>%
    dplyr::select(dplyr::any_of(response_cols))

  missing_response_cols <- setdiff(response_cols, names(out))
  for (col in missing_response_cols) {
    out[[col]] <- character()
  }

  out$variable_id <- character()
  out$value <- list()
  out$code_id <- integer()
  out$code_score <- double()
  out$code_status <- character()
  out$coding_from_not_reached <- logical()

  if (prepare) {
    out$variable_source_type <- character()
    out$code_type <- character()
  }

  out
}
