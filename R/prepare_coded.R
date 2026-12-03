#' Prepares codes
#'
#' @param responses Tibble. Responses retrieved from the IQB Testcenter via [get_responses()] or from an extracted csv and read via [read_responses()]. It can be used for data gathered by the StarS player.
#' @param unnest_value Logical. The default expands each value into character
#'   rows. Set to `FALSE` for [join_design_responses()] to keep one row per
#'   response record and preserve scalar, array and null values in a list-column.
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Unpacks the response records stored in the Testcenter report's `coded` column.
#'
#' @return A tibble.
#'
#' @export
prepare_coded <- function(responses, unnest_value = TRUE) {
  checkmate::assert_tibble(responses)
  checkmate::assert_flag(unnest_value)
  assert_cols(responses, "coded", "responses")

  if (unnest_value) {
    responses$coded <- purrr::map(responses$coded, function(x) {
      if (is.null(x) || is.na(x)) return(tibble::tibble(id = NA))
      resp <- tibble::as_tibble(jsonlite::parse_json(x, simplifyVector = TRUE))
      if (tibble::has_name(resp, "value")) resp$value <- purrr::map(resp$value, as.list)
      resp
    }, .progress = TRUE)
    responses <- responses %>%
      tidyr::unnest(coded) %>%
      tidyr::unnest(value) %>%
      dplyr::mutate(value = purrr::map_chr(value, as.character))
  } else {
    responses$coded <- purrr::map(responses$coded, function(x) {
      if (is.null(x) || is.na(x)) return(list(list(id = NA_character_)))
      as_record_list(jsonlite::parse_json(x, simplifyVector = FALSE))
    }, .progress = TRUE)
    responses <- tidyr::unnest_longer(responses, coded, simplify = FALSE)
    if (!nrow(responses)) {
      return(dplyr::mutate(responses, coded = NULL, variable_id = character(), value = list()))
    }
    responses <- responses %>%
      tidyr::hoist(coded, value = "value", .simplify = FALSE) %>%
      tidyr::unnest_wider(dplyr::any_of("coded"))
  }

  responses %>%
    dplyr::rename(dplyr::any_of(c(
      "variable_id" = "id",
      "code_id" = "code",
      "code_score" = "score",
      "code_status" = "status"
    )))
}
