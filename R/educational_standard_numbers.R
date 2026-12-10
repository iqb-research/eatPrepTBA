is_educational_standard_field <- function(profile_name) {
  pattern <- stringr::regex("(^|_)(Bildungsstandards?|educational_standards?)(_|$)", ignore_case = TRUE)
  !is.na(profile_name) & stringr::str_detect(profile_name, pattern)
}

educational_standard_number <- function(text) {
  number <- stringr::str_extract(
    trimws(text),
    "^(?:\\{[[:alnum:]._-]+\\}|[0-9]+(?:\\.[0-9]+)*[[:alpha:]]?)(?=[.:]?(?:\\s|$))"
  )
  stringr::str_remove_all(number, "[{}]")
}
