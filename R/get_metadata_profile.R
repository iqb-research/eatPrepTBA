# Field definitions survive missing concepts; they are independent of vocabulary rows.
empty_metadata_fields <- function() {
  tibble::tibble(
    profile_entry_id = character(), profile_name = character(),
    profile_label = character(), profile_type = character(), multiple = logical(),
    vocabulary_url = character()
  )
}

canonical_vocabulary_url <- function(url) {
  url <- trimws(as.character(url), whitespace = "[\\h\\v]")
  url[!is.na(url) & !nzchar(url)] <- NA_character_
  present <- which(!is.na(url))
  distinct <- unique(url[present])
  normalized <- vapply(distinct, function(value) {
    tryCatch({
      # Work on the encoded path: query parameters, fragments and escaped path
      # separators must retain their meaning when removing the publication file.
      path <- curl::curl_parse_url(value, decode = FALSE)$path
      path <- sub("/index\\.json$", "", sub("/+$", "", path))
      curl::curl_modify_url(value, path = I(path))
    }, error = function(cnd) {
      metadata_invalid("Invalid vocabulary URL.", resource = value, parent = cnd)
    })
  }, character(1), USE.NAMES = FALSE)
  url[present] <- normalized[match(url[present], distinct)]
  url
}

metadata_invalid <- function(message, resource = NULL, parent = NULL) {
  rlang::abort(message, class = "metadata_invalid", resource = resource, parent = parent)
}

# Published resource scalars have stricter types than legacy Studio raw values.
# JSON null can mean an omitted optional value; arrays and objects cannot.
metadata_resource_scalar <- function(value, type, field, resource = NULL, default = NA_character_) {
  if (is.null(value)) return(default)
  if (typeof(value) != type || length(value) != 1L || is.na(value)) {
    metadata_invalid(paste0("Metadata resource '", field, "' must be one ", type, " value."), resource)
  }
  value
}

metadata_profile_label <- function(label, resource = NULL) {
  if (is.null(label) || is.character(label)) {
    return(metadata_resource_scalar(label, "character", "field.label", resource))
  }
  if (!is.list(label)) metadata_invalid("Metadata field labels must be text or translated text objects.", resource)
  translations <- if ("value" %in% names(label)) list(label) else label
  for (translation in translations) {
    if (!is.list(translation)) metadata_invalid("Invalid metadata field label translation.", resource)
    metadata_resource_scalar(translation[["value"]], "character", "field.label.value", resource)
    metadata_resource_scalar(translation[["lang"]], "character", "field.label.lang", resource)
  }
  read_text_value(label)
}

parse_metadata_fields <- function(profile, resource = NULL) {
  if (!is.list(profile) || is.null(names(profile)) ||
      !any(c("groups", "entries") %in% names(profile))) {
    metadata_invalid("The metadata profile must contain groups or entries.", resource)
  }
  entries <- list()
  visit <- function(node) {
    if (!is.list(node)) metadata_invalid("Invalid metadata profile group.", resource)
    if (!is.null(node$entries)) {
      if (!is.list(node$entries) || !is.null(names(node$entries))) {
        metadata_invalid("Metadata profile entries must be an array.", resource)
      }
      entries <<- c(entries, node$entries)
    }
    if (!is.null(node$groups)) {
      if (!is.list(node$groups) || !is.null(names(node$groups))) {
        metadata_invalid("Metadata profile groups must be an array.", resource)
      }
      lapply(node$groups, visit)
    }
    invisible(NULL)
  }
  visit(profile)
  if (!length(entries)) return(empty_metadata_fields())
  fields <- lapply(entries, function(entry) {
    if (!is.list(entry)) metadata_invalid("Invalid metadata profile entry.", resource)
    id <- metadata_resource_scalar(entry[["id"]], "character", "field.id", resource)
    type <- tolower(metadata_resource_scalar(entry[["type"]], "character", "field.type", resource))
    if (is.na(id) || !nzchar(trimws(id)) || is.na(type) || !nzchar(type)) {
      metadata_invalid("Every metadata field needs a stable id and type.", resource)
    }
    label <- metadata_profile_label(entry[["label"]], resource)
    if (is.na(label) || !nzchar(trimws(label))) label <- id
    parameters <- entry[["parameters"]]
    if (!is.null(parameters) && (!is.list(parameters) || (length(parameters) && is.null(names(parameters))))) {
      metadata_invalid("Metadata field parameters must be an object.", resource)
    }
    multiple <- metadata_resource_scalar(parameters[["allowMultipleValues"]], "logical",
                                          "allowMultipleValues", resource, default = FALSE)
    url <- canonical_vocabulary_url(metadata_resource_scalar(parameters[["url"]], "character",
                                                               "parameters.url", resource))
    if (type == "vocabulary" && is.na(url)) {
      metadata_invalid(paste0("Vocabulary field '", id, "' has no vocabulary URL."), resource)
    }
    tibble::tibble(
      profile_entry_id = id, profile_name = clean_profile_name(label, id),
      profile_label = label, profile_type = type, multiple = multiple,
      vocabulary_url = if (type == "vocabulary") url else NA_character_
    )
  })
  fields <- dplyr::bind_rows(fields)
  if (anyDuplicated(fields$profile_entry_id)) {
    metadata_invalid("Metadata profile field IDs must be unique.", resource)
  }
  fields
}

read_metadata_fields <- function(url) {
  parse_metadata_fields(read_metadata_json(url), resource = url)
}

empty_metadata_vocabulary <- function() {
  tibble::tibble(id = character(), label = character(), notations = list())
}

metadata_vocabulary_label <- function(concept, resource = NULL) {
  scalar_label <- function(value) {
    if (is.null(value) || !length(value)) return(NA_character_)
    if (is.list(value) && is.null(names(value)) && length(value) == 1L) {
      value <- value[[1L]]
    }
    if (!is.character(value) || length(value) != 1L) {
      metadata_invalid("Vocabulary labels must be text or a single text value.", resource)
    }
    value <- trimws(value, whitespace = "[\\h\\v]")
    if (is.na(value) || !nzchar(value)) NA_character_ else value
  }
  labels <- concept[["prefLabel"]]
  if (is.null(labels) || !length(labels)) return(scalar_label(concept[["prefLabel.de"]]))
  if (!is.list(labels) || is.null(names(labels)) || anyNA(names(labels)) ||
      any(!nzchar(names(labels))) || anyDuplicated(names(labels))) {
    metadata_invalid("Vocabulary prefLabel must be an object with unique language names.", resource)
  }
  # Validate every language before choosing one; invalid data must not depend on
  # whether it happens to be the currently preferred display language.
  labels <- vapply(labels, scalar_label, character(1))
  if ("de" %in% names(labels) && !is.na(labels[["de"]])) return(labels[["de"]])
  labels <- labels[!is.na(labels)]
  if (length(labels)) labels[[1L]] else NA_character_
}

metadata_vocabulary_notations <- function(value, resource = NULL) {
  if (is.null(value)) return(character())
  # Publications may use numeric legacy codes, but objects, booleans and
  # nested arrays are not codes and must never become controlled displays.
  valid_values <- function(x) {
    is.null(names(x)) && typeof(x) %in% c("character", "integer", "double") &&
      !anyNA(x) && (is.character(x) || all(is.finite(x)))
  }
  valid <- if (is.list(value)) {
    is.null(names(value)) && all(vapply(value, function(x) length(x) == 1L && valid_values(x), logical(1)))
  } else valid_values(value)
  if (!valid) {
    metadata_invalid("Vocabulary notation must be text, a finite number, or a flat array of these values.", resource)
  }
  values <- trimws(as.character(unlist(value, use.names = FALSE)), whitespace = "[\\h\\v]")
  unique(values[nzchar(values)])
}

parse_metadata_vocabulary <- function(document, resource = NULL) {
  if (!is.list(document) || !"hasTopConcept" %in% names(document) ||
      !is.list(document$hasTopConcept) || !is.null(names(document$hasTopConcept))) {
    metadata_invalid("The vocabulary must contain a hasTopConcept array.", resource)
  }
  rows <- list()
  visit <- function(concepts) {
    if (!is.list(concepts) || !is.null(names(concepts))) {
      metadata_invalid("Vocabulary children must be an array.", resource)
    }
    for (concept in concepts) {
      if (!is.list(concept)) metadata_invalid("Invalid vocabulary concept.", resource)
      id <- metadata_resource_scalar(concept[["id"]], "character", "concept.id", resource)
      if (is.na(id) || !nzchar(trimws(id))) {
        metadata_invalid("Every vocabulary concept needs an id.", resource)
      }
      label <- metadata_vocabulary_label(concept, resource)
      notations <- metadata_vocabulary_notations(concept[["notation"]], resource)
      rows[[length(rows) + 1L]] <<- tibble::tibble(id = id, label = label, notations = list(notations))
      if (!is.null(concept$narrower)) visit(concept$narrower)
    }
  }
  visit(document$hasTopConcept)
  if (!length(rows)) return(empty_metadata_vocabulary())
  vocabulary <- dplyr::bind_rows(rows)
  indices <- split(seq_len(nrow(vocabulary)), factor(vocabulary$id, levels = unique(vocabulary$id)))
  dplyr::bind_rows(lapply(indices, function(index) {
    labels <- unique(vocabulary$label[index])
    labels <- labels[!is.na(labels)]
    if (length(labels) > 1L) {
      metadata_invalid(paste0("Conflicting labels for vocabulary concept '", vocabulary$id[index[1L]], "'."), resource)
    }
    tibble::tibble(
      id = vocabulary$id[index[1L]], label = if (length(labels)) labels[[1L]] else NA_character_,
      notations = list(unique(unlist(vocabulary$notations[index], use.names = FALSE)))
    )
  }))
}

read_metadata_vocabulary <- function(url, timeout = 10) {
  url <- canonical_vocabulary_url(url)
  publication_url <- httr2::req_get_url(httr2::req_url_path_append(httr2::request(url), "index.json"))
  parse_metadata_vocabulary(read_metadata_json(publication_url, timeout = timeout), resource = url)
}

# Compatibility helpers; production resolution uses normalized snapshot tables.
narrow_profile_list <- function(x) {
  vocabulary <- parse_metadata_vocabulary(list(hasTopConcept = x))
  tibble::tibble(
    id = vocabulary$id, prefLabel.de = vocabulary$label,
    notation = vapply(vocabulary$notations, function(x) if (length(x)) x[[1L]] else NA_character_, character(1)),
    notations = vocabulary$notations
  )
}

prepare_profile_list <- function(url, timeout = 10) {
  if (is.na(url)) {
    return(tibble::tibble(id = NA_character_, prefLabel.de = NA_character_,
                          notation = NA_character_, notations = list(character())))
  }
  vocabulary <- read_metadata_vocabulary(url, timeout = if (is.null(timeout)) 10 else timeout)
  tibble::tibble(
    id = vocabulary$id, prefLabel.de = vocabulary$label,
    notation = vapply(vocabulary$notations, function(x) if (length(x)) x[[1L]] else NA_character_, character(1)),
    notations = vocabulary$notations
  )
}

#' Read a metadata profile and its controlled values
#' @param url URL of the metadata profile.
#' @return A tibble with field definitions and a nested data column.
#' @keywords internal
get_metadata_profile <- function(url) {
  fields <- read_metadata_fields(url)
  urls <- unique(stats::na.omit(fields$vocabulary_url))
  vocabularies <- stats::setNames(lapply(urls, read_metadata_vocabulary), urls)
  fields$data <- lapply(seq_len(nrow(fields)), function(i) {
    vocabulary <- vocabularies[[fields$vocabulary_url[i]]]
    if (is.null(vocabulary)) {
      return(tibble::tibble(value_id = NA_character_, value_label = factor(NA_character_), value_notation = NA_character_))
    }
    values <- metadata_concept_values(vocabulary$label, vocabulary$notations, fields$profile_name[i])
    tibble::tibble(value_id = vocabulary$id,
                   value_label = factor(values$value_text, levels = unique(values$value_text)),
                   value_notation = values$value_notation)
  })
  fields
}
