test_that("get_units preserves manual annotations and confirms saved notations across cache retries", {
  vocabulary_url <- "https://w3id.org/iqb/v51/im"
  concept_ids <- paste0(vocabulary_url, c("/z4s", "/z6d"))
  concept_label <- "Leitidee Daten und Zufall"
  numbered_display <- paste("5:", concept_label)
  competence_url <- "https://w3id.org/iqb/v41/k1"
  competence_id <- paste0(competence_url, "/a9r")
  competence_label <- "Sachkompetenz"
  competence_notation <- "S "
  published_competence_notation <- competence_notation
  manual_annotation <- "  4 \t"
  hidden_annotation <- "  Eigener Hinweis  "
  annotation_only_display <- "  5 "
  external_annotation <- "  IV \t"
  vocabulary_available <- TRUE

  german_text <- function(text) list(list(lang = "de", value = text))
  vocabulary_profile <- function(profile_id, annotation, display = NULL, id = concept_ids[1],
                                 label = concept_label, field = "Leitidee") {
    entry <- list(
      id = "iqb_competence",
      label = german_text(field),
      value = list(list(
        id = id,
        label = german_text(label),
        annotation = german_text(annotation)
      ))
    )
    if (!is.null(display)) {
      entry$valueAsText <- german_text(display)
    }
    list(profileId = profile_id, order = 0L, entries = list(entry))
  }
  unit <- list(
    id = 10L, key = "U1", name = "Unit 1", groupName = "Group A", state = 1L,
    lastChangedDefinition = "2026-01-01T00:00:00Z",
    lastChangedScheme = "2026-01-01T00:00:00Z",
    lastChangedMetadata = "2026-01-01T00:00:00Z",
    metadata = list(
      profiles = list(vocabulary_profile("unit-profile", manual_annotation)),
      items = list(
        list(id = "item-1", profiles = list(vocabulary_profile("item-profile", "5", numbered_display))),
        list(id = "item-2", profiles = list(vocabulary_profile("item-profile", annotation_only_display, "5"))),
        list(id = "item-3", profiles = list(vocabulary_profile(
          "item-profile", external_annotation, id = "https://example.org/concepts/1"
        ))),
        list(id = "item-4", profiles = list(vocabulary_profile(
          "item-profile", hidden_annotation, competence_label,
          id = competence_id, label = competence_label, field = "Kompetenzbereich"
        ))),
        list(id = "item-5", profiles = list(vocabulary_profile(
          "item-profile", manual_annotation, trimws(paste(manual_annotation, concept_label))
        ))),
        list(id = "item-6", profiles = list(vocabulary_profile(
          "item-profile", competence_notation,
          id = competence_id, label = competence_label, field = "Kompetenzbereich"
        )))
      )
    )
  )

  testthat::local_mocked_bindings(
    get_settings = function(workspace) {
      tibble::tibble(
        ws_id = 1L, ws_label = "Workspace 1", wsg_id = 10L, wsg_label = "Workspace Group",
        states = list(tibble::tibble(state_id = 1L, state_label = "Open", state_color = "#fff"))
      )
    },
    prepare_profile_list = function(url, timeout = NULL) {
      if (!vocabulary_available) {
        stop("Vocabulary unavailable")
      }
      if (url == competence_url) {
        return(tibble::tibble(id = competence_id, notation = published_competence_notation, prefLabel.de = competence_label))
      }
      tibble::tibble(
        id = concept_ids,
        notation = c("5", "4"),
        prefLabel.de = c(concept_label, "Leitidee Raum und Form")
      )
    },
    .package = "eatPrepTBA"
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) list(unit),
    .package = "httr2"
  )

  workspace <- fake_studio_workspace(fake_studio_login(app_version = "23.0.1"))
  units <- get_units(workspace)
  expect_identical(units$unit_profiles[[1]]$value_text, manual_annotation)
  expect_identical(units$unit_profiles[[1]]$value_is_annotation, TRUE)
  expect_identical(
    units$items_profiles[[1]]$value_text,
    c(numbered_display, annotation_only_display, external_annotation,
      hidden_annotation, manual_annotation, paste("S", competence_label))
  )
  expect_identical(units$items_profiles[[1]]$value_is_annotation, c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(units$items_profiles[[1]]$value_resolved_notation,
                   c("5", NA_character_, NA_character_, NA_character_, NA_character_, "S"))

  legacy <- units
  legacy$items_profiles[[1]]$value_annotation_label <- NULL
  legacy$items_profiles[[1]]$value_is_annotation <- NULL
  legacy$items_profiles[[1]]$value_resolved_notation <- NULL
  legacy$items_profiles[[1]]$value_text[1L] <- "5"
  restored <- get_units(workspace, units = legacy)
  expect_identical(restored$items_profiles, units$items_profiles)

  legacy_with_flags <- units
  legacy_with_flags$items_profiles[[1]]$value_resolved_notation <- NULL
  legacy_with_flags$items_profiles[[1]]$value_text[4:5] <- c("S Sachkompetenz", paste("5", concept_label))
  legacy_with_flags$items_profiles[[1]]$value_is_annotation[4:5] <- FALSE
  restored_flags <- get_units(workspace, units = legacy_with_flags)
  expect_identical(restored_flags$items_profiles, units$items_profiles)

  vocabulary_available <- FALSE
  offline <- get_units(workspace)
  expect_identical(offline$unit_profiles[[1]]$value_text, manual_annotation)
  expect_identical(
    offline$items_profiles[[1]]$value_text[2:6],
    c(annotation_only_display, external_annotation, hidden_annotation, manual_annotation, competence_notation)
  )

  vocabulary_available <- TRUE
  unit$metadata <- NULL
  retried <- get_units(workspace, units = offline)
  profile_values <- c("value_text", "value_is_annotation", "value_resolved_notation")
  expect_identical(retried$unit_profiles[[1]][profile_values], units$unit_profiles[[1]][profile_values])
  expect_identical(retried$items_profiles[[1]][profile_values], units$items_profiles[[1]][profile_values])

  cached <- get_units(workspace, units = retried)
  expect_identical(cached$unit_profiles, retried$unit_profiles)
  expect_identical(cached$items_profiles, retried$items_profiles)

  published_competence_notation <- "K"
  renumbered <- get_units(workspace, units = cached)
  expect_identical(renumbered$items_profiles[[1]]$value_text[4:6],
                   c(hidden_annotation, manual_annotation, paste("K", competence_label)))
  expect_identical(renumbered$items_profiles[[1]]$value_resolved_notation[6L], "K")

  published_competence_notation <- "K A"
  renumbered$items_profiles[[1]]$value_text[6L] <- paste("K A", competence_label)
  already_numbered <- get_units(workspace, units = renumbered)
  expect_identical(already_numbered$items_profiles[[1]]$value_text[6L], paste("K A", competence_label))

  published_competence_notation <- "K"
  shortened <- get_units(workspace, units = already_numbered)
  expect_identical(shortened$items_profiles[[1]]$value_text[6L], paste("K", competence_label))
})
