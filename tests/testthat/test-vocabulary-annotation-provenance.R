test_that("get_units preserves manual numeric annotations and resolves split notations on retry", {
  vocabulary_url <- "https://w3id.org/iqb/v51/im"
  concept_ids <- paste0(vocabulary_url, c("/z4s", "/z6d"))
  concept_label <- "Leitidee Daten und Zufall"
  manual_annotation <- "  4 \t"
  annotation_only_display <- "  5 "
  external_annotation <- "  IV \t"
  vocabulary_available <- TRUE

  german_text <- function(text) list(list(lang = "de", value = text))
  leitidee_profile <- function(profile_id, annotation, display = NULL, concept_id = concept_ids[1]) {
    entry <- list(
      id = "iqb_competence",
      label = german_text("Leitidee"),
      value = list(list(
        id = concept_id,
        label = german_text(concept_label),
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
      profiles = list(leitidee_profile("unit-profile", manual_annotation)),
      items = list(
        list(id = "item-1", profiles = list(leitidee_profile("item-profile", "5"))),
        list(id = "item-2", profiles = list(leitidee_profile("item-profile", annotation_only_display, "5"))),
        list(id = "item-3", profiles = list(leitidee_profile(
          "item-profile", external_annotation, concept_id = "https://example.org/concepts/1"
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

  workspace <- fake_studio_workspace()
  units <- get_units(workspace)
  expect_identical(units$unit_profiles[[1]]$value_text, manual_annotation)
  expect_identical(units$unit_profiles[[1]]$value_is_annotation, TRUE)
  expect_identical(
    units$items_profiles[[1]]$value_text,
    c(paste("5", concept_label), annotation_only_display, external_annotation)
  )
  expect_identical(units$items_profiles[[1]]$value_is_annotation, c(FALSE, TRUE, TRUE))

  legacy <- units
  legacy$items_profiles[[1]]$value_annotation_label <- NULL
  legacy$items_profiles[[1]]$value_is_annotation <- NULL
  legacy$items_profiles[[1]]$value_text[1L] <- "5"
  restored <- get_units(workspace, units = legacy)
  expect_identical(restored$items_profiles, units$items_profiles)

  vocabulary_available <- FALSE
  offline <- get_units(workspace)
  expect_identical(offline$unit_profiles[[1]]$value_text, manual_annotation)
  expect_identical(offline$items_profiles[[1]]$value_text[2:3], c(annotation_only_display, external_annotation))

  vocabulary_available <- TRUE
  unit$metadata <- NULL
  retried <- get_units(workspace, units = offline)
  profile_values <- c("value_text", "value_is_annotation")
  expect_identical(retried$unit_profiles[[1]][profile_values], units$unit_profiles[[1]][profile_values])
  expect_identical(retried$items_profiles[[1]][profile_values], units$items_profiles[[1]][profile_values])
})
