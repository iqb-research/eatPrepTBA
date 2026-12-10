local_settings_failure_api <- function(.env = parent.frame()) {
  profile_url <- "https://example.test/settings-profile"
  vocabulary_url <- "https://example.test/settings-vocabulary"
  concept_id <- paste0(vocabulary_url, "/guide")
  state <- list2env(list(failed_ws = integer(), profiles = TRUE, requests = character()),
                   parent = emptyenv())
  workspace <- fake_studio_workspace(login = fake_studio_login(base_req = function(method, endpoint, ...) {
    httr2::request(paste0("https://studio.example.test/", paste(endpoint, collapse = "/")))
  }))
  workspace@ws_id <- c(1, 2)
  workspace@ws_label <- c("One", "Two")
  entry <- list(id = "guide", label = "Leitidee", value = list(list(id = concept_id, label = "Saved")))
  profile <- list(profileId = profile_url, order = 0L, entries = list(entry))
  httr2::local_mocked_responses(function(req) {
    url <- httr2::req_get_url(req)
    state$requests <- c(state$requests, url)
    if (url %in% paste0("https://studio.example.test/workspaces/", state$failed_ws)) {
      return(httr2::response(status_code = 503L, url = url))
    }
    body <- if (url == profile_url) {
      list(entries = list(list(id = "guide", label = "Leitidee", type = "vocabulary",
                              parameters = list(url = vocabulary_url))))
    } else if (url == paste0(vocabulary_url, "/index.json")) {
      list(hasTopConcept = list(list(id = concept_id, prefLabel = list(de = "Daten und Zufall"),
                                    notation = list("5"))))
    } else if (grepl("/units/properties$", url)) {
      list(list(id = 10L, key = "U1", name = "Unit", groupName = "Group", state = "draft",
                metadata = if (state$profiles) list(profiles = list(profile),
                  items = list(list(id = "I1", profiles = list(profile)))) else list()))
    } else if (grepl("/workspaces/[12]$", url)) {
      list(id = as.integer(sub(".*/", "", url)), settings = if (state$profiles) {
        list(unitMDProfile = profile_url, itemMDProfile = profile_url)
      } else list(defaultEditor = "editor"))
    } else if (endsWith(url, "/workspace-groups/10")) {
      list(id = 10L, settings = list(states = list(list(id = "draft", label = "Draft", color = "#fff"))))
    } else stop(paste("Unexpected synthetic request", url))
    httr2::response_json(body = body, url = url)
  }, env = .env)
  list(workspace = workspace, state = state)
}

test_that("failed workspace settings cannot replace exported values with a partial snapshot", {
  fixture <- local_settings_failure_api()
  previous <- add_metadata(get_units(fixture$workspace))
  expect_identical(vapply(previous$unit_metadata, function(x) x$Leitidee, character(1)),
                   rep("5 Daten und Zufall", 2L))
  before <- serialize(previous, NULL)
  fixture$state$failed_ws <- 2L
  for (cached in list(NULL, previous)) {
    result <- previous
    fixture$state$requests <- character()
    expect_error(result <- get_units(fixture$workspace, units = cached),
                 "2", class = "studio_settings_unavailable")
    expect_identical(serialize(result, NULL), before)
    expect_identical(fixture$state$requests, paste0("https://studio.example.test/workspaces/", 1:2))
  }
  expect_identical(serialize(previous, NULL), before)
  fixture$state$failed_ws <- integer()
  recovered <- add_metadata(get_units(fixture$workspace, units = previous))
  expect_identical(recovered$unit_metadata, previous$unit_metadata)
  expect_identical(recovered$item_metadata, previous$item_metadata)
})

test_that("successful settings without metadata profiles are not mistaken for request failure", {
  fixture <- local_settings_failure_api()
  fixture$state$profiles <- FALSE
  settings <- get_settings(fixture$workspace)
  expect_identical(settings$default_editor, rep("editor", 2L))
  units <- get_units(fixture$workspace)
  expect_true(attr(units, "metadata_snapshot")$complete)
  expect_length(attr(units, "metadata_snapshot")$profiles, 0L)
  expect_no_error(add_metadata(units))
})
