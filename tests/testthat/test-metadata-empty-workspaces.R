local_empty_workspace_units <- function(status = "ready", defined_status = status, .env = parent.frame()) {
  unit <- list(id = 10L, key = "U10", name = "Unit", groupName = "Group", metadata = list())
  if (!is.null(status)) unit$state <- status
  states <- if (is.null(defined_status)) tibble::tibble(state_id = NA) else {
    tibble::tibble(state_id = defined_status, state_label = "Open", state_color = "#fff")
  }
  settings <- tibble::tibble(
    ws_id = c(1, 2), ws_label = c("Empty", "Populated"), wsg_id = 10L, wsg_label = "Group",
    states = rep(list(states), 2L)
  )
  state <- list2env(list(units = list(`1` = list(), `2` = list(unit))), parent = emptyenv())
  testthat::local_mocked_bindings(
    get_settings = function(workspace) settings[settings$ws_id %in% workspace@ws_id, ],
    read_metadata_json = function(...) stop("No metadata resource is needed"),
    .package = "eatPrepTBA", .env = .env
  )
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) req,
    resp_body_json = function(resp, ...) state$units[[as.character(resp$endpoint[2L])]],
    .package = "httr2", .env = .env
  )
  state
}

test_that("an empty workspace does not impose a type on populated status IDs", {
  for (status in list("ready", 42L)) {
    local_empty_workspace_units(status)
    for (ids in list(c(1, 2), c(2, 1))) {
      workspace <- fake_studio_workspace()
      workspace@ws_id <- ids
      workspace@ws_label <- c("Empty", "Populated")[match(ids, c(1, 2))]
      units <- get_units(workspace, metadata = FALSE)
      expect_identical(units$unit_id, 10L)
      expect_identical(units$ws_id, 2)
      expect_identical(units$state_id, status)
      expect_identical(units$state_label, "Open")
    }
  }
})

test_that("missing unit statuses work with textual numeric and absent status definitions", {
  for (defined_status in list("ready", 42L, NULL)) {
    local_empty_workspace_units(status = NULL, defined_status = defined_status)
    for (ids in list(c(1, 2), 2)) {
      workspace <- fake_studio_workspace()
      workspace@ws_id <- ids
      workspace@ws_label <- c("Empty", "Populated")[match(ids, c(1, 2))]
      units <- get_units(workspace, metadata = FALSE)
      expect_identical(units$unit_id, 10L)
      expect_identical(length(units$state_id), 1L)
      expect_true(is.na(units$state_id))
      if (!is.null(defined_status)) expect_true(is.na(units$state_label))
    }
  }
})

test_that("entirely empty workspaces retain a valid zero row result for each status type", {
  for (defined_status in list("ready", 42L, NULL)) {
    state <- local_empty_workspace_units(status = NULL, defined_status = defined_status)
    state$units[["2"]] <- list()
    workspace <- fake_studio_workspace()
    workspace@ws_id <- c(1, 2)
    workspace@ws_label <- c("Empty", "Also empty")
    units <- get_units(workspace)
    expect_identical(nrow(units), 0L)
    expect_true("state_id" %in% names(units))
    expect_identical(units$metadata_original, list())
    expect_identical(nrow(add_metadata(units)), 0L)
  }
})
