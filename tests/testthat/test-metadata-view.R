test_that("compact metadata preserve row-bound originals and can reveal them again", {
  units <- export_fixture()
  units <- resolve_metadata_profiles(units, attr(units, "metadata_snapshot"))
  before <- serialize(units, NULL)
  compact <- metadata_project_profiles(units, FALSE)
  unit_fields <- c("profile_id", "profile_is_current", "profile_order", "profile_name", "value_id", "value_text")
  expect_named(compact$unit_profiles[[1L]], unit_fields)
  expect_named(compact$items_profiles[[1L]], c("item_no", unit_fields))
  expect_false(attr(compact$unit_profiles[[1L]], "metadata_details"))
  expect_identical(compact$unit_profiles[[1L]]$value_text, "5 Bekannt")
  expect_identical(compact$metadata_original[[1L]]$unit_profiles$value_saved_label, "Alt")
  expect_identical(serialize(units, NULL), before)
  full <- metadata_project_profiles(compact, TRUE)
  expect_identical(full$unit_profiles, units$unit_profiles)
  expect_identical(full$items_profiles, units$items_profiles)
  expect_identical(full$items_list, units$items_list)
  expect_null(attr(full$unit_profiles[[1L]], "metadata_details"))
  expect_named(full$metadata_original[[1L]], c("version", "ws_id", "unit_id", "unit_profiles", "items_profiles", "items_list"))
  full$unit_profiles[[1L]]$value_text <- "6 New current title"
  updated <- metadata_project_profiles(full, FALSE)
  expect_identical(updated$unit_profiles[[1L]]$value_text, "6 New current title")
  expect_identical(updated$metadata_original[[1L]]$unit_profiles$value_text, "6 New current title")
})

test_that("original records survive filtering, reordering, serialization and mixed legacy rows", {
  first <- metadata_project_profiles(export_fixture(), FALSE)
  second <- export_fixture()
  second$ws_id <- 2L
  second <- metadata_project_profiles(second, FALSE)
  combined <- dplyr::bind_rows(first, second)
  reordered <- combined[c(2L, 1L, 2L), ]
  restored <- metadata_restore_profiles(unserialize(serialize(reordered, NULL)))
  expect_identical(restored$ws_id, c(2L, 1L, 2L))
  expect_identical(vapply(restored$metadata_original, function(record) record$ws_id, integer(1)), restored$ws_id)
  expect_true(all(vapply(restored$unit_profiles, function(profile) "value_source" %in% names(profile), logical(1))))
  legacy <- export_fixture()
  legacy$ws_id <- 3L
  mixed <- metadata_restore_profiles(dplyr::bind_rows(first, legacy))
  expect_identical(mixed$unit_profiles[[2L]], legacy$unit_profiles[[1L]])
  expect_null(mixed$metadata_original[[2L]])
  exported_shape <- dplyr::select(first, -unit_profiles, -items_profiles, -items_list)
  restored_export <- metadata_restore_profiles(exported_shape)
  expect_identical(restored_export$items_list, first$items_list)
  expect_true("value_source" %in% names(restored_export$unit_profiles[[1L]]))
  empty <- metadata_project_profiles(first[0, ], FALSE)
  expect_length(empty$metadata_original, 0L)
  expect_length(empty$unit_profiles, 0L)
  deferred <- tibble::tibble(ws_id = 1L, unit_id = 1L, unit_metadata = list(list(items = list())))
  expect_identical(metadata_restore_profiles(deferred), deferred)
})

test_that("compact views cannot silently substitute for lost or mismatched originals", {
  compact <- metadata_project_profiles(export_fixture(), FALSE)
  lost <- dplyr::select(compact, -metadata_original)
  expect_error(metadata_restore_profiles(lost), class = "metadata_original_missing")
  expect_error(metadata_project_profiles(lost, TRUE), class = "metadata_original_missing")
  wrong <- compact
  wrong$metadata_original[[1L]]$ws_id <- 2L
  expect_error(metadata_restore_profiles(wrong), class = "metadata_original_invalid")
  wrong <- compact
  wrong$metadata_original[[1L]]$version <- 2L
  expect_error(metadata_restore_profiles(wrong), class = "metadata_original_invalid")
  wrong <- compact
  wrong$metadata_original[[1L]]$items_list <- NULL
  expect_error(metadata_restore_profiles(wrong), class = "metadata_original_invalid")
  wrong <- compact
  wrong$metadata_original[[1L]]$unit_profiles <- compact$unit_profiles[[1L]]
  expect_error(metadata_restore_profiles(wrong), class = "metadata_original_invalid")
  attr(wrong$metadata_original[[1L]]$unit_profiles, "metadata_details") <- NULL
  expect_error(metadata_restore_profiles(wrong), class = "metadata_original_invalid")
  wrong <- compact
  wrong$metadata_original[[1L]]$unit_profiles$value_source <- list(NULL)
  expect_error(metadata_restore_profiles(wrong), class = "metadata_original_invalid")
})
