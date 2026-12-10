test_that("current profile selection respects all group boundaries and hidden rows", {
  rows <- tibble::tibble(
    workspace = c("a:b", "a:b", "a", "a", "a", "a", NA, NA, NA, NA),
    unit = c("c", "c", "b:c", "b:c", "b:c", "b:c", "u", "u", "u", "u"),
    item_no = c(1L, 1L, 1L, 1L, 2L, 2L, 1L, 1L, 2L, 2L),
    expected = c(rep("selected", 6L), NA, NA, "selected", "selected"),
    profile_id = c("selected", "old", "other", "old", "selected", "other",
                   NA, NA, NA, NA),
    profile_order = c(0L, 1L, 0L, 1L, -1L, 0L, 0L, 0L, 0L, 0L),
    profile_is_current = c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE),
    value = seq_len(10L)
  )
  out <- filter_current_metadata_profiles(rows, "expected", c("workspace", "unit", "item_no"))
  # Matching visible profile wins over stale flags; an expected profile with
  # different IDs is not substituted, even when its matching row is hidden.
  # With no usable IDs, the legacy current flag or all visible rows remain valid.
  expect_identical(out$value, c(1L, 8L, 9L, 10L))
  expect_identical(names(out), names(rows))
  expect_identical(out, rows[c(1L, 8L, 9L, 10L), ])
  expect_identical(filter_current_metadata_profiles(rows[0, ], "expected", "item_no"), rows[0, ])
  expect_error(filter_current_metadata_profiles(rows[setdiff(names(rows), "expected")], "expected", "item_no"))
})

test_that("export splitting retains unit order and empty metadata scopes", {
  units <- export_fixture()
  units <- units[rep(1L, 3L), ]
  units$unit_id <- c(20L, 3L, 100L)
  units$unit_key <- c("U20", "U3", "U100")
  units$unit_profiles[[2L]] <- units$unit_profiles[[2L]][0, ]
  units$items_profiles[[2L]] <- units$items_profiles[[2L]][0, ]
  units$items_list[[2L]] <- units$items_list[[2L]][0, ]
  before <- serialize(units, NULL)
  out <- add_metadata(units, metadata_details = TRUE)
  expect_identical(out$unit_id, c(20L, 3L, 100L))
  expect_identical(vapply(out$unit_metadata, function(x) x$Thema, character(1)), c("5 Bekannt", NA, "5 Bekannt"))
  expect_identical(vapply(out$unit_metadata_details, nrow, integer(1)), c(1L, 0L, 1L))
  expect_identical(vapply(out$item_metadata_details, nrow, integer(1)), c(1L, 0L, 1L))
  expect_identical(vapply(out$item_metadata, nrow, integer(1)), c(1L, 1L, 1L))
  expect_identical(serialize(units, NULL), before)
})
