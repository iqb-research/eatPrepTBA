test_that("actual historical parser outputs migrate without inferring original sources", {
  for (version in c("9053", "pr121")) {
    fixture <- readRDS(test_path("fixtures", "metadata", paste0("parser-", version, ".rds")))
    units <- fixture$units
    original <- serialize(units, NULL)
    snapshot <- new_metadata_snapshot(
      profiles = list(`https://example.test/legacy-profile.json` = tibble::tibble(
        profile_entry_id = "topic", profile_name = "Thema", profile_label = "Thema",
        profile_type = "vocabulary", multiple = TRUE, vocabulary_url = "https://example.test/vocab"
      )),
      vocabularies = list(`https://example.test/vocab` = tibble::tibble(
        id = paste0("https://example.test/vocab/", c("a", "b")),
        label = c("Current A", "Current B"), notations = list("A", "B")
      ))
    )
    attr(units, "metadata_snapshot") <- snapshot
    out <- add_metadata(units, metadata_details = TRUE)
    expect_identical(out$unit_metadata[[1L]]$Thema[[1L]], c("A Current A", "B Current B"))
    expect_identical(out$unit_metadata_details[[1L]]$value_source[[1L]]$origin, "legacy_cache")
    expect_identical(out$unit_metadata_details[[1L]]$value_saved_display,
                     fixture$units$unit_profiles[[1L]]$value_text)
    expect_identical(serialize(fixture$units, NULL), original)
  }
})
