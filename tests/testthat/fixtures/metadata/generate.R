# Run from the repository root. Fixtures contain only synthetic public-style data.
# Execute the historical parser itself rather than deleting columns from new output.
pkgload::load_all(".", quiet = TRUE)
raw <- list(
  profiles = list(list(profileId = "https://example.test/legacy-profile.json", entries = list(
    list(id = "topic", label = "Thema", value = list(
      list(id = "https://example.test/vocab/a", label = "Saved A", annotation = "Personal note"),
      list(id = "https://example.test/vocab/b", label = "Saved B")
    ), valueAsText = list(list(lang = "de", value = "Old A"), list(lang = "de", value = "Old B")))
  ))),
  items = list(list(id = "I1", uuid = "uuid-I1", profiles = list()))
)
revisions <- c(`9053` = "a2e149944cca0d0c272ec156d6ad5230a303bc2f",
               pr121 = "01af1a774c520a56ec3b25ce1cc8567bb17258bb")
for (name in names(revisions)) {
  revision <- revisions[[name]]
  parser <- new.env(parent = asNamespace("eatPrepTBA"))
  files <- c(if (name == "pr121") "R/vocabulary_notation.R", "R/prepare_metadata.R")
  for (file in files) {
    code <- system2("git", c("show", paste0(revision, ":", file)), stdout = TRUE)
    source(textConnection(code), local = parser, encoding = "UTF-8")
  }
  prepared <- parser$prepare_metadata(raw)
  units <- cbind(tibble::tibble(ws_id = 1L, unit_id = 1L, unit_key = "LEGACY"), prepared)
  units <- tibble::as_tibble(units)
  attr(units, "ws_settings") <- tibble::tibble(
    ws_id = 1L, unit_md_profile = "https://example.test/legacy-profile.json", item_md_profile = NA_character_
  )
  saveRDS(list(source_revision = revision, raw_metadata = raw, units = units),
          file.path("tests", "testthat", "fixtures", "metadata", paste0("parser-", name, ".rds")),
          version = 2)
}
