args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3L) {
  stop('Usage: Rscript metadata-export.R PACKAGE_PATH N_UNITS OUTPUT_RDS [REPEATS]')
}
pkgload::load_all(args[[1L]], quiet = TRUE)
ns <- asNamespace('eatPrepTBA')
n <- as.integer(args[[2L]])
repeats <- if (length(args) >= 4L) as.integer(args[[4L]]) else 3L
profile_url <- 'https://example.test/profile'
vocabulary_url <- 'https://w3id.org/iqb/v51/im'
id <- paste0(vocabulary_url, '/known')
entry <- list(id = 'topic', label = 'Thema', value = list(list(id = id, label = 'Gespeichert')))
profile <- list(profileId = profile_url, order = 0L, entries = list(entry))
raw <- list(profiles = list(profile), items = list(list(id = 'I1', profiles = list(profile))))
one <- get('prepare_metadata', ns)(raw)
units <- tibble::tibble(ws_id = 1L, unit_id = seq_len(n), unit_key = paste0('U', seq_len(n)))
for (column in names(one)) units[[column]] <- rep(one[[column]], n)
attr(units, 'ws_settings') <- tibble::tibble(ws_id = 1L, unit_md_profile = profile_url, item_md_profile = profile_url)
is_new <- exists('new_metadata_snapshot', ns, inherits = FALSE)
if (is_new) {
  fields <- tibble::tibble(profile_entry_id = 'topic', profile_name = 'Thema', profile_label = 'Thema',
                          profile_type = 'vocabulary', multiple = FALSE, vocabulary_url = vocabulary_url)
  attr(units, 'metadata_snapshot') <- get('new_metadata_snapshot', ns)(
    profiles = stats::setNames(list(fields), profile_url),
    vocabularies = stats::setNames(list(tibble::tibble(id = id, label = 'Bekannt', notations = list('5'))), vocabulary_url)
  )
}
legacy_profile <- tibble::tibble(profile_name = 'Thema', profile_label = 'Thema',
                                profile_type = 'vocabulary', multiple = FALSE,
                                data = list(tibble::tibble(value_id = id, value_label = factor('{5} Bekannt'))))
testthat::local_mocked_bindings(get_metadata_profile = function(...) legacy_profile, .package = 'eatPrepTBA')
testthat::local_mocked_bindings(req_perform = function(...) stop('Network prohibited in benchmark'), .package = 'httr2')
run <- function() suppressMessages(add_metadata(units))
result <- run() # warmup, excluded
elapsed <- replicate(repeats, unname(system.time(result <- run())[['elapsed']]))
stopifnot(nrow(result) == n, all(vapply(result$item_metadata, nrow, integer(1)) == 1L))
metrics <- list(path = args[[1L]], units = n, items_per_unit = 1L, selected_values_per_unit = 2L,
                seconds = elapsed, median_seconds = median(elapsed),
                input_bytes = as.numeric(object.size(units)), output_bytes = as.numeric(object.size(result)))
if (is_new) {
  compatible <- get('metadata_snapshot_compatible', ns)
  snapshot <- attr(units, 'metadata_snapshot')
  compatible(snapshot, units) # warmup
  metrics$compatibility_seconds <- replicate(repeats, unname(system.time(compatible(snapshot, units))[['elapsed']]))
  Rprof(paste0(args[[3L]], '.Rprof'), interval = 0.001)
  run()
  Rprof(NULL)
  print(utils::head(summaryRprof(paste0(args[[3L]], '.Rprof'))$by.total, 20L))
}
saveRDS(metrics, args[[3L]])
print(metrics)
