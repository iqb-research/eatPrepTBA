local_design_testcenter <- function(unit_keys, .env = parent.frame(), run_mode = "run-hot-return") {
  testthat::local_mocked_bindings(
    get_testtakers = function(workspace) {
      tibble::tibble(
        group_id = "G1", login_name = c("P1", "P2", "Preview"),
        login_code = c("C1", "C2", "Preview"),
        login_mode = c(run_mode, run_mode, "run-review"),
        booklet_id = "B1", booklet_no = 1L
      )
    },
    get_booklets = function(workspace) {
      tibble::tibble(
        booklet_id = "B1", testlet_id = "T1", testlet_no = 1L,
        unit_key = unit_keys, unit_alias = paste0(unit_keys, "_alias"),
        unit_testlet_no = seq_along(unit_keys),
        unit_booklet_no = seq_along(unit_keys)
      )
    },
    .package = "eatPrepTBA", .env = .env
  )
}

design_unit_without_scheme <- function(key = "S1", scheme = NA_character_) {
  tibble::tibble(
    ws_id = 1L, unit_id = 20L, unit_key = key,
    coding_scheme = list(scheme),
    unit_variables = list(tibble::tibble(
      variable_id = c("SCORE", "UNOBSERVED"),
      variable_ref = c("score-ref", "unobserved-ref"),
      variable_type = c("coded", "string"), variable_format = ""
    ))
  )
}

design_unit_with_scheme <- function(only_excluded = FALSE) {
  unit <- minimal_units()
  unit$unit_codes <- NULL
  coding <- jsonlite::parse_json(minimal_coding_scheme())$variableCodings[[1]]
  derived <- coding
  derived$id <- "derived-ref"
  derived$alias <- "DERIVED"
  derived$sourceType <- "COPY_VALUE"
  derived$deriveSources <- list("v1")
  excluded <- coding
  excluded$id <- "excluded-ref"
  excluded$alias <- "EXCLUDED"
  excluded$sourceType <- "BASE_NO_VALUE"
  codings <- if (only_excluded) list(excluded) else list(coding, derived, excluded)
  unit$coding_scheme <- list(as.character(jsonlite::toJSON(
    list(variableCodings = codings), auto_unbox = TRUE, null = "null"
  )))
  unit$unit_variables <- list(tibble::tibble(
    variable_id = c("V1", "EXCLUDED", "NOT_IN_SCHEME"),
    variable_ref = c("v1", "excluded-ref", "extra-ref"),
    variable_type = "string", variable_format = ""
  ))
  unit
}

test_that("get_design without units remains a unit-level design", {
  local_design_testcenter(c("U1", "S1"))
  design <- get_design(fake_testcenter_workspace())

  expect_false("variable_id" %in% names(design))
  expect_equal(nrow(design), 4L)
  expect_setequal(design$login_name, c("P1", "P2"))
  expect_equal(design$unit_alias, rep(c("U1_alias", "S1_alias"), 2L))

  preview <- get_design(fake_testcenter_workspace(), mode = "run-review")
  expect_equal(preview$login_name, rep("Preview", 2L))
})

test_that("get_design resolves booklet definitions and keeps XML assignment IDs and positions", {
  file_names <- c("intro.xml", "other.xml", "story.xml", "story.xml")
  testthat::local_mocked_bindings(
    get_testtakers = function(workspace) read_testtakers(xml2::read_xml(
      "<Testtakers><Group id='G1'><Login name='P1' mode='run-hot-return'>
         <Booklet codes='C1'>Intro</Booklet><Booklet codes='C1'>Th01a</Booklet>
         <Booklet codes='C1'>Unknown</Booklet>
       </Login><Login name='Preview' mode='run-review'><Booklet>intro</Booklet></Login>
       </Group></Testtakers>")),
    get_booklets = function(workspace) tibble::tibble(
      booklet_id = c("Intro", "INTRO", "TH01A", "TH01A"),
      unit_key = c("IntroUnit", "OtherIntro", "S1", "Outro"), unit_alias = unit_key,
      booklet_file = file_names
    ),
    .package = "eatPrepTBA"
  )

  ws <- fake_testcenter_workspace()
  design <- get_design(ws)
  expect_identical(design$booklet_id, c("Intro", "Th01a", "Th01a", "Unknown"))
  expect_identical(design$unit_key, c("IntroUnit", "S1", "Outro", NA_character_))
  expect_identical(design$booklet_no, c(1L, 2L, 2L, 3L))
  expanded <- get_design(ws, units = design_unit_without_scheme("S1"))
  expect_identical(expanded$booklet_id, rep("Th01a", 2))
  expect_identical(expanded$variable_id, c("SCORE", "UNOBSERVED"))
  expect_error(get_design(ws, mode = "run-review"), "(?i)ambiguous|multiple|more than one")
  file_names[4] <- "second-story.xml"
  expect_error(get_design(ws), "Multiple reference rows.*TH01A")
})

test_that("booklet fallback rejects different spellings only within the same assignment", {
  testthat::local_mocked_bindings(
    get_testtakers = function(workspace) read_testtakers(xml2::read_xml(
      "<Testtakers><Group id='G1'>
         <Login name='P1' mode='run-hot-return'>
           <Booklet codes='C1' state='form:a'>TH01a</Booklet>
           <Booklet codes='C1' state='form:b'>TH01A</Booklet>
           <Booklet codes='C2' state='form:a'>TH01A</Booklet>
           <Booklet codes='C1' state='form:b'>TH01A</Booklet>
         </Login>
         <Login name='P2' mode='run-hot-return'><Booklet codes='C1' state='form:a'>TH01A</Booklet></Login>
         <Login name='Preview' mode='run-review'>
           <Booklet>TH01a</Booklet><Booklet codes='' state=''>TH01A</Booklet>
         </Login>
       </Group></Testtakers>")),
    get_booklets = function(workspace) tibble::tibble(booklet_id = "TH01A", unit_key = "S1"),
    .package = "eatPrepTBA"
  )

  ws <- fake_testcenter_workspace()
  design <- get_design(ws)
  expect_identical(design$unit_key, rep("S1", 5))
  expect_identical(design$booklet_no, c(1L, 2L, 1L, 3L, 1L))
  expect_identical(design$state, c("form:a", "form:b", "form:a", "form:b", "form:a"))
  expect_error(get_design(ws, mode = "run-review"), "Different booklet IDs")
})

test_that("get_design uses declared variables without needing observed responses", {
  local_design_testcenter("S1")
  # Exercise the metadata reader's alias/id normalization as well as the design.
  units <- eatPrepTBA:::read_units(list(list(
    id = 20L, key = "S1", name = "Stored-code unit", scheme = "",
    variables = list(
      list(id = "opaque-ref", alias = "SCORE", type = "CODED"),
      list(id = "UNOBSERVED", type = "STRING")
    )
  )), ws_id = 1L)
  coded <- prepare_coded(tibble::tibble(coded = as.character(jsonlite::toJSON(
    list(list(id = "SCORE", value = "A", code = 1, score = 1,
              status = "CODING_COMPLETE")), auto_unbox = TRUE
  ))))

  design <- get_design(fake_testcenter_workspace(), units = units)

  expect_equal(design$variable_id, rep(c("SCORE", "UNOBSERVED"), 2L))
  expect_true(all(coded$variable_id %in% design$variable_id))
  expect_false("opaque-ref" %in% design$variable_id)
  expect_equal(design$unit_alias, rep("S1_alias", 4L))
  expect_equal(design$unit_booklet_no, rep(1L, 4L))

  preview <- get_design(fake_testcenter_workspace(), units = units, mode = "run-review")
  expect_equal(preview$login_name, rep("Preview", 2L))
  expect_equal(preview$variable_id, c("SCORE", "UNOBSERVED"))
})

test_that("get_design accepts missing and empty coding schemes per unit", {
  local_design_testcenter("S1")
  schemes <- list(NULL, NA_character_, "", "NA", "null", "{}",
                  '{"variableCodings":[]}', '{"variableCodings":null}')
  for (scheme in schemes) {
    units <- design_unit_without_scheme(scheme = scheme)
    design <- get_design(fake_testcenter_workspace(), units = units)
    expect_equal(design$variable_id, rep(c("SCORE", "UNOBSERVED"), 2L))
  }

  units <- design_unit_without_scheme()
  units$coding_scheme <- NULL
  design <- get_design(fake_testcenter_workspace(), units = units)
  expect_equal(design$variable_id, rep(c("SCORE", "UNOBSERVED"), 2L))
})

test_that("get_design combines schemes and metadata without restoring excluded variables", {
  local_design_testcenter(c("U1", "S1", "OTHER"))
  units <- dplyr::bind_rows(design_unit_with_scheme(), design_unit_without_scheme())

  design <- get_design(fake_testcenter_workspace(), units = units)

  expect_equal(nrow(design), 8L)
  expect_equal(design$variable_id[design$unit_key == "U1"],
               rep(c("V1", "DERIVED"), 2L))
  expect_equal(design$variable_id[design$unit_key == "S1"],
               rep(c("SCORE", "UNOBSERVED"), 2L))
  expect_false(any(c("EXCLUDED", "NOT_IN_SCHEME") %in% design$variable_id))
  expect_false("OTHER" %in% design$unit_key)
  expect_setequal(design$login_name, c("P1", "P2"))
})

test_that("get_design does not fall back when all scheme variables are excluded", {
  local_design_testcenter(c("U1", "S1"))
  units <- design_unit_with_scheme(only_excluded = TRUE)

  design <- get_design(fake_testcenter_workspace(), units = units)
  expect_equal(nrow(design), 0L)
  expect_type(design$variable_id, "character")

  mixed <- dplyr::bind_rows(units, design_unit_without_scheme())
  design <- get_design(fake_testcenter_workspace(), units = mixed)
  expect_equal(design$unit_key, rep("S1", 4L))
  expect_equal(design$variable_id, rep(c("SCORE", "UNOBSERVED"), 2L))
})

test_that("get_design honors cached unit codes and overwrite", {
  local_design_testcenter(c("U1", "S1"))
  units <- dplyr::bind_rows(design_unit_with_scheme(), design_unit_without_scheme())
  units$unit_codes <- list(tibble::tibble(variable_id = "CACHED"), NULL)

  cached <- get_design(fake_testcenter_workspace(), units = units)
  expect_equal(cached$variable_id[cached$unit_key == "U1"], rep("CACHED", 2L))
  expect_equal(cached$variable_id[cached$unit_key == "S1"],
               rep(c("SCORE", "UNOBSERVED"), 2L))

  rebuilt <- get_design(fake_testcenter_workspace(), units = units, overwrite = TRUE)
  expect_equal(rebuilt$variable_id[rebuilt$unit_key == "U1"],
               rep(c("V1", "DERIVED"), 2L))
  expect_equal(rebuilt$variable_id[rebuilt$unit_key == "S1"],
               rep(c("SCORE", "UNOBSERVED"), 2L))

  cached_only <- tibble::tibble(unit_key = "S1",
                              unit_codes = list(tibble::tibble(variable_id = "ONLY")))
  design <- get_design(fake_testcenter_workspace(), units = cached_only)
  expect_equal(design$variable_id, rep("ONLY", 2L))

  no_scheme <- design_unit_without_scheme()
  no_scheme$unit_codes <- list(tibble::tibble(variable_id = "STORED"))
  design <- get_design(fake_testcenter_workspace(), units = no_scheme)
  expect_equal(design$variable_id, rep("STORED", 2L))
  design <- get_design(fake_testcenter_workspace(), units = no_scheme, overwrite = TRUE)
  expect_equal(design$variable_id, rep(c("SCORE", "UNOBSERVED"), 2L))

  empty_cache <- design_unit_with_scheme()
  empty_cache$unit_codes <- list(tibble::tibble(variable_id = character()))
  design <- get_design(fake_testcenter_workspace(), units = empty_cache)
  expect_equal(nrow(design), 0L)
})

test_that("get_design deduplicates metadata IDs and omits missing or blank IDs", {
  local_design_testcenter("S1")
  units <- design_unit_without_scheme()
  units$unit_variables <- list(tibble::tibble(
    variable_id = c("SCORE", "SCORE", NA_character_, "", " \t", "UNOBSERVED")
  ))

  design <- get_design(fake_testcenter_workspace(), units = units)
  expect_equal(design$variable_id, rep(c("SCORE", "UNOBSERVED"), 2L))
})

test_that("get_design handles schema-less units with no declared variables", {
  local_design_testcenter("S1")
  for (variables in list(NULL, list(), tibble::tibble(),
                         tibble::tibble(variable_id = character()))) {
    units <- design_unit_without_scheme()
    units$unit_variables <- list(variables)
    design <- get_design(fake_testcenter_workspace(), units = units)
    expect_equal(nrow(design), 0L)
    expect_type(design$variable_id, "character")
  }

  design <- get_design(fake_testcenter_workspace(), units = tibble::tibble(unit_key = character()))
  expect_equal(nrow(design), 0L)
  expect_type(design$variable_id, "character")
})

test_that("get_design does not treat malformed coding schemes as absent", {
  local_design_testcenter("S1")
  units <- design_unit_without_scheme(scheme = "not valid JSON")
  expect_error(get_design(fake_testcenter_workspace(), units = units), "(JSON|json|parse|lexical)")
})

design_stars_definition <- function(...) {
  definition <- list(
    id = "stars-unit-definition", version = "0.15", interactionType = "BUTTONS",
    interactionParameters = list(variableId = "interact"),
    variableInfo = list(list(variableId = "interact"))
  )
  overrides <- list(...)
  definition[names(overrides)] <- overrides
  as.character(jsonlite::toJSON(definition, auto_unbox = TRUE, null = "null"))
}

design_stars_unit <- function() {
  units <- design_unit_without_scheme()
  units$unit_variables <- list(NULL)
  units$unit_definition <- design_stars_definition()
  units
}

test_that("get_design recovers StarS definition IDs with run-hot-restart", {
  local_design_testcenter("S1", run_mode = "run-hot-restart")
  units <- design_stars_unit()
  basis <- get_design(fake_testcenter_workspace(), mode = "run-hot-restart")
  design <- get_design(fake_testcenter_workspace(), units = units, mode = "run-hot-restart")

  expect_equal(nrow(design), nrow(basis))
  expect_equal(design$variable_id, rep("interact", 2L))
  expect_equal(design$login_mode, rep("run-hot-restart", 2L))
  expect_equal(design$unit_alias, basis$unit_alias)
  expect_equal(nrow(get_design(fake_testcenter_workspace(), units = units)), 0L)

  units$unit_variables <- NULL
  expect_equal(get_design(fake_testcenter_workspace(), units = units,
                         mode = "run-hot-restart")$variable_id, rep("interact", 2L))
})

test_that("StarS definitions contribute explicit declarations without unrelated references", {
  units <- design_stars_unit()
  units$unit_definition <- design_stars_definition(
    variableInfo = list(list(variableId = "interact"), list(variableId = "SECOND"),
                        list(variableId = ""), list(variableId = " \t")),
    closingMetaButtons = list(variableIdMetaSelection = "SELECTION",
                             variableIdMetaOutcome = "OUTCOME",
                             variableIdReference = "REFERENCE_ONLY"),
    audioFeedback = list(feedback = list(list(variableId = "FEEDBACK_ONLY"))),
    unrelated = list(variableId = "UNRELATED")
  )
  vars <- eatPrepTBA:::prepare_design_variables(units)
  expect_identical(vars$variable_id, c("interact", "SECOND", "SELECTION", "OUTCOME"))

  units$unit_definition <- design_stars_definition(variableInfo = NULL)
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "interact")
  units$unit_definition <- design_stars_definition(interactionParameters = NULL)
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "interact")
})

test_that("StarS definition fallback preserves metadata, schemes, and cached code precedence", {
  units <- design_stars_unit()
  units$unit_variables <- list(tibble::tibble(variable_id = "METADATA"))
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "METADATA")

  units$unit_variables <- list(tibble::tibble(variable_id = c(NA_character_, "", "  ")))
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "interact")

  units$unit_codes <- list(tibble::tibble(variable_id = "CACHED"))
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "CACHED")
  expect_identical(eatPrepTBA:::prepare_design_variables(units, overwrite = TRUE)$variable_id,
                   "interact")
  units$unit_codes <- list(NULL)
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "interact")

  active <- design_unit_with_scheme()
  active$unit_definition <- design_stars_definition()
  expect_identical(eatPrepTBA:::prepare_design_variables(active)$variable_id, c("V1", "DERIVED"))
  active$unit_codes <- list(tibble::tibble(variable_id = character()))
  expect_equal(nrow(eatPrepTBA:::prepare_design_variables(active)), 0L)

  excluded <- design_unit_with_scheme(only_excluded = TRUE)
  excluded$unit_definition <- design_stars_definition()
  expect_equal(nrow(eatPrepTBA:::prepare_design_variables(excluded, overwrite = TRUE)), 0L)
})

test_that("get_design combines StarS definitions with other variable sources", {
  local_design_testcenter(c("U1", "S1", "METADATA", "OTHER"))
  units <- dplyr::bind_rows(design_unit_with_scheme(), design_stars_unit(),
                            design_unit_without_scheme(key = "METADATA"))
  design <- get_design(fake_testcenter_workspace(), units = units)
  expect_equal(nrow(design), 10L)
  expect_equal(design$variable_id[design$unit_key == "S1"], rep("interact", 2L))
  expect_false("OTHER" %in% design$unit_key)
})

test_that("StarS fallback handles empty definitions and does not interpret other players", {
  units <- design_stars_unit()
  for (definition in list(NULL, NA_character_, "", "null", "{}", "<xml/>",
                         '{"id":"other-player","interactionParameters":{"variableId":"NO"}}',
                         design_stars_definition(interactionParameters = NULL, variableInfo = NULL))) {
    units$unit_definition <- list(definition)
    expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, character())
  }
})

test_that("malformed StarS declarations are reported when the fallback is needed", {
  units <- design_stars_unit()
  units$unit_definition <- '{"id":"stars-unit-definition",'
  expect_error(eatPrepTBA:::prepare_design_variables(units), "Invalid StarS unit definition.*S1")
  units$unit_definition <- design_stars_definition(interactionParameters = list(variableId = 42))
  expect_error(eatPrepTBA:::prepare_design_variables(units), "Invalid variable ID.*S1")
  units$unit_definition <- design_stars_definition(variableInfo = list("bad entry"))
  expect_error(eatPrepTBA:::prepare_design_variables(units), "Invalid variableInfo entry.*S1")
  units$unit_definition <- design_stars_definition(variableInfo = "bad table")
  expect_error(eatPrepTBA:::prepare_design_variables(units), "Invalid variable declarations.*S1")

  units$unit_variables <- list(tibble::tibble(variable_id = "METADATA"))
  expect_identical(eatPrepTBA:::prepare_design_variables(units)$variable_id, "METADATA")
})
