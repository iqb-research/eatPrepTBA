# Changelog

## eatPrepTBA 0.9.8.9054 \[2026-12-10\]

### Studio metadata (#122)

- [`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
  resolves current vocabulary codes and titles by concept ID for all
  vocabulary fields, including Leitidee and primary/secondary
  educational standards. Multiple selections retain their own IDs,
  labels and order. Displays consistently use `Code Title`.
- Original Studio labels, legacy text, annotations and saved displays
  remain separate from resolved values.
  [`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
  and
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  default to `metadata_details = FALSE`: profile tables retain their
  historical columns, and detailed export tables are optional. Set
  `metadata_details = TRUE` to expose field identities, source values
  and resolution status. Both modes retain the originals per unit in
  `metadata_original` for subsequent processing and cache fallback. This
  intentionally replaces the saved-display precedence introduced in
  \#115.
- Online refreshes use current raw metadata and item order. Definitions
  remain cached independently; metadata-only changes preserve prepared
  coding results. A changed coding dependency invalidates the complete
  `unit_codes` cache so existing consumers recompute it safely.
- Profile and vocabulary requests share a bounded, atomic snapshot. A
  compatible last complete snapshot can be reused with a warning after a
  failed refresh.
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  reuses the attached snapshot, and fails clearly if no complete
  snapshot is available. Empty responses, removed concepts, removed
  codes and network failures are distinct states.
- Field identities no longer depend on normalized labels. Fields such as
  `Itemformat` keep one shared output column across workspace profiles
  even when their field IDs differ; the IDs remain available in optional
  metadata details and extracted definitions. Collisions within one
  profile qualify only the affected fields, so unambiguous fields in
  other workspaces retain their names. Item identity columns remain
  protected. Exported preserved values remain representable by the
  factor levels returned by
  [`extract_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/extract_metadata.md).
- Wide metadata tables retain the earlier output convention: only fields
  present in the active source metadata become columns, in their
  first-occurrence order, including explicitly empty fields. Unused
  profile definitions do not add empty columns. Missing multiple
  selections remain `NULL` list elements, while present entries without
  a display value retain `NA`. Full profile definitions remain available
  through
  [`extract_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/extract_metadata.md)
  in either detail mode.
- Single-value fields collapse repeated identical selections and ignore
  empty entries alongside populated selections. An explicitly empty
  field retains one `NA`, also when another workspace permits multiple
  values and the shared output is a list-column; default
  [`unnest()`](https://tidyr.tidyverse.org/reference/unnest.html)
  therefore retains that row. Every original record remains in the
  details. Conflicting selections still fail, with workspace, unit, item
  and field information in the diagnostic.
- Empty published titles retain available saved titles without
  duplicating known code aliases or promoting annotation-only displays
  into controlled values or factor levels. A refresh with missing API
  metadata restores prior exports from original details and item
  identities; an unrecoverable older export fails explicitly.
- Invalid vocabulary language labels and malformed resource fields
  trigger the typed snapshot fallback. Notations reject booleans,
  objects and nested arrays before text conversion while retaining valid
  text and numeric legacy codes. Vocabulary URLs preserve query
  parameters and escaped path separators when locating `index.json` and
  matching concepts (requires `curl >= 6.3.0`).
- Failed workspace settings requests abort before refreshing units
  instead of treating unavailable profile settings as absent. Empty
  workspaces and missing unit statuses no longer impose an incompatible
  type on numeric or textual status IDs.
- Snapshot validation skips profile filtering only when no inferred
  dependency is possible; export tables are partitioned once per scope.
  The reproducible synthetic comparison in `inst/benchmarks` includes
  main as a baseline.

## eatPrepTBA 0.9.8.9053 \[2026-12-04\]

### new features

- [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
  can resume an open session on Studio Lite 21.0.0 or later when logging
  in again from the same R process, Studio instance, and account. Use
  [`logout_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/logout_studio.md)
  to close that session while its access token is valid (#117).

## eatPrepTBA 0.9.8.9052 \[2026-12-03\]

### bug fixes

- [`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
  keeps each vocabulary ID paired with its own text in `items_profiles`,
  including items with multiple secondary educational standards. It
  preserves numbered display texts from older Studio metadata when the
  `valueAsText` entries can be matched to the selected IDs. Blank
  display texts fall back to the text stored with the selected
  vocabulary entry.
- [`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
  resolves numbers for educational standards by ID from the public IQB
  vocabularies, including Studio metadata without `valueAsText`.
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  retains a numbered Studio text when the matching vocabulary label has
  no number.

## eatPrepTBA 0.9.8.9051 \[2026-12-01\]

### bug fixes

- [`download_codebook()`](https://iqb-research.github.io/eatPrepTBA/reference/download_codebook.md)
  and
  [`prepare_codebook()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_codebook.md)
  now look up a selected missing-value profile at the endpoint for the
  logged-in Studio version, including Studio Lite 23 (#110).
- [`get_coding_report()`](https://iqb-research.github.io/eatPrepTBA/reference/get_coding_report.md)
  translates known Studio Lite 23 codes in `validation` and
  `coding_type` to their existing German labels. Filters such as
  `validation == "Warnung"` work across Studio versions. Future,
  unrecognized codes appear as supplied by Studio (#110).

## eatPrepTBA 0.9.8.9050 \[2026-11-24\]

### new features

- Added calculator configuration to
  [`generate_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklet.md).
  Set `calculator = TRUE` to include the calculator in all units,
  including those in testlets. This requires booklet schema `18.1`. Use
  `journal_lines` to configure a non-missing, non-negative whole number
  of journal lines.

## eatPrepTBA 0.9.8.9049 \[2026-11-06\]

### bug fixes

- [`add_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/add_coding_scheme.md)
  handles empty lists and `NULL` entries in `unit_variables` alongside
  populated variable tables. This fixes the
  [`unnest()`](https://tidyr.tidyverse.org/reference/unnest.html) type
  conflict during
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  for mixed workspaces containing StarS units without variable metadata.
  Existing unit metadata and coding schemes are preserved; missing
  credit types or item mappings are not inferred.

### tests

- Added regression coverage using Studio reader output, empty variable
  metadata with and without coding schemes, and preservation of supplied
  StarS responses during design completion.

## eatPrepTBA 0.9.8.9048 \[2026-11-06\]

### bug fixes

- [`get_design()`](https://iqb-research.github.io/eatPrepTBA/reference/get_design.md)
  recovers explicitly declared variable IDs from StarS unit definitions
  when both a coding scheme and usable `unit_variables` are unavailable.
  This extends the fallback introduced in .9045 to StarS units whose
  Studio variable table is empty. Load definitions with
  `get_units(..., unit_definition = TRUE)`. Existing metadata, coding
  schemes, exclusions, and cached codes keep their precedence; implicit
  player defaults are not inferred.

### tests

- Added coverage for the StarS 0.15 `BUTTONS` definition with ID
  `interact` and `run-hot-restart`, mixed variable sources, explicit
  meta variables, unrelated references, and malformed definitions.

## eatPrepTBA 0.9.8.9047 \[2026-11-05\]

### bug fixes

- Newly generated booklets use the Testcenter Booklet XML schema 18.1 by
  default (#100). Both
  [`generate_booklets()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklets.md)
  and
  [`generate_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklet.md)
  still support explicit `booklet_config_version = "18.0"` and
  `"legacy-16"` selections.

### tests

- Added XML header coverage for both booklet generators, including the
  schema namespace, the new default, and explicit version selections.

### documentation

- Documented the default booklet schema 18.1 and the retained version
  options. Updated legacy-argument warnings to apply to both current
  configuration versions.

## eatPrepTBA 0.9.8.9046 \[2026-11-05\]

### new features

- [`code_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/code_responses.md)
  warns when manual code records cannot be matched to response rows with
  stored payloads. If none match, diagnostics identify possible
  differences in any of the five matching keys, including `NA` versus
  empty strings. The extra diagnostic joins run only when all records
  fail to match; identifier values and coding behavior remain unchanged.

### tests

- Added regressions for all five matching keys, missing versus empty
  login codes, partial matches, duplicate records, multiple identifier
  differences, and unavailable response payloads. Integration checks
  confirm that valid manual codes are still applied and unmatched
  records do not change coding results.

### documentation

- Documented the matching keys, warning, and conditional diagnostics in
  [`code_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/code_responses.md).

## eatPrepTBA 0.9.8.9045 \[2026-11-03\]

### bug fixes

- [`get_design()`](https://iqb-research.github.io/eatPrepTBA/reference/get_design.md)
  uses `unit_variables$variable_id` for units without a coding scheme or
  without variable entries in their scheme, supporting designs for units
  such as StarS alongside units with Autocode schemes (#97). Existing
  scheme exclusions, derived variables, and prepared `unit_codes` remain
  authoritative. Calling the function without `units` still returns a
  unit-level design.

### tests

- Added synthetic regression coverage for units without schemes, mixed
  designs, intentionally excluded variables, and prepared coding
  metadata.

### documentation

- Explained the alternative variable source and the distinction between
  recovering a design and preparing codes for
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  in the standard workflow.

## eatPrepTBA 0.9.8.9044 \[2026-10-26\]

### new features

- Added
  [`get_studio_version()`](https://iqb-research.github.io/eatPrepTBA/reference/get_studio_version.md)
  to retrieve the IQB Studio Lite version from its main JavaScript
  bundle. It supports version strings provided directly in `useValue`
  and version variables declared with `var`, `let`, or `const`,
  including comma-separated declarations and variable names containing
  `$`.
- Updated
  [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
  to detect the instance version when `app_version = NULL`. Explicitly
  supplied versions skip detection, and invalid arguments are checked
  before the automatic network lookup. The detected version is used in
  the login request and subsequent API request headers.

### tests

- Added regression coverage for successful version detection, missing
  scripts and version declarations, direct version strings from older
  bundles, JavaScript declaration variants, and propagation of detected
  or explicitly supplied versions to API headers. Updated the existing
  mocked login test to stub automatic detection.

### documentation

- Added the
  [`get_studio_version()`](https://iqb-research.github.io/eatPrepTBA/reference/get_studio_version.md)
  reference and updated
  [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
  documentation to describe automatic version detection and explicit
  version input.

## eatPrepTBA 0.9.8.9043 \[2026-10-25\]

### bug fixes

- Codebook exports validate unit keys and report empty selections or
  workspaces explicitly.
  [`prepare_codebook()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_codebook.md)
  identifies missing downloads and empty exports instead of failing on
  missing columns such as `variables`. Download failures retain their
  original API error and stop preparation across workspaces.
- [`prepare_codebook()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_codebook.md)
  returns exported scores as a numeric column with `NA_real_` for
  missing or blank scores. Numeric strings are converted, and nonnumeric
  scores raise an explicit error. Adding profile or user missing-value
  codes no longer creates a list-column that prevents Excel export.

### tests

- Added regressions for unknown and empty unit selections, selection
  across workspaces, failed downloads, empty JSON exports, and
  temporary-directory cleanup.
- Added score regressions for numeric strings, fractional points,
  missing and invalid values, plus an Excel export/read-back check
  covering missing-value codes and variables with and without scores.

## eatPrepTBA 0.9.8.9042 \[2026-10-24\]

### bug fixes

- [`add_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/add_coding_scheme.md)
  accepts unit definitions without optional path components such as
  `variable_content` for direct input elements. Existing page positions
  and source information are preserved.

### tests

- Added integration coverage from actual definition extraction through
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  for direct and mixed element layouts with legacy, current, and mixed
  Studio variable metadata.

## eatPrepTBA 0.9.8.9041 \[2026-10-24\]

### bug fixes

- Studio VariableInfo 2.0 types and formats are read in the same
  spelling as 1.x. Known values are normalized and unknown values
  retained, including workspaces containing both versions. Missing
  optional page information no longer breaks coding-scheme preparation;
  page positions continue to come from unit definitions when requested.
- A rejected unit rename (HTTP 409) now raises an
  `eatPrepTBA_unit_key_conflict` error identifying the unit and
  workspace and explaining that none of the settings in that request
  were saved. Other request errors retain their existing handling.
- [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
  identifies a version mismatch (HTTP 521) with an
  `eatPrepTBA_studio_version_mismatch` error and instructions to use the
  instance’s exact version, including prerelease suffixes.
- Requires eatAutoCode 0.5.0.9008 or later for Studio 21’s
  partial-credit options for derived variables. The compatibility checks
  use this updated reference alongside current upstream.
- [`code_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/code_responses.md)
  supplies missing `code_id` and `code_score` columns as typed `NA`
  values when the auto-coder omits them. Preparation and
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  can then handle the result normally, preserving technical statuses and
  existing values.

### tests

- Added real-autocoder integration tests for partial-credit results
  through
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  and for response batches without numeric codes.

### documentation

- Updated Studio examples for instances upgraded to 21.0.0, with
  instructions to retain the current instance version until its upgrade
  and log in again afterwards.

## eatPrepTBA 0.9.8.9040 \[2026-10-17\]

### bug fixes

- [`code_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/code_responses.md)
  records confirmed not-reached origins in `coding_from_not_reached`.
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  no longer treats codes created from NR as evidence of later work;
  their codes, scores, and statuses remain intact. Effective manual
  overrides are respected, and derived results do not inherit the
  marker. Both missing options keep their existing meaning and defaults.
  Rerun coding from the original responses to apply this correction to
  older datasets.
- Provenance handling accepts factor JSONs and optional payload columns
  containing `NA`. It skips unnecessary processing and batches the
  remaining JSON work through V8 to reduce runtime.
- Effective manual non-NR status overrides clear stale NR provenance
  even when their processing metadata cannot be matched. Manual
  serialization distinguishes inherited provenance from an explicit
  unknown marker without changing missing status, code, or score fields.
- Replaced the deprecated
  [`dplyr::case_match()`](https://dplyr.tidyverse.org/reference/case_match.html)
  call in
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  while preserving missing-code mappings and output types.

### tests

- Added auto-coder and completion regressions covering NR
  transformations, aliases, subforms, manual overrides, factor and
  missing payloads, numeric precision, both missing options, later work,
  derived results, and custom missing schemes.
- Added compatibility checks against a pinned eatAutoCode reference and
  current upstream on Windows and Linux. The supported minimum is
  eatAutoCode 0.5.0.9006; checks cover provenance transport,
  coding-result preservation, overlays, and derived-result boundaries.

## eatPrepTBA 0.9.8.9039 \[2026-10-15\]

### bug fixes

- [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  now determines the not-reached boundary from explicitly mapped item
  variables and their direct and indirect sources. Unrelated variables
  cannot establish later work merely because they have a regular code or
  score. `NO_CODING` never establishes the boundary, including for items
  and sources. Missing assignment still applies to all design rows;
  values, technical statuses, ordering, and `id_used` retain their
  existing treatment.
- Item entries without a complete item-variable link are ignored without
  warning. A list with nonblank item or variable identifiers but no
  complete links contributes no boundary evidence. Missing or empty
  metadata, all-blank placeholders, conflicting complete links, and
  unresolved required sources trigger an aggregated warning and a
  unit-wide fallback to all variables except `NO_CODING`. Unrelated
  design variables absent from coding metadata do not trigger this
  fallback. The function signature and the defaults of the two missing
  options are unchanged.

### documentation

- Explained the item and source boundary, the treatment of intentionally
  unlinked entries, the fallback for uncertain metadata, and the
  continued missing assignment to non-item variables. Added small
  computed examples distinguishing an unrelated scored variable, an item
  source, `NO_CODING`, missing item metadata, and unlinked entries.

## eatPrepTBA 0.9.8.9038 \[2026-10-12\]

### new features

- Added
  [`summarise_missings()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_missings.md)
  to count item-level missing types and their proportions per person
  after
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  and
  [`add_item_id()`](https://iqb-research.github.io/eatPrepTBA/reference/add_item_id.md).
  The denominator is the person’s assigned items; unmapped variables and
  design missings are excluded. All people are retained by default, with
  optional restriction to `id_used = TRUE`. Duplicate person-item rows
  are rejected. Unresolved coding states are reported separately.

### documentation

- Added a per-person missing summary to the standard workflow and linked
  the function reference.

## eatPrepTBA 0.9.8.9037 \[2026-10-11\]

### new features

- Added `preserve_not_reached = FALSE` to
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md).
  Setting it to `TRUE` prevents NR from becoming omissions, including
  supplied NR, NR inferred from missing statuses or completed design
  rows, and earlier omission-to-NR results. The existing option for
  trailing omissions remains independent; `code_status` is preserved.
  The scenario vignette compares all four combinations.

### bug fixes

- Fixed
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  classifying missings before a later response within the same unit as
  not reached. Variables are ordered by numeric page, numeric section,
  and natural variable name; missing sections follow known sections and
  missing pages follow known pages. Derived variables with resolvable
  sources follow their last source, including chained derivations.
  Unresolvable source links use the variable’s own position. The order
  is prepared once per unit; completion and the optional
  `recode_omissions_to_not_reached` argument retain their existing
  scope.
- [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  now preserves `code_status` exactly, including `NA` for newly
  completed rows. Missing schemes continue to assign analytical codes
  and scores.
- [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  returns `variable_position`, the integer position within each unit
  used for sorting and missing classification, including derivations.
  Positions are calculated from the unit metadata; subsets can have gaps
  and variables absent from the metadata receive `NA`.

### tests

- Added focused regressions for within-unit boundaries, section and
  natural ordering, source references and chained derivations, fallback
  positions, shuffled inputs, separate people/testlets/unit occurrences,
  custom missing schemes, and preserved derived results and technical
  statuses.

### documentation

- Explained the fixed ordering and optional trailing-omission recoding
  in the standard workflow, with the four-row default missing scheme
  directly visible. The three-version comparison retains the 15 PR80
  scenarios and adds examples for sections, derivations, and missing
  source links. It documents that a retained derived result contributes
  to the NR boundary without being recalculated.

## eatPrepTBA 0.9.8.9036 \[2026-09-24\]

### bug fixes

- Fixed
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  failing when the same metadata field allows single values in one
  workspace profile and multiple values in another. Such fields now
  remain list-columns across workspaces, preserving all values without
  expanding rows. This applies to both unit and item metadata.

### tests

- Added regression coverage for mixed workspace profiles with two and
  four values, preserved unit rows and profile attributes, and unchanged
  scalar columns for fields that allow only single values across
  profiles.

### documentation

- Documented how
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  represents fields with differing multiplicity across workspace
  profiles.

## eatPrepTBA 0.9.8.9035 \[2026-09-22\]

### bug fixes

- Connected `missings_profile` to Studio’s codebook export for JSON and
  DOCX. Profile labels are checked against the server and retain their
  exact spelling; unknown profiles raise an error.
- Added Studio profile missing-value codes to each variable returned by
  [`prepare_codebook()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_codebook.md).
  User-supplied `missings` replace profile entries with the same code ID
  and supplement the remaining entries.
- Isolated temporary codebook downloads per preparation call and clean
  them up on both success and failure.

### tests

- Added regression coverage for profile lookup, case-sensitive labels,
  failed requests, unit-specific profile codes, user overrides, empty
  profiles, and temporary-file cleanup.

### documentation

- Expanded the codebook vignette with Studio profile selection, custom
  missing-value codes and their precedence, and JSON, DOCX, and Excel
  exports. Clarified login prerequisites and the limits of general
  instructions in the prepared table.
- Renamed the example DOCX document to use a portable filename and
  included it in package builds.

## eatPrepTBA 0.9.8.9034 \[2026-09-17\]

### new features

- Added
  [`add_item_id()`](https://iqb-research.github.io/eatPrepTBA/reference/add_item_id.md)
  to attach Studio item identifiers to variable-level data without
  changing row count or order, with explicit errors for ambiguous
  mappings.
- Supported item links from both `items_list` and prepared
  `item_metadata`, with unmatched rows returned as `NA` and explicit
  opt-in to replace an existing `item_id` column.

### documentation

- Added a German beginner workflow vignette separating Studio resources
  from Testcenter response retrieval or CSV import, explaining coding
  schemes and the autocoder, and demonstrating design-based not-reached
  completion, psychometrics, and a persons-by-items data set for
  eatModel.
- Linked function help pages and further coding and scaling
  documentation, using direct function calls and short base-pipe
  examples.

### tests

- Added regression coverage for item lookup, repeated and conflicting
  mappings, missing links, empty inputs, prepared metadata, and explicit
  overwriting.

## eatPrepTBA 0.9.8.9033 \[2026-09-03\]

### bug fixes

- Restored masked password dialogs for credential prompts, including
  keyring setup, by using an interactive GUI credential dialog before
  falling back to RStudio dialogs or console input.
- Updated
  [`login_testcenter()`](https://iqb-research.github.io/eatPrepTBA/reference/login_testcenter.md)
  to fall back to the Testcenter 18.2+ challenge-based admin login when
  brute-force protection blocks the legacy direct login endpoint.

### tests

- Added regression coverage for the Testcenter challenge-login fallback,
  ALTCHA challenge solver, and masked credential prompts.

## eatPrepTBA 0.9.8.9032 \[2026-09-02\]

### bug fixes

- Fixed
  [`read_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/read_system_checks.md)
  so missing or empty `Responses` payloads no longer drop otherwise
  usable system-check rows, preserving available wide system-check
  values such as network metrics for
  [`summarise_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_system_checks.md).
- Restored standard CSV missing-value handling for non-response columns
  in
  [`read_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/read_system_checks.md).

### tests

- Added regression coverage for system-check exports with mixed valid
  and missing `Responses` payloads.

## eatPrepTBA 0.9.8.9031 \[2026-08-31\]

### bug fixes

- Fixed
  [`estimate_unit_times()`](https://iqb-research.github.io/eatPrepTBA/reference/estimate_unit_times.md)
  so `CURRENT_PAGE_ID = -1` events, which can occur when the Testcenter
  cannot map the player-reported page to its current valid pages, are
  not interpreted as page 1; page summaries, anomaly detection, and
  unit-time outputs now expose these unmapped page states
  diagnostically.
- Kept `unit_has_pages = FALSE` available when a log data set contains
  no valid page IDs at all, preserving downstream compatibility for
  [`compute_staytime_tables()`](https://iqb-research.github.io/eatPrepTBA/reference/compute_staytime_tables.md).
- Kept valid `CURRENT_PAGE_ID` events visible when they are also the
  final log entry in a damaged or aborted booklet log, and added
  `valid_page_id_before_running` to disambiguate page IDs observed
  before `PLAYER = RUNNING`.

## eatPrepTBA 0.9.8.9030 \[2026-08-17\]

### new features

- Added booklet-level `CustomTexts` output to
  [`generate_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklet.md)
  via `custom_texts` and to
  [`generate_booklets()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklets.md)
  via the optional `booklet_custom_texts` list-column.

## eatPrepTBA 0.9.8.9029 \[2026-08-13\]

### new features

- Added
  [`estimate_audio_video_plays()`](https://iqb-research.github.io/eatPrepTBA/reference/estimate_audio_video_plays.md)
  for extracting audio and video playback counts from response JSONs
  with robust handling for missing, malformed, nested, or non-media
  responses.
- Let
  [`estimate_unit_times()`](https://iqb-research.github.io/eatPrepTBA/reference/estimate_unit_times.md)
  join robust `LOADCOMPLETE` environment summaries by default via
  `include_environment = TRUE`, while keeping sessions without
  `LOADCOMPLETE` quiet and diagnosable through the existing summary
  columns.
- Added explicit `min_page_n_valid` and `response_filter` options to
  [`compute_staytime_tables()`](https://iqb-research.github.io/eatPrepTBA/reference/compute_staytime_tables.md),
  using a more inclusive default of two observed page stay times while
  keeping coded-response filtering as the default response-row policy.

### documentation

- Updated the log-data vignette to show the environment columns now
  available from
  [`estimate_unit_times()`](https://iqb-research.github.io/eatPrepTBA/reference/estimate_unit_times.md)
  and to document the stay-time threshold recommendation.

## eatPrepTBA 0.9.8.9028 \[2026-08-12\]

### new features

- Started a shared log-analysis layer with
  [`summarise_log_inventory()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_inventory.md)
  for cheap event inventories and
  [`summarise_log_environment()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_environment.md)
  for robust `LOADCOMPLETE` parsing of browser, OS, device, screen size,
  orientation, and initial load time.
- Added
  [`detect_log_anomalies()`](https://iqb-research.github.io/eatPrepTBA/reference/detect_log_anomalies.md)
  and
  [`summarise_log_qc()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_qc.md)
  for structural log reliability checks, including malformed or
  conflicting `LOADCOMPLETE` rows, loading/running inconsistencies,
  connection loss, unresolved focus loss, runtime errors, timestamp
  problems, and page counter inconsistencies.
- Added state-specific log summaries for connections, focus, player
  states, page states, and response/presentation progress via
  [`summarise_log_connections()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_connections.md),
  [`summarise_log_focus()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_focus.md),
  [`summarise_log_player()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_player.md),
  [`summarise_log_pages()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_pages.md),
  and
  [`summarise_log_progress()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_progress.md).
- Added optional log enrichment helpers
  [`add_unit_sizes()`](https://iqb-research.github.io/eatPrepTBA/reference/add_unit_sizes.md),
  [`summarise_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_system_checks.md),
  and
  [`add_system_check_summary()`](https://iqb-research.github.io/eatPrepTBA/reference/add_system_check_summary.md)
  for joining
  [`compute_sizes()`](https://iqb-research.github.io/eatPrepTBA/reference/compute_sizes.md)
  output and summarising system-check data from
  [`get_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/get_system_checks.md)
  or
  [`read_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/read_system_checks.md).

### bug fixes

- Fixed log-analysis edge cases found in review:
  [`summarise_log_environment()`](https://iqb-research.github.io/eatPrepTBA/reference/summarise_log_environment.md)
  now keeps sessions without `LOADCOMPLETE`, valid `LOADCOMPLETE` JSON
  with empty string fields is parsed correctly, repeated focus-loss
  events no longer shorten loss intervals, page completeness
  distinguishes reaching the last page number from observing every
  numeric page number, and final boolean flags default to `FALSE` when
  no corresponding events were logged.
- Restored support for CSV-escaped `LOADCOMPLETE` payloads with doubled
  quotes while preserving valid empty JSON strings, and allowed log
  summary functions to return global summaries when no session
  identifier columns are available.

### documentation

- Added a `Log-Daten` vignette and pkgdown reference entries for the new
  log-analysis workflow.

## eatPrepTBA 0.9.8.9027 \[2026-08-10\]

### new features

- Added structured `validation_problems` output to
  [`get_coding_report()`](https://iqb-research.github.io/eatPrepTBA/reference/get_coding_report.md)
  for Studio Lite `validationProblems[]` details while preserving the
  aggregate `validation` status.
- Added `booklet_label` to
  [`download_units()`](https://iqb-research.github.io/eatPrepTBA/reference/download_units.md)
  so Studio Lite 18.0 can fill the generated booklet `Metadata/Label`,
  and documented the current `<booklet-id>_testtaker.xml` filename.

### changes

- Updated Studio Lite item-metadata preparation for current IQB
  `unit-items` output by reading `sourceVariableId` and
  `sourceVariableUuid`, while keeping legacy `variableId` and
  `variableReadOnlyId` input compatible.
- Stopped carrying retired internal Studio item fields such as
  `item_position`, `item_locked`, and `item_weighting`; use `item_no`
  for item-list order, `item_order` for the Studio/spec `order` value,
  and `variable_pages` from `get_units(..., unit_definition = TRUE)` for
  page locations.

## eatPrepTBA 0.9.8.9026 \[2026-07-15\]

### new features

- Added optional Testcenter 18.0 `ViewSettings` output to
  [`generate_testtakers()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_testtakers.md)
  via `view_settings`, including `theme`, `code_input`, and monitor
  booklet visibility settings.

### changes

- Ensured `ViewSettings` is emitted as proper nested XML below `Login`
  and after any `Booklet` or `Profile` children, while `legacy-16`
  output keeps omitting unsupported current Testcenter nodes.

### tests

- Added regression coverage for current `ViewSettings` XML, legacy
  omission, and invalid view-setting values.

## eatPrepTBA 0.9.8.9025 \[2026-07-14\]

### bug fixes

- Fixed
  [`evaluate_psychometrics()`](https://iqb-research.github.io/eatPrepTBA/reference/evaluate_psychometrics.md)
  for missing category-code completion when internally generated
  response rows lacked Testcenter identifier columns, and made the
  unused-category path robust to incomplete preparation output.
- Ignored unlinked item metadata rows with missing `variable_id` when
  checking psychometric item-variable link uniqueness, and reported them
  separately from genuinely ambiguous links.
- Skipped unlinked item rows with missing `variable_id` when deriving
  item-level stay-time summaries.

### tests

- Added regression coverage for psychometric summaries with categories
  that are present in the coding scheme but absent from observed
  responses.

## eatPrepTBA 0.9.8.9024 \[2026-07-13\]

### new features

- Added current testtakers XML support for `booklet_state`,
  `login_monitor_code`, `booklet_states_columns`, and
  `filter_sub_value`, and guarded against current-mode logins that mix
  `Booklet` and `Profile` children.

### changes

- Updated
  [`generate_testtakers()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_testtakers.md)
  to target Testcenter testtakers XML specification 18.0 by default,
  including the new `w3id.org` schema URL and
  `testtakers_version = "legacy-16"` for older Testcenter 16 output.
- Raised the default
  [`generate_testtakers()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_testtakers.md)
  `app_version` to `"18.0.0"`.
- Clarified
  [`generate_testtakers()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_testtakers.md)
  documentation around the required target table format used by
  project-specific wrappers, and added input checks for required values,
  named custom texts, profile references, and consistent login
  definitions.

### documentation

- Expanded
  [`generate_testtakers()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_testtakers.md)
  documentation and examples for large project-specific `custom_texts`
  lists.

## eatPrepTBA 0.9.8.9023 \[2026-07-08\]

### new features

- Updated metadata preparation to read IQB `metadata-values` 3.0
  structures, including `order`, `raw`, `asText`, language-coded text
  values, vocabulary `annotation`, and `order = -1` hidden profiles,
  while keeping legacy `isCurrent` and `valueAsText` support.

## eatPrepTBA 0.9.8.9022 \[2026-07-05\]

### documentation

- Added a vignette showing how eatPrepTBA communicates with IQB Studio
  APIs through `httr2`, including browser developer tools, bearer-token
  headers, `GET`, `POST`, and `PATCH` examples, metadata extraction, and
  coding-scheme JSON inspection.
- Added anonymized example API response data and Studio screenshots used
  by the API vignette.

## eatPrepTBA 0.9.8.9021 \[2026-07-03\]

### new features

- Added compact `times` sheet support to
  [`prepare_booklets_from_block_design()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_booklets_from_block_design.md)
  with `design`, `block`, `seconds`, and optional `block_group` and
  `leave` columns. Missing or empty `block_group` values fall back to
  the block name, and missing or empty `leave` values default to
  `"allowed"`.

### changes

- Updated
  [`generate_booklets()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklets.md)
  and deprecated
  [`generate_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/generate_booklet.md)
  to target Testcenter booklet XML specification 18.0 by default,
  including the new `w3id.org` schema URL.
- Reworked
  [`configure_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/configure_booklet.md)
  to emit current active BookletConfig keys by default and added
  `booklet_config_version = "legacy-16"` for reproducing older
  Testcenter 16 configuration output.
- Kept deprecated legacy booklet-configuration arguments accepted in
  current mode where they can be mapped to 18.0 settings, with warnings.
- Rejected nested `TimeMax` restrictions during booklet generation
  because nested time constraints are not supported reliably by
  Testcenter.

## eatPrepTBA 0.9.8.9020 \[2026-06-26\]

### changes

- Added and refined input validation across API helpers, XML generation,
  stay-time table preparation, response coding inputs, and shared
  validation helpers.
- Kept response-coding edge cases compatible with current behavior,
  including ordinary data-frame inputs, missing response payload rows,
  and structured empty coded outputs.

## eatPrepTBA 0.9.8.9019 \[2026-06-26\]

### new features

- Added
  [`unpack_response_jsons()`](https://iqb-research.github.io/eatPrepTBA/reference/unpack_response_jsons.md)
  for auto-detecting and unpacking response JSON columns distributed
  across wide response tables, including matching `*_ts` timestamp
  columns and showing progress while JSON payloads are parsed.
- Added
  [`prepare_unpacked_codes()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_unpacked_codes.md)
  to convert code-bearing unpacked slots into the core
  `code_responses(..., prepare = TRUE)` output shape, including
  `code_type` and unnested `value` output for direct binding before
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md).
- These helpers are particularly useful for BKT-like question-slot
  preparation, where coded responses are stored across
  `question_*_content` columns rather than in one `coded` column.
- Added `keep_empty_rows = TRUE` as the default for
  [`unpack_response_jsons()`](https://iqb-research.github.io/eatPrepTBA/reference/unpack_response_jsons.md),
  preserving one empty output row for source rows that do not produce
  unpacked JSON records, and renamed the payload-level empty-cell
  argument to `keep_empty_payloads`.
- Extended `prepare_unpacked_codes(keep_uncoded = TRUE)` to preserve
  source rows that have no target response record, so identifiers such
  as `unit_key` survive BKT-like preparation.

### changes

- Made the
  [`unpack_response_jsons()`](https://iqb-research.github.io/eatPrepTBA/reference/unpack_response_jsons.md)
  progress indicator visible immediately and persistent during long JSON
  parsing runs.
- Relaxed
  [`code_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/code_responses.md)
  input validation so ordinary data frames are accepted and normalised
  internally to tibbles.

## eatPrepTBA 0.9.8.9018 \[2026-06-16\]

### bug fixes

- Fixed
  [`read_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/read_booklet.md)
  for booklet XMLs where `Unit` elements already carry `testlet_id` or
  `testlet_label` attributes, avoiding duplicate-column failures while
  preserving testlet information.

### tests

- Added regression tests for
  [`read_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/read_booklet.md)
  with pre-existing testlet attributes on standalone and nested units.

## eatPrepTBA 0.9.8.9017 \[2026-06-11\]

### new features

- Added `recode_omissions_to_not_reached` to
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  so users can choose whether trailing omission sequences at the end of
  a testlet are recoded as not reached.

### changes

- Kept
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  not-reached detection within each `testlet_no`.

## eatPrepTBA 0.9.8.9016 \[2026-06-11\]

### changes

- Added and corrected input validation across response coding,
  booklet/testtaker generation, metadata, settings, and psychometric
  helper functions.

### internal

- Removed the redundant plain-text `Author` field from `DESCRIPTION`;
  contributor metadata is now maintained via `Authors@R`.

## eatPrepTBA 0.9.8.9015 \[2026-06-11\]

### documentation

- Refreshed the getting-started vignette with IQB Studio login,
  workspace, unit metadata, and coding-scheme walkthroughs.
- Added anonymized example unit data and Studio screenshots used by the
  vignette.

### internal

- Kept the shared RStudio project file tracked in the repository.

## eatPrepTBA 0.9.8.9014 \[2026-06-05\]

### new features

- Added shape-aware diagnostics in
  [`download_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/download_responses.md),
  [`get_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/get_responses.md),
  and
  [`read_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/read_responses.md)
  for changed Testcenter response slot ids. The new `diagnostics`
  argument controls compact, full, or suppressed feedback without
  changing output behavior.
- Let `diagnostics = "none"` suppress missing-payload announcements and
  animated preparation progress while keeping stable preparation
  checkpoint messages.
- Added stable checkpoint messages while reading and combining multiple
  response files.
- Added stable checkpoint messages while checking response payload
  structure before response slot diagnostics are printed.

### changes

- Refined response slot diagnostics to classify subform/state response
  containers separately from standard Testcenter wrapper slots.
- Made compact response slot diagnostics less alarming and less silent
  by confirming OK standard slots and pointing to `diagnostics = "full"`
  when id examples are shortened.
- Kept elapsed-time response preparation completion messages for all
  response diagnostics modes.
- Aligned response report preparation and raw empty-payload
  announcements in
  [`get_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/get_responses.md)
  and
  [`download_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/download_responses.md)
  with the `diagnostics` modes used by
  [`read_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/read_responses.md).

### bug fixes

- Treated the known coded-response slot id `responses` as a special
  response slot, which can occur for stored coded responses such as
  StarS Player data, instead of warning that it is unexpected.
- Restored default response preparation progress indicators for compact
  and full diagnostics while keeping `diagnostics = "none"` free of
  animated progress.

## eatPrepTBA 0.9.8.9013 \[2026-06-05\]

### bug fixes

- Fixed
  [`compute_sizes()`](https://iqb-research.github.io/eatPrepTBA/reference/compute_sizes.md)
  by assigning the intermediate dependency-size table before summarising
  resource sizes.
- Made codebook preparation helpers robust to single-variable and
  single-code JSON structures.

### documentation

- Corrected `WorkspaceTestcenter` slot documentation.

### tests

- Added broad `testthat` coverage for XML readers/generators, response
  and log preparation, metadata/codebook helpers, S4 workspace/login
  methods, mocked API wrappers, and analysis routines.

### internal

- Declared the `methods` dependency used by S4 class exports and
  constructors.
- Reduced `R CMD check` diagnostics for startup messages, Rd files,
  imports, and data-masked column names.
- Added a GitHub Actions workflow for Codecov coverage uploads.

## eatPrepTBA 0.9.8.9012 \[2026-06-02\]

### bug fixes

- Made
  [`prepare_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_coding_scheme.md)
  more robust for missing, partial, and mixed-type schemer payloads.
- Preserved multi-parameter rule expansion and normalized rule
  operators, rule positions, code models, and code identifiers to stable
  output types.
- Made
  [`add_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/add_coding_scheme.md)
  tolerate units with missing coding schemes while preserving the
  original unit rows.
- Kept
  [`read_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/read_booklet.md)
  working for both flat `Units > Unit` and nested
  `Units > Testlet > Unit` booklet structures.

### tests

- Added regression tests for missing coding schemes, incomplete schemer
  columns, multi-parameter rules, mixed rule-position types, and
  coded-response joins.

## eatPrepTBA 0.9.8.9011 \[2026-06-01\]

### new features

- Added focus lost/regained event extraction to
  [`estimate_unit_times()`](https://iqb-research.github.io/eatPrepTBA/reference/estimate_unit_times.md),
  including optional block-aware handling of automatic block switches.
- Improved unit loading summaries with failed loading counts and
  explicit `run_no_load` handling.
- Added warnings when block information from `full_design` cannot be
  joined for automatic block-switch detection.

### tests

- Added regression tests for focus-event durations, automatic
  block-switch handling, failed loading counts, and missing load starts.

## eatPrepTBA 0.9.8.9010 \[2026-05-28\]

### bug fixes

- Fixed
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  so item and unit metadata are matched against the workspace metadata
  profile when Studio returns stale `isCurrent` flags. This preserves
  item metadata such as `Variablenbezeichnung` even when the relevant
  profile is marked as not current in the returned properties JSON.

### tests

- Added regression tests for metadata profiles with stale `isCurrent`
  values.

### internal

- Removed a deprecated dplyr usage in
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
  that produced a lifecycle warning when deriving `unit_has_uuids`.

## eatPrepTBA 0.9.8.9009 \[2026-05-13\]

### new features

- Added
  [`download_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/download_responses.md)
  for retrieving raw response reports from the Testcenter response
  endpoint.
- Added `geometry_variables` and `geometry_variables_ts` columns to
  [`get_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/get_responses.md)
  and
  [`read_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/read_responses.md)
  for Testcenter `geometryVariableCodes` payloads.
- Added aggregate info and warning messages for empty response payloads,
  skipped automatic coding rows, filtered response units, and empty
  response report results.

### changes

- Updated
  [`get_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/get_responses.md),
  [`read_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/read_responses.md),
  and response documentation for the current response report format.

### bug fixes

- Preserved response rows with empty nested response data so units
  without stored responses remain visible in
  [`download_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/download_responses.md),
  [`get_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/get_responses.md),
  and
  [`read_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/read_responses.md).
- Preserved units whose response report payload only contains empty
  coded responses (`responses = []`) so they remain available for
  design-based missing completion.
- Fixed response report edge cases for empty API results, parsed
  `laststate` objects, and `units_filter_off` handling.
- Kept rows with `responses = NA` out of
  [`code_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/code_responses.md)
  before coding-scheme preparation so design-based missing completion in
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  remains responsible for those cases.

### tests

- Added regression tests for response reports with empty nested response
  data.

## eatPrepTBA 0.9.8.9008 \[2026-05-05\]

### new features

- Added
  [`compute_staytime_tables()`](https://iqb-research.github.io/eatPrepTBA/reference/compute_staytime_tables.md)
  for preparing stay-time quantile tables and related report output.
- Restored and documented
  [`layout_staytime_tables()`](https://iqb-research.github.io/eatPrepTBA/reference/layout_staytime_tables.md),
  including a pkgdown entry.

### changes

- Improved
  [`estimate_unit_times()`](https://iqb-research.github.io/eatPrepTBA/reference/estimate_unit_times.md)
  with faster processing, failed loading counts, failed loading times,
  and expanded documentation.

### bug fixes

- Fixed booklet metadata parsing in
  [`read_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/read_booklet.md)
  so metadata with mixed text nodes no longer breaks booklet parsing.
  Added a regression test for this case.

### internal

- Updated package governance metadata in `DESCRIPTION`.

## eatPrepTBA 0.9.8.9007 \[2026-05-04\]

### changes

- Updated
  [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
  for Studio app version `16.0.0`.
- Adjusted Studio authentication handling to read the access token from
  the JSON login response.

### documentation

- Refreshed the generated
  [`login_studio()`](https://iqb-research.github.io/eatPrepTBA/reference/login_studio.md)
  documentation.

## eatPrepTBA 0.9.8.9006 \[2026-02-26\]

### bug fixes

- Fixed
  [`get_system_checks()`](https://iqb-research.github.io/eatPrepTBA/reference/get_system_checks.md)
  for workspaces with no retrievable system-check data.

## eatPrepTBA 0.9.8.9005 \[2026-02-24\]

### new features

- Added
  [`prepare_coded()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_coded.md)
  for preparing coded response data with list-column values.

### changes

- Improved compatibility with STAR Player response data.
- Renamed prepared response status output from `variable_status` to
  `code_status`.

### bug fixes

- Made
  [`get_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/get_responses.md)
  and
  [`get_logs()`](https://iqb-research.github.io/eatPrepTBA/reference/get_logs.md)
  handle successful but empty API responses more gracefully, with
  clearer warnings.

### documentation

- Added
  [`prepare_responses()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_responses.md)
  to the pkgdown configuration.

## eatPrepTBA 0.9.8.9004 \[2026-01-14\]

### internal

- Incremented the development version.
- Corrected author metadata.

## eatPrepTBA 0.9.8.9003 \[2026-01-09\]

### new features

- Added
  [`test_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/test_coding_scheme.md)
  for checking common coding-scheme problems.

### documentation

- Exported and documented
  [`test_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/test_coding_scheme.md).

### internal

- Updated startup/package helper code used by the new coding-scheme
  checks.

## eatPrepTBA 0.9.8.9002 \[2026-01-07\]

### changes

- Adjusted
  [`complete_design()`](https://iqb-research.github.io/eatPrepTBA/reference/complete_design.md)
  missing-code handling so `-94` remains available for missing-by-design
  cases and `-93` is used for no-code cases.

## eatPrepTBA 0.9.8.9001 \[2025-12-15\]

### new features

- Made
  [`get_design()`](https://iqb-research.github.io/eatPrepTBA/reference/get_design.md)
  available as a top-level exported function.

### bug fixes

- Fixed
  [`prepare_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/prepare_coding_scheme.md).

### documentation

- Updated Studio login and codebook documentation.
- Updated README/pkgdown links to the `iqb-research` repository
  location.
- Added the package logo and refreshed package site configuration.

### internal

- Updated contributor metadata.

## eatPrepTBA 0.9.8.9000 \[2025-11-04\]

### new features

- Added support in
  [`change_unit_settings()`](https://iqb-research.github.io/eatPrepTBA/reference/change_unit_settings.md)
  for changing unit metadata such as unit keys, names, descriptions,
  player/editor/schemer versions, groups, and states.

### changes

- Updated Studio login handling used by the unit-setting workflow.

### documentation

- Updated display and documentation for the changed unit-setting
  behavior.
