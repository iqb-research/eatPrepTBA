# Studio metadata and vocabulary snapshots

[`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
resolves a vocabulary selection by its concept ID. Current published
codes and titles determine the display, for example
`5 Leitidee Daten und Zufall` or `3.1.1 Primaerstandard`. Secondary
standards remain separate selections with their own IDs, numbers and
titles, in their saved selection order.

## Reading and exporting

``` r

units <- get_units(workspace)
units$items_profiles[[1]]

units_md <- add_metadata(units)
units_md$item_metadata[[1]]
definitions <- extract_metadata(units_md)

# Opt in to original texts, annotations, and resolution diagnostics.
units_detailed <- get_units(workspace, metadata_details = TRUE)
units_md_detailed <- add_metadata(units, metadata_details = TRUE)
units_md_detailed$item_metadata_details[[1]]
```

`unit_profiles` and `items_profiles` are long tables: one row per
selected value. By default,
[`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
retains their historical columns: `profile_id`, `profile_is_current`,
`profile_order`, `profile_name`, `value_id`, and `value_text`, plus
`item_no` for item profiles. Codes and current titles remain in
`value_text`. The additional columns below are exposed with
`metadata_details = TRUE`.

[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
returns the familiar wide `unit_metadata` and `item_metadata` tables.
With `metadata_details = TRUE`, it also includes parallel
`*_metadata_details` long tables linking each output field, concept and
source. The argument controls the output of each call independently; it
does not change resolution, validation or resource requests. A compact
result can be passed back to
`add_metadata(..., metadata_details = TRUE)` without downloading the
metadata again when its snapshot remains compatible.

In both modes, wide tables create columns only for fields that occur in
the active source metadata of the selected units or items. A field that
was supplied but is empty remains a column, even if all its values are
`NA`. Unused profile definitions do not add empty columns; the complete
definitions remain available through
[`extract_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/extract_metadata.md).
In multiple-value list-columns, an absent selection is `NULL`, while a
present entry without a display value retains `NA`. This also applies to
an empty single-value field when another workspace permits multiple
values for the same output column. Field columns follow their first
appearance in the source metadata, including columns containing only
`NA`.

Both modes retain a `metadata_original` list-column with the full
source-backed profile tables and item inventory for each unit. Keep this
internal column unchanged: it carries the originals through filtering,
reordering and RDS storage without putting diagnostic columns into the
public profile tables. A missing or misassigned original record is an
error, not permission to reinterpret a generated display as an original
Studio label. Historical objects without these records continue to use
their existing full profile/detail tables when available.

| Column | Meaning |
|:---|:---|
| `profile_id`, `profile_entry_id` | Profile and stable field identity; field labels are not identifiers. |
| `value_id`, `value_index` | Selected concept and its position within the field. |
| `value_text` | Display determined by the available snapshot, formatted as `Code Title`. |
| `value_notation` | Code used in that display, as a character string. |
| `value_saved_label` | Localized original label, including the legacy `text` fallback. |
| `value_saved_display` | Original display that can be unambiguously assigned to this selection. |
| `value_raw_annotation` | Original localized annotation, even when it matches a code. |
| `value_annotation` | Separate annotation that has not been matched to a current published code. |
| `annotation_status` | `none`, `notation` (matches a published code), or `ambiguous`. Matching is evidence, not proof of historical human intent. |
| `value_status` | `scalar`, `unresolved`, `resolved`, `concept_missing`, `label_missing`, `unavailable`, or `ambiguous`. |
| `value_source` | Original selection and display data, including available languages. |
| `profile_output_name` | Disambiguated exported field name, available in the detail tables. |

A note such as `Eigener Hinweis` stays separate from a controlled label.
A saved display containing only that note stays out of controlled values
and factor levels even when the published concept has neither a title
nor a code. A numeric annotation such as `5` cannot by itself prove what
its author intended. The original is retained even if a current
vocabulary confirms that `5` is also a published notation.

Field names that are unique within their own profile remain shared
output columns across workspaces. For example, `Itemformat` stays one
column even if different profiles assign different field IDs to it.
Resolution, cardinality checks and factor levels still use each
profile’s own field definition. The IDs are available in the optional
metadata details and extracted definitions. If distinct fields within a
profile normalize to the same name, or a field name conflicts with an
item identity column, the export qualifies the names to keep the values
separate. A collision in one profile does not rename unambiguous fields
in other profiles. The definition tables expose both the output name and
the original name. A legacy field without an ID can only be matched by
an unambiguous name.

## Current values and original values

Version 0.9.8.9054 intentionally changes the saved-display priority
introduced in PR \#115. If Studio saved `3 Alter Titel`, but the
selected concept now publishes code `4` and title `Neuer Titel`, the
current display is `4 Neuer Titel`. The saved text remains in the source
columns.

Formatting is uniform: `{3.1} Titel` and `3.1: Titel` do not become
independent controlled categories solely because of punctuation. Codes
are never converted to numbers; `3.1.1`, `IV` and `L 5` are valid
character codes.

For educational standards only, a number in the published label can
supply a legacy code when the vocabulary has no structured notation.
Ordinary titles beginning with a number are not treated as this legacy
case.

A successfully retrieved concept without a notation loses a previously
generated prefix. A missing concept instead preserves its original
display and is marked `concept_missing`. A missing published title can
preserve the original title and is marked `label_missing`. Neither is
confused with a failed request.

## Snapshot lifecycle and failures

The `metadata_snapshot` attribute contains serializable profile
definitions, vocabularies, a version, retrieval time, completeness and
stale status. It contains no authentication session. Each required
resource is loaded once per operation; documented HTTP retries are
separate attempts at the same resource.

[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
reuses a complete compatible attached snapshot. It therefore does not
combine fresh labels with codes resolved from an earlier revision.
Workspace settings must be retrieved successfully before
[`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
refreshes units. If that request fails, the operation aborts and leaves
the caller’s existing units unchanged; unavailable settings cannot
establish which metadata profiles currently apply. A successful response
without configured profiles remains valid. With
`get_units(..., metadata = FALSE)`, raw metadata are parsed and one
complete snapshot is obtained when
[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
is called.

``` r

units <- get_units(workspace, units = units)  # refresh sources and vocabularies
units_md <- add_metadata(units)              # reuse this snapshot
saveRDS(units, "units.rds")                  # snapshot is serializable
```

An online refresh reprocesses complete current Studio metadata even when
its timestamp has not changed. All related item tables use the same
current item order. Missing raw metadata do not erase cached tables;
explicitly empty metadata do. The unit column `metadata_source` reports
`current` (including explicitly empty data), `cached` (retained because
the API omitted metadata), or `missing` (no current or previous source).
This also applies when parsing is deferred with `metadata = FALSE`.
Unrelated caller attributes are preserved across refreshes. If the
previous object came from
[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md),
omitted API metadata are restored from `metadata_original`, or from
historical original detail tables and the complete item inventory. Such
an object remains prepared even with `metadata = FALSE`. Older exports
without these sources cannot safely reconstruct selections and cause a
clear error; current API data, including explicitly empty data, still
take precedence. Definitions are reused when their revision is
unchanged. Prepared `unit_codes` are retained only while every included
coding dependency is unchanged: existing downstream functions interpret
this column as a complete cache.

A request can be retried once after a transport failure or HTTP 429/503.
Individual requests have a ten-second timeout; excessive
server-requested waits are rejected. The retry budget is bounded per
resource. Total time also depends on the number of distinct resources,
rather than the number of selected values.

If refreshing fails, a compatible last complete snapshot can be reused
with a warning and `stale = TRUE`. Partial new downloads are discarded.
When no compatible complete snapshot exists,
[`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
can retain unresolved raw metadata with a warning;
[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
must obtain the required data or fails clearly. A failed call does not
modify its input or publish a partial snapshot.

Inspect the error’s resource and underlying cause, restore connectivity,
and retry. A successful refresh clears stale status. An error on the
right-hand side of `units_md <- add_metadata(units)` does not assign a
new result; a previously existing `units_md` can still refer to older
data.

Malformed vocabulary labels, such as a language value containing
`[null]`, are invalid resource data and follow this same fallback/error
policy. Missing labels are a separate state. Vocabulary query parameters
and escaped path separators are preserved when locating the
publication’s `index.json`. Notations accept text and numeric legacy
codes, including flat arrays of such codes. Booleans, objects and nested
arrays are invalid resources and trigger the same snapshot fallback
before they can become exported text or factor levels.

## Factors and migration

[`extract_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/extract_metadata.md)
retains its `ws_settings`, `item_md_profile` and `unit_md_profile`
entries, and includes the attached snapshot when available. Per-field
factor levels contain the published controlled displays and preserved
values actually exported for that field. Annotations are available in
the details and do not silently become categories.

``` r

definitions <- extract_metadata(units_md)$item_md_profile
field <- definitions[definitions$profile_entry_id == "secondary_standards", ]
allowed <- levels(field$metadata_levels[[1]]$value_label)
factor(selected_displays, levels = allowed)
```

Old saved objects without field IDs or source columns are handled
conservatively. A unique field-name match can establish identity, but
two conflicting matches produce a diagnostic asking for a Studio
refresh. Existing display text is preserved as historical display, not
relabeled as an original Studio label. Refreshing online is preferred
when the source is available.
