# Get multiple units with resources

This function returns the unit information for multiple units. Current
Studio Lite versions store item-variable links as
`sourceVariableId`/`sourceVariableUuid`; eatPrepTBA returns them as
`variable_id` and `variable_ref`. Older locally stored metadata with
`variableId`/`variableReadOnlyId` is still read for backward
compatibility. Retired internal fields such as `position`, `locked`, and
`weighting` are ignored. Use `item_no` for the row order in the item
list, `item_order` for the Studio/spec `order` value, and call
`get_units(..., unit_definition = TRUE)` when page locations via
`variable_pages` are needed. VariableInfo 1 and 2 records may coexist in
a workspace. Known uppercase VariableInfo 2 type and format values are
returned with their legacy spelling (for example, `NO_VALUE` becomes
`no-value` and `TEXT_SELECTION` becomes `text-selection`); unknown
values retain their spelling. Missing formats become empty strings;
omitted value lists are handled like empty lists. VariableInfo 2 has no
page field, so `variable_page` is `NA` for those records. When unit
definitions are retrieved,
[`add_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/add_coding_scheme.md)
uses the extracted locations in preference to legacy page fields.
Vocabulary values are resolved by concept ID against a shared metadata
snapshot. Published notations and titles use the form `Code Title`,
including Leitidee and primary/secondary educational standards. Original
Studio values and annotations remain separate in `metadata_original`;
`metadata_details = TRUE` also exposes them in the profile tables. This
option changes the returned view, not the metadata requests or
interpretation. Online updates re-read complete current metadata, even
if its change timestamp is unchanged. Definitions and other cached
resources keep their own update rules. `metadata_source` distinguishes
current API data (`current`, including explicit empty metadata),
retained previous data (`cached`), and absent data (`missing`).
Previously exported metadata are restored from their retained originals,
or from older detail tables and item identities, when the API omits
metadata. These already prepared data remain prepared even with
`metadata = FALSE`. Older exports without original records or detail
tables cannot serve as a fallback and cause an explicit error in this
case. Workspace settings must be retrieved successfully before
refreshing units; a failed settings request aborts without replacing
existing units. A failed metadata lookup can reuse a compatible complete
previous snapshot with a warning. Without one, raw metadata remain
available with unresolved status;
[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md)
requires a complete snapshot before producing an export.

## Usage

``` r
get_units(
  workspace,
  units = NULL,
  metadata = TRUE,
  unit_definition = FALSE,
  metadata_details = FALSE
)

# S4 method for class 'WorkspaceStudio'
get_units(
  workspace,
  units = NULL,
  metadata = TRUE,
  unit_definition = FALSE,
  metadata_details = FALSE
)
```

## Arguments

- workspace:

  [Workspace](https://iqb-research.github.io/eatPrepTBA/reference/Workspace-class.md).
  Workspace information necessary to retrieve unit information and
  resources from the API.

- units:

  Tibble. Recently queried units of this workspace that should be
  updated. Please note that units that are no longer in the workspace
  will automatically be deleted by the procedure.

- metadata:

  Logical. Should the metadata be added? Defaults to `TRUE`.

- unit_definition:

  Logical. Should the unit definition be added? Defaults to `FALSE`.
  This function also infers the pages of the variables from the unit
  definition.

- metadata_details:

  Logical. Include original values, annotations and resolution statuses
  in the profile tables? Defaults to `FALSE`, which returns their
  compact six-column unit and seven-column item views. Originals for
  prepared profiles remain in `metadata_original` for subsequent
  processing regardless of this setting.

## Value

A tibble.

## Functions

- `get_units(WorkspaceStudio)`: Get multiple unit information and coding
  schemes in a given Studio workspace
