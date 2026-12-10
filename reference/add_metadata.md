# Add metadata to units

Adds unit and item metadata using the same vocabulary snapshot as
[`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md).
Only filtering or
[`add_coding_scheme()`](https://iqb-research.github.io/eatPrepTBA/reference/add_coding_scheme.md)
should be applied before this operation. Published vocabulary labels and
codes determine the displayed `Code Title`. With
`metadata_details = TRUE`, original values, annotations and resolution
statuses are exposed in `unit_metadata_details` and
`item_metadata_details`. The row-bound `metadata_original` list-column
preserves the information needed for later processing in either mode and
should be retained unchanged. Fields remain list-columns if any selected
workspace profile permits multiple values. A field name that is unique
within its profile remains a shared output column across workspaces,
even if IDs differ or another profile has a collision. Names that
collide within a profile or with item identity columns are qualified;
field IDs remain available in the optional details and extracted
definitions. Output columns are created only for fields present in the
active source metadata, including explicitly empty fields. Missing
multiple selections remain `NULL` list elements; a present entry without
a display value retains `NA`. Field columns follow their first
appearance in the source metadata. Single-valued fields export identical
selections once and ignore empty entries alongside populated selections.
Otherwise one `NA` remains, including in shared list-columns. All
original records remain in the details. Conflicting values cause an
error identifying the workspace, unit, item (if applicable), and field.
A complete compatible snapshot is reused without another request. If one
must be loaded, all required resources must succeed, or a complete
previous snapshot is used with a warning. Without either, the operation
fails without a partial result.

## Usage

``` r
add_metadata(units, metadata_details = FALSE)
```

## Arguments

- units:

  Tibble holding units retrieved from
  [`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md).

- metadata_details:

  Logical. Include the original-value and resolution detail tables?
  Defaults to `FALSE`. Original information is retained internally
  regardless of this option.

## Value

A tibble with `unit_metadata` and `item_metadata`. Corresponding
`*_metadata_details` list-columns are included only when requested.
[`extract_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/extract_metadata.md)
returns the field definitions and factor levels for these displayed
values.
