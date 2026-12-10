# Extract metadata profiles from units with metadata

Extracts the field definitions and factor levels for metadata generated
by
[`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md).
Definitions include fields without source entries, which do not create
output columns. `profile_name` is the field's output column name;
`profile_entry_id` identifies the field independently of its label. The
levels include preserved values of concepts that are no longer
published. The optional `metadata_snapshot` entry describes the
resources used to resolve the values. Annotations and original values
can be exposed in the corresponding `*_metadata_details` list-columns
with `add_metadata(..., metadata_details = TRUE)`; they are not included
in the controlled factor levels.

## Usage

``` r
extract_metadata(units)
```

## Arguments

- units:

  Tibble holding units retrieved from
  [`get_units()`](https://iqb-research.github.io/eatPrepTBA/reference/get_units.md)
  and prepared with
  [`add_metadata()`](https://iqb-research.github.io/eatPrepTBA/reference/add_metadata.md).

## Value

A list containing the tibbles `ws_settings`, `item_md_profile`, and
`unit_md_profile`, and `metadata_snapshot` when available.
