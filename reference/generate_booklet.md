# Generates booklets XML from unit information

**\[deprecated\]**

## Usage

``` r
generate_booklet(
  booklet_id,
  booklet_label,
  booklet_description = NULL,
  booklet_configuration = NULL,
  units = NULL,
  testlets = NULL,
  app_version = "16.0.2",
  login = NULL,
  booklet_config_version = c("18.1", "18.0", "legacy-16"),
  custom_texts = NULL,
  calculator = FALSE,
  journal_lines = 0L
)
```

## Arguments

- booklet_id:

  Character. `Id` of the booklet to be generated.

- booklet_label:

  Character. `Label` of the booklet to be generated.

- booklet_description:

  Character. `Description` of the booklet to be generated. Defaults to
  `NULL`.

- booklet_configuration:

  A list that can be submitted to
  [`configure_booklet()`](https://iqb-research.github.io/eatPrepTBA/reference/configure_booklet.md).

- units:

  Tbd.

- testlets:

  Tbd.

- app_version:

  Version of the target Testcenter instance. Defaults to `"16.0.0"`.

- login:

  Target Testcenter instance. If it is available, the `app_version` will
  be overwritten.

- booklet_config_version:

  Booklet configuration and XML schema version. Defaults to `"18.1"`.
  `"18.0"` selects the previous schema with the same configuration keys.
  `"legacy-16"` uses the legacy Testcenter 16 key set and the raw-GitHub
  schema URL for `app_version`.

- custom_texts:

  Optional named list of Testcenter custom text keys and replacement
  strings. These are emitted as booklet-level `CustomText` nodes
  directly after `Metadata`.

- calculator:

  Logical. Whether to include a calculator in this booklet. Defaults to
  `FALSE`. Requires `booklet_config_version = "18.1"` when enabled.

- journal_lines:

  Non-negative whole number of journal lines displayed in the calculator
  widget. Missing values are not allowed. Defaults to `0`.

## Value

A booklet XML.
