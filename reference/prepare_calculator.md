# Prepare calculator configuration for booklet XML

Prepare calculator configuration for booklet XML

## Usage

``` r
prepare_calculator(calculator = FALSE, journal_lines = 0L)
```

## Arguments

- calculator:

  Logical. Whether to include the calculator.

- journal_lines:

  Non-negative whole number of journal lines displayed in the
  calculator. Missing values are not allowed. Defaults to `0`.

## Value

A list containing the calculator configuration or NULL if disabled.
