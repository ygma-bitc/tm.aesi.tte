# Derive a mock ADAETTE from ADSL / ADAE

Includes every default AESI category that has at least one matching ADAE
record. Empty baskets are omitted from the PARAMCD dropdown.

## Usage

``` r
derive_mock_adaette(
  adsl,
  adae,
  event_categories = default_aesi_event_categories()
)
```

## Arguments

- adsl:

  Standardized ADSL.

- adae:

  Standardized ADAE.

- event_categories:

  Category map; defaults to
  [`default_aesi_event_categories()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/default_aesi_event_categories.md).

## Value

An ADAETTE-like data frame.
