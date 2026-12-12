# Compare every active arm with the reference arm

Compare every active arm with the reference arm

## Usage

``` r
compute_tte_comparison(
  tte,
  arm_var,
  arm_levels,
  ref_arm = NULL,
  aval_var = "AVAL",
  cnsr_var = "CNSR"
)
```

## Arguments

- tte:

  Data frame with the selected PARAMCD (events and censored records).

- arm_var, aval_var, cnsr_var:

  Variable names in `tte`.

- arm_levels:

  Character vector of arms with participants (defines the comparison set
  and order).

- ref_arm:

  `character(1)` or `NULL`; see
  [`resolve_ref_arm()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/resolve_ref_arm.md).

## Value

A list with `ref_arm`, `note` and `results`, a data frame with one row
per active arm: `arm`, `hr`, `lcl`, `ucl`, `pvalue`, `n`, `events`.
`results` has zero rows when fewer than two arms are available.
