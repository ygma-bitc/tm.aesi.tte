# Prepare time-to-event records for the arm comparison

Maps CDISC censoring to an event indicator (`event = CNSR == 0`), drops
records with a missing time or arm, removes arms without participants
and sets `ref_arm` as the baseline level with
[`stats::relevel()`](https://rdrr.io/r/stats/relevel.html).

## Usage

``` r
prepare_tte_comparison_data(
  tte,
  arm_var,
  ref_arm,
  aval_var = "AVAL",
  cnsr_var = "CNSR"
)
```

## Arguments

- tte:

  Data frame with the selected PARAMCD (events and censored records).

- arm_var, aval_var, cnsr_var:

  Variable names in `tte`.

- ref_arm:

  `character(1)` reference arm (must be present in `tte`).

## Value

A data frame with columns `time`, `event` (logical) and `arm` (factor,
reference level first).
