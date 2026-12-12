# Cox proportional hazards HR with Wald 95% CI for two arms

Cox proportional hazards HR with Wald 95% CI for two arms

## Usage

``` r
estimate_cox_hr(d)
```

## Arguments

- d:

  Output of
  [`prepare_tte_comparison_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/prepare_tte_comparison_data.md)
  restricted to the reference arm and one active arm (reference arm is
  the first factor level).

## Value

A list with `hr`, `lcl`, `ucl` (numeric, `NA` when not estimable).
