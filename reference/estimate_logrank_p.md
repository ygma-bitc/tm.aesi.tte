# Log-rank test p-value for two arms

Log-rank test p-value for two arms

## Usage

``` r
estimate_logrank_p(d)
```

## Arguments

- d:

  Output of
  [`prepare_tte_comparison_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/prepare_tte_comparison_data.md)
  restricted to the reference arm and one active arm (reference arm is
  the first factor level).

## Value

`numeric(1)` p-value, or `NA_real_` when not estimable.
