# T3 analysis function: summary of time to first event, optionally followed by hazard-ratio and log-rank rows

T3 analysis function: summary of time to first event, optionally
followed by hazard-ratio and log-rank rows

## Usage

``` r
a_tte_desc(
  df,
  .var,
  .N_col,
  aval_var = "AVAL",
  .spl_context = NULL,
  comparison = NULL,
  show_hr = FALSE,
  show_pvalue = FALSE,
  pval_format = "%.4f",
  ...
)
```

## Arguments

- .spl_context:

  Split context supplied by `rtables`; used to identify the arm of the
  column being filled.

- comparison:

  Output of
  [`compute_tte_comparison()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/compute_tte_comparison.md)
  or `NULL`.

- show_hr, show_pvalue:

  (`logical(1)`) Append the HR / p-value rows.

- pval_format:

  (`character(1)`) [`sprintf()`](https://rdrr.io/r/base/sprintf.html)
  pattern for the p-value.
