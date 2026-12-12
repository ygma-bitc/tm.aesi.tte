# Placeholder analysis function for sections that cannot be built

Emits a single labelled row with empty cells so that the section stays
visible (and [`rbind()`](https://rdrr.io/r/base/cbind.html)-compatible)
in the final table.

## Usage

``` r
a_section_unavailable(df, .var, .N_col, reason = "variable not found", ...)
```
