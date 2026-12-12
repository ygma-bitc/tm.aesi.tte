# Format a p-value with a `sprintf()` pattern

Values that would be displayed as zero are shown as `<` the smallest
representable value (e.g. `"<0.0001"` for `"%.4f"`).

## Usage

``` r
format_pvalue(p, pval_format = "%.4f")
```

## Arguments

- p:

  `numeric(1)` p-value; `NA` returns the not-estimable label.

- pval_format:

  `character(1)` [`sprintf()`](https://rdrr.io/r/base/sprintf.html)
  pattern containing one `%f`.

## Value

`character(1)`.
