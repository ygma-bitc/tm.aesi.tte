# First candidate variable that exists in a data frame

First candidate variable that exists in a data frame

## Usage

``` r
resolve_first_present_var(df, candidates)
```

## Arguments

- df:

  A data frame.

- candidates:

  Character vector of variable names in priority order; `NULL` / `NA`
  entries are ignored.

## Value

`character(1)` name of the first candidate present in `df`, or `NULL`.
