# Map CDISC-style AEOUT values to module T4 labels

Recognized terms (case-insensitive) are mapped to the display labels
used by T4; unrecognized values are returned unchanged.

## Usage

``` r
normalize_aeout(x)
```

## Arguments

- x:

  Character vector of outcome values (e.g. `AEOUT`).

## Value

Character vector of the same length.
