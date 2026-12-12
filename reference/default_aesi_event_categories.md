# Default AESI event category definitions

Generic adverse-events-of-special-interest (AESI) category map used by
the module. Categories are labeled `AESI01`–`AESI08` with corresponding
`PARAMCD` values. All categories use CDISC-style `AESIxxFL` flags
(`Y`/`N`):

- `AESI01`–`AESI02`: composite flag baskets

- `AESI03`–`AESI08`: preferred-term (PT) flags (one PT per flag)

## Usage

``` r
default_aesi_event_categories()
```

## Value

A data frame of category definitions.
