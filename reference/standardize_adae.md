# Standardize an ADAE-like data frame for the AESI module

Derives CDISC-style `AESI01FL`–`AESI08FL` flags when absent:

- `AESI01FL`: composite flag basket (Pruritus / Rash preferred terms)

- `AESI02FL`: composite flag basket (Nausea / Vomiting preferred terms)

- `AESI03FL`–`AESI08FL`: one preferred-term flag each Matching on
  `AEDECOD` is case-insensitive for public CDISC Pilot-style inputs.

## Usage

``` r
standardize_adae(adae, adsl)
```

## Arguments

- adae:

  A data frame with at least `USUBJID`.

- adsl:

  Standardized ADSL used to back-fill treatment.

## Value

A standardized ADAE data frame.

## Details

Outcome and treatment variables (`AEOUT`, `AE_OUTCOME`,
`AE_OUTCOME_DETAIL`, `AECONTRT`, `AE_TRT_FL`, ...) are passed through
unchanged and never fabricated; absent variables are handled by the
module's configurable `ae_*_var` arguments.
