# Resolve configurable ADAE / ADAETTE variables and section availability

Chooses, per analysis section, the variable that will actually be used
and records whether the section can be built from the supplied data.
Missing variables never raise an error here; the affected section is
flagged as unavailable together with a human-readable reason.

## Usage

``` r
resolve_aesi_variables(
  adae,
  adaette,
  ae_outcome_var = "AEOUT",
  ae_outcome_fallback_vars = NULL,
  ae_outcome_detail_var = NULL,
  ae_treatment_flag_var = "AECONTRT",
  ae_treatment_flag_fallback_vars = NULL,
  ae_duration_var = "AEDUR_MON",
  ae_duration_fallback_var = "ADURN",
  aval_var = "AVAL"
)
```

## Arguments

- adae, adaette:

  Data frames.

- ae_outcome_var, ae_outcome_fallback_vars:

  Preferred and fallback T4 outcome variables (first one present in
  `adae` wins).

- ae_outcome_detail_var:

  Optional T4 sub-row variable.

- ae_treatment_flag_var, ae_treatment_flag_fallback_vars:

  Preferred and fallback T5 treatment-flag variables.

- ae_duration_var, ae_duration_fallback_var:

  Preferred month-based and fallback day-based T2 duration variables.

- aval_var:

  T3 analysis value variable in `adaette`.

## Value

A list with the resolved variable names (`NULL` when unavailable),
`duration_source` (day-based variable to convert, or `NULL`),
`section_status` (named list `T1`-`T5` with `available` / `reason`), and
`notes` (character vector of informational messages).
