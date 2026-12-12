# Prepare datasets for the AESI event summary

Filters the analysis populations, selects the ADAE / ADAETTE records for
the chosen category, and resolves the configurable ADAE variables used
by the T2, T4 and T5 sections (see
[`resolve_aesi_variables()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/resolve_aesi_variables.md)).
Missing optional variables do not raise an error; the affected sections
are flagged in `$vars$section_status`. A missing category filter column
(for example `AESI05FL`) does the same for the adverse-event sections
instead of counting every adverse event. Preferred-term matching is
exact.

## Usage

``` r
prep_aesi_tte_data(
  adsl,
  adae,
  adaette,
  paramcd,
  arm_var = "TRT01A",
  subject_var = "USUBJID",
  paramcd_var = "PARAMCD",
  param_var = "PARAM",
  cnsr_var = "CNSR",
  aedecod_var = "AEDECOD",
  population_var = "SAFFL",
  population_value = "Y",
  ae_population_var = "SAFFL",
  ae_treatment_emergent_var = "TRTEMFL",
  ae_treatment_emergent_value = "Y",
  ae_duration_var = "AEDUR_MON",
  ae_duration_fallback_var = "ADURN",
  ae_duration_divisor = 30.4375,
  aval_var = "AVAL",
  ae_outcome_var = "AEOUT",
  ae_outcome_fallback_vars = NULL,
  ae_outcome_detail_var = NULL,
  ae_treatment_flag_var = "AECONTRT",
  ae_treatment_flag_fallback_vars = NULL,
  event_categories = default_aesi_event_categories(),
  param_to_aedecod_fn = default_param_to_aedecod
)
```

## Arguments

- adsl, adae, adaette:

  Data frames.

- paramcd:

  (`character(1)`) Selected PARAMCD in `adaette`.

- arm_var:

  (`character(1)`) Treatment / grouping variable in ADSL.

- subject_var:

  (`character(1)`) Subject identifier variable.

- paramcd_var:

  (`character(1)`) PARAMCD variable in the TTE dataset.

- param_var:

  (`character(1)`) PARAM variable in the TTE dataset.

- cnsr_var:

  (`character(1)`) Censor variable in the TTE dataset.

- aedecod_var:

  (`character(1)`) Preferred-term variable in ADAE / ADAETTE.

- population_var:

  (`character(1)` or `NULL`) ADSL population flag.

- population_value:

  (`character(1)`) Population flag value to keep.

- ae_population_var:

  (`character(1)` or `NULL`) ADAE population flag.

- ae_treatment_emergent_var:

  (`character(1)` or `NULL`) TEAE flag variable.

- ae_treatment_emergent_value:

  (`character(1)`) TEAE flag value to keep.

- ae_duration_var:

  (`character(1)`) Preferred ADAE event-duration variable in months,
  used by T2. Default `"AEDUR_MON"`.

- ae_duration_fallback_var:

  (`character(1)` or `NULL`) Day-based ADAE duration variable (default
  `"ADURN"`) used when `ae_duration_var` is absent; its values are
  divided by `ae_duration_divisor`. If neither variable exists, T2 is
  shown as "Not available".

- ae_duration_divisor:

  (`numeric(1)`) Divisor used when converting day durations to months.

- aval_var:

  (`character(1)`) Analysis value variable for TTE summaries.

- ae_outcome_var:

  (`character(1)`) ADAE outcome variable for T4. Defaults to the CDISC
  variable `"AEOUT"`. Raw CDISC terms (e.g.
  `"NOT RECOVERED/NOT RESOLVED"`) and display labels (e.g.
  `"Not recovered"`) are both recognized, case-insensitively.

- ae_outcome_fallback_vars:

  (`character` or `NULL`) Optional variables tried, in order, when
  `ae_outcome_var` is not present in ADAE. Defaults to `NULL`. If none
  is present, T4 is shown as "Not available" (no error).

- ae_outcome_detail_var:

  (`character(1)` or `NULL`) Optional ADAE variable (e.g.
  `"AE_OUTCOME_DETAIL"`) that splits the outcomes listed in
  `t4_trt_outcomes` into sub-rows whose values are given by
  `t4_trt_filter`. `NULL` (default) disables the sub-rows; a variable
  that is not found in ADAE is ignored with a footnote.

- ae_treatment_flag_var:

  (`character(1)`) ADAE flag for T5 (events that received treatment).
  Defaults to the CDISC variable `"AECONTRT"`. `Y`/`N` and `Yes`/`No`
  values are both accepted.

- ae_treatment_flag_fallback_vars:

  (`character` or `NULL`) Optional variables tried, in order, when
  `ae_treatment_flag_var` is not present in ADAE. Defaults to `NULL`. If
  none is present, T5 is shown as "Not available".

- event_categories:

  Data frame of category definitions; see
  [`default_aesi_event_categories()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/default_aesi_event_categories.md).

- param_to_aedecod_fn:

  (`function`) Mapper from PARAM to AEDECOD.

## Value

A list with `anl_ae`, `anl_tte` (events only), `tte_all` (events and
censored records of the selected PARAMCD), `alt_counts_df`,
`event_spec`, `cat_label`, `arm_var`, `arm_levels` and `vars` (resolved
variables and section availability).

## Examples

``` r
data <- make_synthetic_aesi_data()
prepped <- prep_aesi_tte_data(data$ADSL, data$ADAE, data$ADAETTE, paramcd = "AESI01")
prepped$cat_label
#> [1] "AESI01"
```
