# teal Module: Summary of Time-to-Event TEAEs and AESI Events

Interactive teal module for summarization of treatment-emergent adverse
events (TEAEs) and time-to-first-event (TTE) outcomes by clinically
defined categories (AESI flags and preferred-term baskets). Tables are
built with [rtables](https://insightsengineering.github.io/rtables/) for
exploratory clinical review.

## Usage

``` r
tm_t_aesi_tte(
  label,
  cat,
  adsl_name = "ADSL",
  ae_name = "ADAE",
  tte_name = "ADAETTE",
  group_vars = c(`Actual Treatment` = "TRT01A"),
  show_total = TRUE,
  output_tables = c("T1", "T2", "T3", "T4", "T5"),
  subject_var = "USUBJID",
  paramcd_var = "PARAMCD",
  param_var = "PARAM",
  cnsr_var = "CNSR",
  aedecod_var = "AEDECOD",
  ae_duration_var = "AEDUR_MON",
  ae_duration_fallback_var = "ADURN",
  ae_duration_divisor = 30.4375,
  aval_var = "AVAL",
  ae_outcome_var = "AEOUT",
  ae_outcome_fallback_vars = NULL,
  ae_outcome_detail_var = NULL,
  ae_treatment_flag_var = "AECONTRT",
  ae_treatment_flag_fallback_vars = NULL,
  contrt_levels = c("Yes", "No"),
  t4_trt_filter = c("With Treatment", "Without Treatment"),
  t4_trt_filter_choices = t4_trt_filter,
  outcome_levels = .default_outcome_levels,
  t4_trt_outcomes = .default_t4_trt_outcomes,
  population_var = "SAFFL",
  population_value = "Y",
  ae_population_var = "SAFFL",
  ae_treatment_emergent_var = "TRTEMFL",
  ae_treatment_emergent_value = "Y",
  show_hr = FALSE,
  show_pvalue = FALSE,
  ref_arm = NULL,
  pval_format = "%.4f",
  event_categories = default_aesi_event_categories(),
  section_choices = .default_section_choices,
  param_to_aedecod_fn = default_param_to_aedecod,
  footnotes = character(0)
)
```

## Arguments

- label:

  (`character(1)`) Module label shown in the teal UI.

- cat:

  (`picks`) Category selector from
  [`teal.picks::picks()`](https://insightsengineering.github.io/teal.picks/latest-tag/reference/picks.html),
  usually built with
  [`aesi_category_picks()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/aesi_category_picks.md).
  The dataset is fixed (omitted from the collapsed badge summary via
  `picks_srv(..., clip_fixed = TRUE)`),
  [`variables()`](https://insightsengineering.github.io/teal.picks/latest-tag/reference/picks.html)
  keeps the `PARAMCD` variable visible, and
  [`values()`](https://insightsengineering.github.io/teal.picks/latest-tag/reference/picks.html)
  chooses one parameter code. The dataset name must match `tte_name` and
  the variable must match `paramcd_var`.

- adsl_name:

  (`character(1)`) Name of the ADSL dataset in `teal_data`.

- ae_name:

  (`character(1)`) Name of the ADAE dataset in `teal_data`.

- tte_name:

  (`character(1)`) Name of the ADAETTE dataset in `teal_data`.

- group_vars:

  Named `character` vector of ADSL grouping variables (display label =
  variable name).

- show_total:

  (`logical(1)`) Whether to show a Total column by default.

- output_tables:

  (`character`) Initial T1–T5 sections to display.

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

- contrt_levels:

  (`character`) Display levels for T5.

- t4_trt_filter:

  (`character` or `NULL`) Default T4 sub-row levels (values of
  `ae_outcome_detail_var`).

- t4_trt_filter_choices:

  (`character`) Choices shown for T4 sub-rows.

- outcome_levels:

  (`character`) Outcome levels for T4.

- t4_trt_outcomes:

  (`character`) Outcomes that may show sub-rows.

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

- show_hr:

  (`logical(1)`) Initially show the hazard ratio with 95% CI in T3.
  Computed with a Cox proportional hazards model
  (`survival::coxph(..., ties = "efron")`); the CI is the Wald interval
  `exp(coef +/- 1.96 * se)`. Not estimable results (no event in the
  reference or comparison arm, non-convergence) are shown as `NE`. Needs
  at least two arms.

- show_pvalue:

  (`logical(1)`) Initially show the log-rank p-value
  ([`survival::survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html))
  in T3. Not estimable results are shown as `NE`.

- ref_arm:

  (`character(1)` or `NULL`) Reference arm for the comparison. `NULL`
  (default) picks an arm named like a control (`Placebo`, `Control`,
  `Vehicle`) and otherwise the first arm level; users can change it in
  the UI. Every other arm is compared pairwise with the reference arm.

- pval_format:

  (`character(1)`) [`sprintf()`](https://rdrr.io/r/base/sprintf.html)
  pattern for the p-value, e.g. `"%.4f"`. Values that would display as
  zero are shown as `<0.0001`.

- event_categories:

  Data frame of category definitions; see
  [`default_aesi_event_categories()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/default_aesi_event_categories.md).

- section_choices:

  Named `character` vector of UI section choices.

- param_to_aedecod_fn:

  (`function`) Mapper from PARAM to AEDECOD.

- footnotes:

  (`character` or `NULL`) Optional table footer notes. Defaults to none;
  analysis definitions are documented in the package README.

## Value

A `teal` module object.

## Configurable ADAE variables and graceful degradation

T2, T4 and T5 rely on ADAE variables that differ between studies. None
is hardcoded; each is selected through an argument, with a documented
fallback order (the first variable present in ADAE wins):

|  |  |  |  |
|----|----|----|----|
| Section | Argument | Default | Fallback |
| T2 | `ae_duration_var` | `"AEDUR_MON"` (months) | `ae_duration_fallback_var = "ADURN"` (days, divided by `ae_duration_divisor`) |
| T4 | `ae_outcome_var` | `"AEOUT"` | `ae_outcome_fallback_vars = NULL` |
| T4 sub-rows | `ae_outcome_detail_var` | `NULL` (off) | none |
| T5 | `ae_treatment_flag_var` | `"AECONTRT"` | `ae_treatment_flag_fallback_vars = NULL` |

If none of the candidate variables exists in ADAE, the module does
**not** fail: the section is rendered as a single "Not available" row,
the reason is added to the table footer, and a warning notification is
shown in the app. A configured `ae_outcome_detail_var` that is absent is
ignored and noted in the footer.

Outcome values may be raw CDISC terms (e.g.
`"NOT RECOVERED/NOT RESOLVED"`) or display labels (e.g.
`"Not recovered"`); treatment flags may be `Y`/`N` or `Yes`/`No`.
Matching is case-insensitive.

AESI categories are defined entirely by `event_categories` (see
[`default_aesi_event_categories()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/default_aesi_event_categories.md)):
flag column names, `PARAMCD` values and labels are caller-defined data,
not code.

## Examples

``` r
if (interactive()) {
  data <- make_synthetic_aesi_data()
  app_data <- teal.data::cdisc_data(
    ADSL = data$ADSL,
    ADAE = data$ADAE,
    ADAETTE = data$ADAETTE
  )
  app <- teal::init(
    data = app_data,
    modules = teal::modules(
      tm_t_aesi_tte(
        label = "Time-to-Event AESI Analysis",
        cat = aesi_category_picks(selected = "AESI01")
      )
    )
  )
  shiny::shinyApp(app$ui, app$server)
}

# Module for ADAE data that uses custom derived variables
mod <- tm_t_aesi_tte(
  label = "AESI (custom variables)",
  cat = aesi_category_picks(selected = "AESI01"),
  ae_outcome_var = "AE_OUTCOME",
  ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
  ae_treatment_flag_var = "AE_TRT_FL",
  ae_duration_var = "AEDUR_MON"
)
```
