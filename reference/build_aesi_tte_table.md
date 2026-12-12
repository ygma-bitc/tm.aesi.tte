# Build the combined AESI summary table

Variables for T2 / T4 / T5 are taken from `prepped$vars` (resolved by
[`prep_aesi_tte_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/prep_aesi_tte_data.md)).
Sections whose variable is missing are rendered as a single "Not
available" row, noted in the table footer, and (if `warn = TRUE`)
reported via [`warning()`](https://rdrr.io/r/base/warning.html); they
never raise an error.

## Usage

``` r
build_aesi_tte_table(
  prepped,
  output_tables = c("T1", "T2", "T3", "T4", "T5"),
  show_total = TRUE,
  subject_var = "USUBJID",
  contrt_levels = c("Yes", "No"),
  outcome_levels = .default_outcome_levels,
  t4_subrow_levels = NULL,
  t4_trt_outcomes = .default_t4_trt_outcomes,
  footnotes = character(0),
  show_hr = FALSE,
  show_pvalue = FALSE,
  ref_arm = NULL,
  pval_format = "%.4f",
  warn = TRUE
)
```

## Arguments

- prepped:

  Output of
  [`prep_aesi_tte_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/prep_aesi_tte_data.md).

- output_tables:

  (`character`) Sections to build (`"T1"`-`"T5"`).

- show_total:

  (`logical(1)`) Add a Total column.

- subject_var:

  (`character(1)`) Subject identifier variable.

- contrt_levels, outcome_levels, t4_subrow_levels, t4_trt_outcomes:

  Display levels; see
  [`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md).

- footnotes:

  (`character`) Footer notes.

- show_hr, show_pvalue:

  (`logical(1)`) Add the hazard ratio (Cox model) and log-rank p-value
  rows to T3; every arm is compared with `ref_arm`.

- ref_arm:

  (`character(1)` or `NULL`) Reference arm; see
  [`resolve_ref_arm()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/resolve_ref_arm.md).

- pval_format:

  (`character(1)`) [`sprintf()`](https://rdrr.io/r/base/sprintf.html)
  pattern for the p-value.

- warn:

  (`logical(1)`) Emit a
  [`warning()`](https://rdrr.io/r/base/warning.html) for each skipped
  section.

## Value

An `rtables` table.

## Examples

``` r
data <- make_synthetic_aesi_data()
prepped <- prep_aesi_tte_data(data$ADSL, data$ADAE, data$ADAETTE, paramcd = "AESI01")
build_aesi_tte_table(prepped, output_tables = "T1", show_total = FALSE)
#> Summary of TEAEs: AESI01
#> Population: Safety
#> 
#> —————————————————————————————————————————————————
#>                                 Dose A    Dose B 
#> —————————————————————————————————————————————————
#> Participant incidence, n (%)   2 (33.3)   0 (0.0)
```
