# tm_t_aesi_tte

**Interactive teal Module for Time-to-Event TEAE / AESI Summary Tables**

[![R-CMD-check](https://github.com/ygma-bitc/tm.aesi.tte/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ygma-bitc/tm.aesi.tte/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/ygma-bitc/tm.aesi.tte/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/ygma-bitc/tm.aesi.tte/actions/workflows/pkgdown.yaml)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://ygma-bitc.github.io/tm.aesi.tte/LICENSE.md)
[![R](https://img.shields.io/badge/R-%3E%3D4.1-blue)](https://www.r-project.org/)
[![teal](https://img.shields.io/badge/framework-teal-green)](https://insightsengineering.github.io/teal/)
[![CDISC
ADaM](https://img.shields.io/badge/CDISC-ADaM-orange)](https://www.cdisc.org/standards/foundational/adam)

------------------------------------------------------------------------

## Introduction

`tm_t_aesi_tte` is an open-source
[teal](https://insightsengineering.github.io/teal/) module for
interactive summarization of treatment-emergent adverse events (TEAEs)
and time-to-first-event (TTE) outcomes by adverse events of special
interest (AESI) categories and preferred-term baskets.

The module follows a CDISC ADaM-style pattern:

| Dataset | Role in the R module |
|:---|:---|
| `ADAE` | Event-level AESI flags (`AESI01FL`–`AESI08FL`) and related derivations |
| `ADAETTE` | Time-to-first-event parameters (`PARAMCD` / `PARAM` / `AVAL` / `CNSR`) |

Analysis tables are built with
[rtables](https://insightsengineering.github.io/rtables/) and are
designed for exploratory clinical review and open-source
demonstration—not as a substitute for validated submission TFLs without
local qualification.

------------------------------------------------------------------------

## Key Features

- **Configurable AESI event model** — Category map
  ([`default_aesi_event_categories()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/default_aesi_event_categories.md))
  uses generic `AESI01`–`AESI08` categories, each driven by a
  CDISC-style `AESIxxFL` flag. Callers can replace the map via
  `event_categories`.

- **PARAMCD-driven selection** — Users select one TTE parameter code
  with `teal.picks`
  ([`aesi_category_picks()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/aesi_category_picks.md)).
  The module maps that `PARAMCD` back to ADAE filters automatically.

- **Modular output sections (T1–T5)** — Toggle any combination in the
  UI:

  | Section | Content | Primary source |
  |:---|:---|:---|
  | **T1** | Participant incidence, n (%) | ADAE / ADSL denominator |
  | **T2** | Event duration (months) | ADAE (`ae_duration_var`, default `AEDUR_MON`; fallback `ADURN` in days) |
  | **T3** | Time to first event (months); optional HR / log-rank p-value vs a reference arm | ADAETTE (`AVAL` where `CNSR == 0`; all records for the comparison) |
  | **T4** | Event outcome (+ optional sub-rows) | ADAE (`ae_outcome_var`, default `AEOUT`; optional `ae_outcome_fallback_vars` / `ae_outcome_detail_var`) |
  | **T5** | Events that received treatment | ADAE (`ae_treatment_flag_var`, default `AECONTRT`; optional `ae_treatment_flag_fallback_vars`) |

### Arm comparison in T3 (hazard ratio and log-rank test)

With at least two arms in the active grouping variable, T3 can append
two rows below the time-to-first-event summary:

| Argument | Default | Meaning |
|:---|:---|:---|
| `show_hr` | `FALSE` | `Hazard Ratio (95% CI) vs <ref>`: Cox proportional hazards model (`survival::coxph(..., ties = "efron")`), HR = `exp(coef)`, Wald 95% CI `exp(coef ± 1.96·se)` |
| `show_pvalue` | `FALSE` | `p-value (Log-Rank)`: [`survival::survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html) |
| `ref_arm` | `NULL` | Reference arm. `NULL` picks an arm named like a control (`Placebo`, `Control`, `Vehicle`), otherwise the first arm level. Changeable in the UI (“Reference Group”) |
| `pval_format` | `"%.4f"` | [`sprintf()`](https://rdrr.io/r/base/sprintf.html) pattern; values that display as zero are shown as `<0.0001` |

- Every other arm is compared **pairwise** with the reference arm. The
  HR is shown under the active arm’s column, `Reference` (HR) / `-`
  (p-value) under the reference column, and the Total column is blank.
- Events are `CNSR == 0`; censored records are included in the models
  (the T3 summary statistics themselves still describe events only).
- **Not estimable → `NE`:** an arm without events (or no event at all),
  a non-converging model, or fewer than two arms never raises an error.
  The HR is `NE` when the reference or the compared arm has zero events;
  the log-rank p-value is `NE` when no event occurred or the degrees of
  freedom are zero. With a single arm the rows are omitted and the
  footer says why.
- In the app the controls (*Include HR & 95% CI*, *Include Log-Rank
  P-value*, *Reference Group*) appear when T3 is selected and the
  grouping variable has two or more arms.

``` r

cat_choices <- aesi_category_picks(selected = "AESI01")
tm_t_aesi_tte(
  label = "AESI TTE", cat = cat_choices,
  show_hr = TRUE, show_pvalue = TRUE, ref_arm = "Placebo", pval_format = "%.4f"
)
```

### Analysis definitions

The interactive table does **not** display footnotes by default.
Definitions for T1–T5 metrics:

| Topic | Definition |
|:---|:---|
| **Event duration (T2)** | Duration of each adverse event in the selected category, in months. The table uses `ae_duration_var` when that column exists (default `AEDUR_MON`). Otherwise it converts `ae_duration_fallback_var` (default `ADURN`, in days) by dividing by `ae_duration_divisor` (30.4375). It does not impute an ongoing event from death, end of study, or data cut-off; put that rule in the duration column before calling the module. |
| **Number (T2 / T3)** | Number of adverse events (T2) or number of participants with an event (T3 summary rows), as shown in each section. |
| **Time to first event (T3)** | Duration from first dose to the first event date (months), calculated only for participants with the selected event category (`CNSR == 0`). |
| **Percentages (T4 / T5)** | Based on the number of adverse events in the analysis set for the selected category. |

Callers may still pass custom `footnotes` to
[`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md)
if a local footer is required.

- **Flexible grouping** — Column stratification by treatment, country,
  race, sex, or other ADSL covariates.
- **Layered architecture** — Helpers → event model → data prep → rtables
  builders → UI/server →
  [`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md)
  entry point.
- **Reproducible demo app** — Synthetic fixtures via
  [`make_synthetic_aesi_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/make_synthetic_aesi_data.md)
  (no real patient data required).

------------------------------------------------------------------------

## Data Dependencies

The module expects CDISC ADaM–style datasets. Default names and roles:

| Argument    | Default   | Role                           |
|:------------|:----------|:-------------------------------|
| `adsl_name` | `ADSL`    | Safety population / arm levels |
| `ae_name`   | `ADAE`    | Event-level TEAE analysis      |
| `tte_name`  | `ADAETTE` | Time-to-first-event analysis   |

### Required / expected variables

| Dataset | Required | Recommended |
|:---|:---|:---|
| **ADSL** | `USUBJID`, arm/group (e.g. `TRT01A`) | `SAFFL`, `TRTSDT`, `TRTEDT`, `LSTALVDT`, demographics |
| **ADAE** | `USUBJID`, `AEDECOD` | `SAFFL`, `TRTEMFL`, `ASTDT`, `AENDT`, `AESI01FL`–`AESI08FL`; per section (all optional, see below): `AEDUR_MON` / `ADURN` (T2), `AEOUT` (T4), `AECONTRT` (T5) |
| **ADAETTE** | `USUBJID`, `PARAMCD`, `PARAM`, `CNSR` | `AVAL`, `AEDECOD`, `AVALU` |

### Configurable ADAE variables (T2 / T4 / T5)

No study-specific variable is hardcoded. Each section reads its variable
from an argument of
[`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md);
the first candidate present in ADAE is used.

| Section | Argument | Default | Fallback |
|:---|:---|:---|:---|
| T2 | `ae_duration_var` | `"AEDUR_MON"` (months) | `ae_duration_fallback_var = "ADURN"` (days; divided by `ae_duration_divisor = 30.4375`) |
| T4 | `ae_outcome_var` | `"AEOUT"` | `ae_outcome_fallback_vars = NULL` |
| T4 sub-rows | `ae_outcome_detail_var` | `NULL` (off) | — |
| T5 | `ae_treatment_flag_var` | `"AECONTRT"` | `ae_treatment_flag_fallback_vars = NULL` |

- **Values:** outcome values may be raw CDISC terms
  (`"NOT RECOVERED/NOT RESOLVED"`) or display labels
  (`"Not recovered"`); treatment flags may be `Y`/`N` or `Yes`/`No`.
  Matching is case-insensitive.
- **Graceful degradation:** if none of the candidate variables exists in
  ADAE, the section is shown as a single *Not available* row, the reason
  is added to the table footer, and the app shows a warning
  notification. The app never fails because an optional variable is
  absent. A configured `ae_outcome_detail_var` that is missing is
  ignored (and noted in the footer).
- **Sub-rows:** set `ae_outcome_detail_var` (e.g. `"AE_OUTCOME_DETAIL"`)
  to split recovered outcomes into sub-rows; the sub-row values are
  controlled by `t4_trt_filter`.
- **AESI categories:** flag columns, `PARAMCD` values and labels come
  from the `event_categories` data frame (see
  [`default_aesi_event_categories()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/default_aesi_event_categories.md)),
  so any naming scheme can be used.

``` r

# Standard CDISC ADAE (AEOUT, AECONTRT, ADURN): defaults work as-is
tm_t_aesi_tte(label = "AESI TTE", cat = cat_choices)

# Study-specific derived variables
tm_t_aesi_tte(
  label = "AESI TTE",
  cat = cat_choices,
  ae_outcome_var = "AE_OUTCOME",
  ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
  ae_treatment_flag_var = "AE_TRT_FL",
  ae_duration_var = "AEDUR_MON"
)
```

`make_synthetic_aesi_data(variable_set = "standard" | "custom")`
generates fixtures for both variable sets.

> **Privacy note:** Do not commit or distribute real clinical datasets.
> Use only synthetic or publicly approved mock data (see [Data sources &
> privacy](#data-sources--privacy)).

------------------------------------------------------------------------

## Quick Start

### 1. Install the package

``` r

# From GitHub (recommended)
# install.packages("pak")
pak::pak("ygma-bitc/tm.aesi.tte")

# Or, from a local checkout:
# pak::local_install(".")
```

Core dependencies include the teal ecosystem (`teal`, `teal.data`,
`teal.picks`, `teal.widgets`) and `rtables`. The interactive demo uses
public **CDISC Pilot** ADaM XPTs in `data-raw/` (not committed). `haven`
is needed to read those XPTs.

### 2. Launch the demonstration app (CDISC Pilot)

Download the public CDISC Pilot ADSL / ADAE XPTs into `data-raw/` (do
**not** commit them):

``` r

# From the repository root
source("data-raw/download_cdisc_pilot.R")
```

If the XPTs (or `haven`) are absent, the demo app does not fail: it
prints instructions and falls back to the built-in synthetic data from
[`make_synthetic_aesi_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/make_synthetic_aesi_data.md).

Then:

``` r

# Source checkout (loads the package with pkgload when available)
shiny::runApp("app.R")

# Installed package: run from a working directory that contains data-raw/*.xpt
# shiny::runApp(system.file("examples", "app.R", package = "tm.aesi.tte"))
```

Pilot ADAE has no native `AESI*` flags. The demo derives
`AESI01FL`–`AESI08FL` from `AEDECOD` (case-insensitive) and builds
`ADAETTE` for every default basket that has at least one event. On CDISC
Pilot that includes Pruritus/Rash (`AESI01`), Nausea/Vomiting
(`AESI02`), Pruritus (`AESI03`), Erythema (`AESI04`), Diarrhoea
(`AESI05`), Nausea (`AESI06`), Headache (`AESI07`), and Dizziness
(`AESI08`). Empty baskets are omitted from the dropdown. Pilot ADAE
provides the standard `AEOUT` (T4) and `ADURN` in days (T2, converted to
months), but has no `AECONTRT`, so **T5 (Events received treatment) is
left unchecked** in the output-section filter; if it is turned on in the
UI it is shown as *Not available* with an explanatory note.

> **Attribution:**
> [cdisc-org/sdtm-adam-pilot-project](https://github.com/cdisc-org/sdtm-adam-pilot-project)
> (`STUDYID = CDISCPILOT01`). See [Data sources &
> privacy](#data-sources--privacy).

### 3. Embed the module in your own teal app

``` r

library(haven)
library(teal)
library(teal.data)
library(teal.picks)
library(tm.aesi.tte)

# Public CDISC Pilot XPTs in data-raw/ (gitignored; see download_cdisc_pilot.R)
adsl <- tm.aesi.tte:::standardize_adsl(haven::read_xpt("data-raw/adsl.xpt"))
adae <- tm.aesi.tte:::standardize_adae(haven::read_xpt("data-raw/adae.xpt"), adsl)
adaette <- tm.aesi.tte:::derive_mock_adaette(adsl, adae)

app_data <- teal.data::cdisc_data(
  ADSL = adsl,
  ADAE = adae,
  ADAETTE = adaette
)

app <- teal::init(
  data = app_data,
  modules = teal::modules(
    tm_t_aesi_tte(
      label = "AESI Time-to-Event (CDISC Pilot)",
      cat = aesi_category_picks(selected = "AESI01"),
      adsl_name = "ADSL",
      ae_name = "ADAE",
      tte_name = "ADAETTE",
      group_vars = c(
        "Actual Treatment" = "TRT01A",
        "Sex" = "SEX"
      ),
      show_total = TRUE,
      output_tables = c("T1", "T2", "T3", "T4")
    )
  )
)

shiny::shinyApp(ui = app$ui, server = app$server)
```

------------------------------------------------------------------------

## Testing

This package uses [testthat](https://testthat.r-lib.org/) edition 3.

``` r

# From the repository root
devtools::test()
# or
devtools::check()
```

Unit tests cover the AESI event model, data preparation, T1–T5 table
builders, the
[`tm_t_aesi_tte()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/tm_t_aesi_tte.md)
constructor, the module server, and variable mapping (standard `AEOUT` /
`AECONTRT` / `ADURN` vs. custom `AE_OUTCOME` / `AE_TRT_FL` /
`AEDUR_MON`, including graceful degradation when these are missing). All
fixtures are synthetic.

------------------------------------------------------------------------

## Repository Layout

``` text
.
├── DESCRIPTION
├── LICENSE / LICENSE.md
├── NEWS.md
├── README.md
├── app.R                         # Dev wrapper → inst/examples/app.R
├── R/
│   ├── tm.aesi.tte-package.R  # Package docs / imports
│   ├── tm_t_aesi_tte.R        # Main teal module
│   └── synthetic_data.R          # Synthetic ADSL/ADAE/ADAETTE fixtures
├── tests/
│   ├── testthat.R
│   └── testthat/                 # Unit tests
├── inst/
│   └── examples/app.R            # CDISC Pilot demo app
└── data-raw/
    ├── download_cdisc_pilot.R    # Fetches local adsl.xpt / adae.xpt
    └── process_data.R            # Optional XPT enrichment helpers
```

------------------------------------------------------------------------

## Module Architecture

``` text
Layer 1  Event model     default_aesi_event_categories(), derive_selected_event_spec()
Layer 2  Data prep       prep_aesi_tte_data(), resolve_aesi_variables()
Layer 3  Table builders  T1–T5 section builders via rtables
Layer 4  Layout          build_aesi_tte_layout() / build_aesi_tte_table()
Layer 5  UI / Server     ui_t_aesi_tte() / srv_t_aesi_tte()
Layer 6  Entry point     tm_t_aesi_tte() → teal::module()
```

The server returns reactive objects including `table`, `prepped_data`,
`no_data`, `skipped_sections`, and `source_code` for reproducibility
within teal.

------------------------------------------------------------------------

## Data sources & privacy

This repository **must not** contain real patient-level study data
(sponsor XPTs, SAS7BDATs, identifiable exports, or screenshots with
PHI). Public CDISC / PHUSE test datasets are acceptable for local demos
when used with attribution and **not committed** to git (see
`.gitignore`).

### Recommended demo data sources

| Source | How to use | Notes |
|:---|:---|:---|
| **CDISC Pilot ADaM** | `source("data-raw/download_cdisc_pilot.R")` then `shiny::runApp("app.R")` | **The package demo.** Real MedDRA PTs (`STUDYID = CDISCPILOT01`). XPTs stay local and are gitignored. |
| **Synthetic mock** | [`make_synthetic_aesi_data()`](https://ygma-bitc.github.io/tm.aesi.tte/reference/make_synthetic_aesi_data.md) | Unit tests and offline CI; 12 mock subjects; `variable_set = "standard"` or `"custom"` |
| PHUSE mirror | [phuse-scripts `data/adam/cdiscpilot01`](https://github.com/phuse-org/phuse-scripts/tree/master/data/adam/cdiscpilot01) | Same Pilot family as CDISC Pilot |

`random.cdisc.data` (≥ 0.3.16: `cadsl` / `cadae` / `cadaette`) was
evaluated and is **not** used for the AESI showcase: `AEDECOD` values
are coded placeholders (e.g. `dcd B.2.2.3.1`), and `cadaette` PARAMCDs
are any-AE / SAE / Hy’s Law TTE, not AESI baskets.

### CDISC Pilot attribution

Example / showcase ADaM data may be obtained from the public
[cdisc-org/sdtm-adam-pilot-project](https://github.com/cdisc-org/sdtm-adam-pilot-project)
repository (CDISC Pilot submission package, study `CDISCPILOT01`):

- ADSL:
  `updated-pilot-submission-package/900172/m5/datasets/cdiscpilot01/analysis/adam/datasets/adsl.xpt`
- ADAE:
  `updated-pilot-submission-package/900172/m5/datasets/cdiscpilot01/analysis/adam/datasets/adae.xpt`

These files are **CDISC clinical test data** provided for informational
/ research convenience. They are not sponsor production data. By
downloading or using them you agree to the [CDISC disclaimer and Terms
of
Use](https://github.com/cdisc-org/sdtm-adam-pilot-project/blob/master/README.md),
including the requirement to **attribute the data back to CDISC** and
not redistribute the data for a fee.

This package does **not** redistribute the Pilot XPTs. Local copies
under `data-raw/` are gitignored; unit tests use synthetic fixtures
only.

------------------------------------------------------------------------

## Dependencies

**Required (runtime):** `shiny`, `shinyjs`, `shinyvalidate`, `teal`,
`teal.picks`, `teal.widgets`, `rtables`, `checkmate`, `stringr`,
`survival`, `dplyr`, `tidyr`, `tibble`, `rlang`

**Suggested / demo:** `haven` (CDISC Pilot XPTs /
`data-raw/download_cdisc_pilot.R`), `teal.data`, `pkgload` (local demo
wrapper)

------------------------------------------------------------------------

## License & Contribution

MIT licensed. Intended for contribution to the clinical open-source
community (e.g. PHUSE script repository / working-group collaboration).
Only synthetic data and public CDISC Pilot data are used in tests and
demos.

Contributions, issues, and alignment discussions with the
[teal](https://github.com/insightsengineering/teal) and PHUSE
open-source communities are welcome.
