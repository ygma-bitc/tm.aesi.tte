library(haven)
library(dplyr)
library(tidyr)
library(stringr)
library(tibble)

if (!isNamespaceLoaded("tm.aesi.tte") && requireNamespace("pkgload", quietly = TRUE) && file.exists("DESCRIPTION")) {
  pkgload::load_all(quiet = TRUE)
}

# ==============================================================================
# Purpose
# ==============================================================================
# This script prepares ADSL, ADAE, and ADAETTE for local testing of
# tm_t_aesi_tte(). It follows the ADaM ADAETTE pattern:
#   1. Inspect ADAE preferred terms.
#   2. Standardize or derive ADAE variables required by the teal module.
#   3. Derive category-level and PT-level time-to-first-event records.
#   4. Keep all objects in memory for app.R or interactive validation.
#
# Recommended public source (do not commit XPTs):
#   https://github.com/cdisc-org/sdtm-adam-pilot-project
#   updated-pilot-submission-package/900172/m5/datasets/cdiscpilot01/analysis/adam/datasets/
#     - adsl.xpt
#     - adae.xpt
#
# Download example (from repository root):
#   source("data-raw/download_cdisc_pilot.R")
#
# Attribution: CDISC Pilot clinical test data — see the upstream README Terms of Use.


# ==============================================================================
# Configuration & helpers (shared primitives live in tm.aesi.tte)
# ==============================================================================

adsl_path <- file.path("data-raw", "adsl.xpt")
adae_path <- file.path("data-raw", "adae.xpt")
month_divisor <- 30.4375
censor_window_days <- 30L

to_adam_date <- tm.aesi.tte:::to_adam_date
col_or <- tm.aesi.tte:::col_or
row_min_date <- tm.aesi.tte:::row_min_date
flag_y <- function(x) tm.aesi.tte:::eq_chr(x, "Y")
is_present <- tm.aesi.tte:::is_present_chr

load_source_df <- function(var_names, path, label) {
  for (nm in var_names) {
    if (exists(nm, inherits = TRUE)) return(get(nm, inherits = TRUE))
  }
  if (!file.exists(path)) {
    stop(
      sprintf(
        "Required %s file was not found at '%s'. Put the XPT file in data-raw/ or create the object before sourcing this script.",
        label,
        path
      ),
      call. = FALSE
    )
  }
  haven::read_xpt(path)
}


# ==============================================================================
# Read source data and inspect ADAE preferred terms
# ==============================================================================

event_categories <- tm.aesi.tte::default_aesi_event_categories()
adsl_raw <- load_source_df(c("adsl", "ADSL"), adsl_path, "ADSL")
adae_raw <- load_source_df(c("adae", "ADAE"), adae_path, "ADAE")

pt_frequency <- adae_raw %>%
  filter(is_present(.data$AEDECOD)) %>%
  group_by(AEDECOD) %>%
  summarise(N_EVENTS = n(), N_SUBJECTS = n_distinct(USUBJID), .groups = "drop") %>%
  arrange(desc(N_EVENTS), AEDECOD)

aesi_keyword_pt <- pt_frequency %>%
  filter(str_detect(
    toupper(AEDECOD),
    "PRURITUS|RASH|ERYTHEMA|DIARRHOEA|NAUSEA|VOMITING|HEADACHE|DIZZINESS"
  ))

required_adsl_vars <- c("STUDYID", "USUBJID", "TRT01A", "TRTSDT", "TRTEDT", "SAFFL")
required_adae_vars <- c(
  "STUDYID", "USUBJID", "AEDECOD", "ASTDT", "AENDT", "ASEQ",
  "SAFFL", "TRTEMFL", "AEDUR_MON", event_categories$filter_col
)
# Outcome / treatment variables (AEOUT or custom AE_OUTCOME, AECONTRT or custom
# AE_TRT_FL, ...) are optional: tm_t_aesi_tte() resolves them via its `ae_*_var`
# arguments and shows "Not available" for sections whose variable is absent.
# They are not fabricated here.

missing_adsl_vars <- setdiff(required_adsl_vars, names(adsl_raw))
missing_adae_vars <- setdiff(required_adae_vars, names(adae_raw))
message("ADAE PT frequency is available in object: pt_frequency")
message("Potential AESI-related PTs are available in object: aesi_keyword_pt")
message("Missing ADSL variables before standardization: ", paste(missing_adsl_vars, collapse = ", "))
message("Missing ADAE variables before standardization: ", paste(missing_adae_vars, collapse = ", "))


# ==============================================================================
# Standardize ADSL and ADAE (delegating AESI01FL-AESI08FL rules to tm.aesi.tte)
# ==============================================================================

ADSL <- tm.aesi.tte:::standardize_adsl(adsl_raw) %>%
  mutate(
    TRT01A = coalesce(
      as.character(col_or(., "TRT01A", NA_character_)),
      as.character(col_or(., "ARM", NA_character_)),
      "Treatment"
    ),
    DCUTDT = to_adam_date(col_or(., "DCUTDT", as.Date(NA)))
  )

ADAE <- tm.aesi.tte:::standardize_adae(adae_raw, ADSL) %>%
  mutate(
    AEDECOD = str_to_sentence(tolower(trimws(as.character(.data$AEDECOD)))),
    ASEQ = as.integer(col_or(adae_raw, "ASEQ", seq_len(nrow(.)))),
    AENDT = coalesce(
      to_adam_date(col_or(adae_raw, c("AENDT", "AEENDT", "AEENDTC"), as.Date(NA))),
      .data$ASTDT
    ),
    ADURN = if ("ADURN" %in% names(adae_raw)) as.numeric(adae_raw$ADURN) else as.numeric(.data$AENDT - .data$ASTDT + 1L),
    AEDUR_MON = if ("AEDUR_MON" %in% names(adae_raw)) as.numeric(adae_raw$AEDUR_MON) else .data$ADURN / month_divisor,
    ADURN = if_else(is.na(.data$ADURN) | .data$ADURN < 0, NA_real_, .data$ADURN),
    AEDUR_MON = if_else(is.na(.data$AEDUR_MON) | .data$AEDUR_MON < 0, NA_real_, .data$AEDUR_MON)
  )


# ==============================================================================
# Derive ADAETTE (retaining all default baskets + censoring descriptions)
# ==============================================================================

derive_adaette <- function(adsl, adae, categories) {
  adsl_spine <- adsl %>%
    filter(flag_y(.data$SAFFL), !is.na(.data$TRTSDT)) %>%
    mutate(
      CENSOR_DT = row_min_date(.data$TRTEDT + censor_window_days, .data$LSTALVDT, .data$DCUTDT),
      CNSDTDSC = case_when(
        !is.na(.data$TRTEDT) & .data$CENSOR_DT == .data$TRTEDT + censor_window_days ~ "Last dose date + 30 days",
        !is.na(.data$LSTALVDT) & .data$CENSOR_DT == .data$LSTALVDT ~ "Last known alive date",
        !is.na(.data$DCUTDT) & .data$CENSOR_DT == .data$DCUTDT ~ "Data cutoff date",
        TRUE ~ NA_character_
      ),
      CNS_SRCVAR = case_when(
        .data$CNSDTDSC == "Last dose date + 30 days" ~ "",
        .data$CNSDTDSC == "Last known alive date" ~ "LSTALVDT",
        .data$CNSDTDSC == "Data cutoff date" ~ "DCUTDT",
        TRUE ~ NA_character_
      )
    )

  event_records <- tm.aesi.tte:::extract_first_category_events(adae, categories, require_astdt = TRUE)
  param_spine <- tibble::tibble(
    PARAMCD = as.character(categories$category_paramcd),
    PARAMN = as.integer(categories$paramn_base),
    PARAM = paste0("Time to First ", categories$flag_label, " TEAE (months)"),
    AEDECOD = as.character(categories$flag_label)
  )

  adsl_spine %>%
    select("STUDYID", "USUBJID", "TRT01A", "TRTSDT", "TRTEDT", "LSTALVDT", "DCUTDT", "CENSOR_DT", "CNSDTDSC", "CNS_SRCVAR") %>%
    tidyr::crossing(param_spine) %>%
    left_join(event_records, by = c("USUBJID", "PARAMCD")) %>%
    mutate(
      STARTDT = .data$TRTSDT,
      ADT = coalesce(.data$EVNTDT, .data$CENSOR_DT),
      CNSR = if_else(!is.na(.data$EVNTDT), 0L, 1L),
      AVAL = as.numeric(.data$ADT - .data$STARTDT + 1L) / month_divisor,
      AVALU = "MONTHS",
      EVNTDESC = if_else(.data$CNSR == 0L, "Subject has at least one record of this Event", "Subject has no record of this Event"),
      SRCDOM = if_else(.data$CNSR == 0L, "ADAE", "ADSL"),
      SRCVAR = if_else(.data$CNSR == 0L, "ASEQ", .data$CNS_SRCVAR),
      SRCSEQ = if_else(.data$CNSR == 0L, .data$SRCSEQ, NA_integer_)
    ) %>%
    arrange(.data$USUBJID, .data$PARAMN, .data$PARAMCD) %>%
    group_by(.data$USUBJID) %>%
    mutate(ASEQ = row_number()) %>%
    ungroup() %>%
    select(
      "STUDYID", "USUBJID", "ASEQ", "PARAMCD", "PARAM", "PARAMN", "AEDECOD",
      "STARTDT", "ADT", "AVAL", "AVALU", "CNSR", "EVNTDESC", "CNSDTDSC",
      "SRCDOM", "SRCVAR", "SRCSEQ", "TRT01A"
    )
}

ADAETTE <- derive_adaette(ADSL, ADAE, event_categories)


# ==============================================================================
# Final validation summary
# ==============================================================================

adaette_required_vars <- c("STUDYID", "USUBJID", "PARAMCD", "PARAM", "PARAMN", "AEDECOD", "AVAL", "AVALU", "CNSR")
adsl_missing_after <- setdiff(required_adsl_vars, names(ADSL))
adae_missing_after <- setdiff(required_adae_vars, names(ADAE))
adaette_missing_after <- setdiff(adaette_required_vars, names(ADAETTE))

message("ADSL missing variables after standardization: ", paste(adsl_missing_after, collapse = ", "))
message("ADAE missing variables after standardization: ", paste(adae_missing_after, collapse = ", "))
message("ADAETTE missing variables after derivation: ", paste(adaette_missing_after, collapse = ", "))
message("Success: objects ADSL, ADAE, ADAETTE, pt_frequency, and aesi_keyword_pt are ready.")
