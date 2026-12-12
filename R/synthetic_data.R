# ==============================================================================
# Synthetic / mock CDISC-style fixtures for demos and tests
# ==============================================================================

#' @keywords internal
to_adam_date <- function(x, origin = "1960-01-01") {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(as.Date(x))
  }
  if (is.numeric(x)) {
    return(as.Date(x, origin = origin))
  }
  suppressWarnings(as.Date(substr(as.character(x), 1L, 10L)))
}


#' @keywords internal
row_min_date <- function(...) {
  do.call(pmin, c(list(...), na.rm = TRUE))
}


#' @keywords internal
col_or <- function(df, cols, default) {
  col <- resolve_first_present_var(df, cols)
  if (!is.null(col)) {
    return(df[[col]])
  }
  if (length(default) == nrow(df)) default else rep(default, nrow(df))
}


#' Standardize an ADSL-like data frame for the AESI module
#'
#' @param adsl A data frame with at least `USUBJID`.
#' @return A standardized ADSL data frame.
#' @keywords internal
standardize_adsl <- function(adsl) {
  trtsdt <- to_adam_date(col_or(adsl, "TRTSDT", as.Date("2025-01-01")))
  trtedt <- to_adam_date(col_or(adsl, c("TRTEDT", "TRT01EDT"), trtsdt + 84L))
  lstalvdt <- to_adam_date(col_or(adsl, c("LSTALVDT", "RFENDT"), trtedt + 30L))

  adsl %>%
    dplyr::mutate(
      STUDYID = as.character(col_or(adsl, "STUDYID", "MOCK-STUDY")),
      USUBJID = as.character(.data$USUBJID),
      TRT01A = as.character(col_or(adsl, c("TRT01A", "ARM"), "Treatment A")),
      TRTSDT = trtsdt,
      TRTEDT = trtedt,
      LSTALVDT = lstalvdt,
      SAFFL = as.character(col_or(adsl, "SAFFL", "Y")),
      AGE = col_or(adsl, "AGE", NA_real_),
      SEX = as.character(col_or(adsl, "SEX", NA_character_)),
      RACE = as.character(col_or(adsl, "RACE", NA_character_)),
      COUNTRY = as.character(col_or(adsl, "COUNTRY", NA_character_))
    ) %>%
    dplyr::distinct(.data$USUBJID, .keep_all = TRUE)
}


#' Standardize an ADAE-like data frame for the AESI module
#'
#' Derives CDISC-style `AESI01FL`–`AESI08FL` flags when absent:
#' - `AESI01FL`: composite flag basket (Pruritus / Rash preferred terms)
#' - `AESI02FL`: composite flag basket (Nausea / Vomiting preferred terms)
#' - `AESI03FL`–`AESI08FL`: one preferred-term flag each
#' Matching on `AEDECOD` is case-insensitive for public CDISC Pilot-style inputs.
#'
#' Outcome and treatment variables (`AEOUT`, `AE_OUTCOME`, `AE_OUTCOME_DETAIL`,
#' `AECONTRT`, `AE_TRT_FL`, ...) are passed through unchanged and never
#' fabricated; absent variables are handled by the module's configurable
#' `ae_*_var` arguments.
#'
#' @param adae A data frame with at least `USUBJID`.
#' @param adsl Standardized ADSL used to back-fill treatment.
#' @return A standardized ADAE data frame.
#' @keywords internal
standardize_adae <- function(adae, adsl) {
  aedecod <- as.character(col_or(adae, "AEDECOD", "Pruritus"))
  aeseq <- col_or(adae, "AESEQ", seq_len(nrow(adae)))
  astdt <- to_adam_date(col_or(adae, c("ASTDT", "AESTDT", "AESTDTC"), as.Date("2025-01-15")))
  aendt <- to_adam_date(col_or(adae, c("AENDT", "AEENDT", "AEENDTC"), astdt + 7L))

  # Event duration: keep whatever the source provides (`AEDUR_MON` in months or
  # `ADURN` in days; the module converts `ADURN` itself). Only derive `AEDUR_MON`
  # from the start / end dates when neither variable exists.
  aedur_mon <- if ("AEDUR_MON" %in% names(adae)) {
    as.numeric(adae[["AEDUR_MON"]])
  } else if ("ADURN" %in% names(adae)) {
    NULL
  } else {
    pmax(as.numeric(aendt - astdt + 1L) / 30.4375, 0.1, na.rm = TRUE)
  }

  # AESI01-02 = composite flags; AESI03-08 = PT flags.
  pt_labels <- default_aesi_event_categories()$aedecod[3:8]
  flag_rules <- c(
    list(
      AESI01FL = toupper(trimws(aedecod)) %in% c("PRURITUS", "RASH"),
      AESI02FL = toupper(trimws(aedecod)) %in% c("NAUSEA", "VOMITING")
    ),
    stats::setNames(
      lapply(pt_labels, function(pt) eq_chr(aedecod, pt)),
      sprintf("AESI%02dFL", 3:8)
    )
  )

  out <- adae %>%
    dplyr::mutate(
      STUDYID = as.character(col_or(adae, "STUDYID", "MOCK-STUDY")),
      USUBJID = as.character(.data$USUBJID),
      TRT01A = dplyr::coalesce(
        as.character(col_or(adae, "TRT01A", NA_character_)),
        as.character(adsl$TRT01A[match(as.character(.data$USUBJID), as.character(adsl$USUBJID))])
      ),
      AEDECOD = aedecod,
      AESEQ = aeseq,
      ASEQ = col_or(adae, "ASEQ", aeseq),
      ASTDT = astdt,
      AENDT = aendt,
      SAFFL = as.character(col_or(adae, "SAFFL", "Y")),
      TRTEMFL = as.character(col_or(adae, "TRTEMFL", "Y"))
    )

  # Outcome / treatment variables (AEOUT, AE_OUTCOME, AE_OUTCOME_DETAIL,
  # AECONTRT, AE_TRT_FL, ...) are passed through untouched: the module resolves
  # them via its `ae_*_var` arguments and degrades gracefully when they are absent.
  if (!is.null(aedur_mon)) {
    out[["AEDUR_MON"]] <- aedur_mon
  }
  for (nm in names(flag_rules)) {
    out[[nm]] <- if (nm %in% names(adae)) as.character(adae[[nm]]) else dplyr::if_else(flag_rules[[nm]], "Y", "N")
  }
  out
}


#' Extract earliest TEAE record per subject and category
#'
#' @keywords internal
extract_first_category_events <- function(adae, cats, require_astdt = FALSE) {
  teae <- adae %>%
    dplyr::filter(eq_chr(.data$SAFFL, "Y"), eq_chr(.data$TRTEMFL, "Y"))
  if (isTRUE(require_astdt)) {
    teae <- teae[!is.na(teae$ASTDT), , drop = FALSE]
  }

  pieces <- lapply(seq_len(nrow(cats)), function(i) {
    col <- cats$filter_col[[i]]
    sub <- teae
    if (col %in% names(sub)) {
      keep <- if (identical(cats$filter_type[[i]], "not_missing")) {
        is_present_chr(sub[[col]])
      } else {
        eq_chr(sub[[col]], cats$filter_value[[i]])
      }
      sub <- sub[keep, , drop = FALSE]
    }
    sub$PARAMCD <- as.character(cats$category_paramcd[[i]])
    sub
  })

  dplyr::bind_rows(pieces) %>%
    dplyr::arrange(.data$USUBJID, .data$PARAMCD, .data$ASTDT, .data$ASEQ) %>%
    dplyr::group_by(.data$USUBJID, .data$PARAMCD) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup() %>%
    dplyr::select("USUBJID", "PARAMCD", EVNTDT = "ASTDT", SRCSEQ = "ASEQ")
}


#' Derive a mock ADAETTE from ADSL / ADAE
#'
#' Includes every default AESI category that has at least one matching ADAE
#' record. Empty baskets are omitted from the PARAMCD dropdown.
#'
#' @param adsl Standardized ADSL.
#' @param adae Standardized ADAE.
#' @param event_categories Category map; defaults to [default_aesi_event_categories()].
#' @return An ADAETTE-like data frame.
#' @keywords internal
derive_mock_adaette <- function(adsl, adae, event_categories = default_aesi_event_categories()) {
  event_categories <- normalize_event_categories(event_categories)
  has_events <- vapply(seq_len(nrow(event_categories)), function(i) {
    col <- event_categories$filter_col[[i]]
    col %in% names(adae) && any(eq_chr(adae[[col]], event_categories$filter_value[[i]]))
  }, logical(1))
  cats <- event_categories[has_events, , drop = FALSE]
  if (nrow(cats) == 0L) {
    stop(
      "[derive_mock_adaette] No showcase AESI categories with events were found in ADAE.",
      call. = FALSE
    )
  }

  event_defs <- tibble::tibble(
    PARAMCD = as.character(cats$category_paramcd),
    PARAMN = as.integer(cats$paramn_base),
    PARAM = paste0("Time to First ", cats$flag_label, " TEAE (months)"),
    AEDECOD = as.character(cats$flag_label)
  )
  event_source <- extract_first_category_events(adae, cats)

  adsl %>%
    dplyr::filter(.data$SAFFL == "Y", !is.na(.data$TRTSDT)) %>%
    dplyr::mutate(CENSOR_DT = row_min_date(.data$TRTEDT + 30L, .data$LSTALVDT)) %>%
    tidyr::crossing(event_defs) %>%
    dplyr::left_join(event_source, by = c("USUBJID", "PARAMCD")) %>%
    dplyr::mutate(
      ADT = dplyr::coalesce(.data$EVNTDT, .data$CENSOR_DT),
      CNSR = dplyr::if_else(!is.na(.data$EVNTDT), 0L, 1L),
      AVAL = as.numeric(.data$ADT - .data$TRTSDT + 1L) / 30.4375,
      AVALU = "MONTHS",
      EVNTDESC = dplyr::if_else(
        .data$CNSR == 0L,
        "Subject has at least one record of this Event",
        "Subject has no record of this Event"
      ),
      SRCDOM = dplyr::if_else(.data$CNSR == 0L, "ADAE", "ADSL"),
      SRCVAR = dplyr::if_else(.data$CNSR == 0L, "ASEQ", "LSTALVDT")
    ) %>%
    dplyr::arrange(.data$USUBJID, .data$PARAMN, .data$PARAMCD) %>%
    dplyr::group_by(.data$USUBJID) %>%
    dplyr::mutate(ASEQ = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      "STUDYID", "USUBJID", "ASEQ", "PARAMCD", "PARAM", "PARAMN", "AEDECOD",
      "ADT", "AVAL", "AVALU", "CNSR", "EVNTDESC", "SRCDOM", "SRCVAR", "SRCSEQ"
    )
}


#' Create synthetic ADSL / ADAE / ADAETTE fixtures
#'
#' Builds small in-memory ADaM-style datasets suitable for demos and unit tests.
#' No real patient data are used.
#'
#' The `variable_set` argument controls which ADAE variables describe the event
#' outcome, treatment and duration:
#' \describe{
#'   \item{`"standard"`}{CDISC-style `AEOUT` (e.g. `"RECOVERED/RESOLVED"`),
#'     `AECONTRT` (`"Y"` / `"N"`) and day-based `ADURN`.}
#'   \item{`"custom"`}{Custom derived variables `AE_OUTCOME` (display labels),
#'     `AE_OUTCOME_DETAIL` (treatment detail), `AE_TRT_FL` (`"Yes"` / `"No"`) and
#'     month-based `AEDUR_MON`.}
#' }
#'
#' The fixtures contain two treatment arms (`"Dose A"`, `"Dose B"`; six
#' participants each) so that the T3 comparison (hazard ratio, log-rank test)
#' can be demonstrated and tested:
#' \itemize{
#'   \item `AESI05` and `AESI02`: one event and several censored records in
#'     each arm (estimable comparison).
#'   \item `AESI01`: events in `"Dose A"` only, i.e. the zero-event arm case in
#'     which the hazard ratio is `NE` (not estimable).
#' }
#'
#' @param seed Optional integer seed for reproducible demographics sampling.
#' @param variable_set (`character(1)`) `"standard"` (default) or `"custom"`; see
#'   Details.
#' @return A named list with `ADSL`, `ADAE`, and `ADAETTE`.
#' @examples
#' data <- make_synthetic_aesi_data()
#' names(data$ADAE)
#'
#' # Custom outcome / treatment variables
#' custom <- make_synthetic_aesi_data(variable_set = "custom")
#' c("AE_OUTCOME", "AE_OUTCOME_DETAIL", "AE_TRT_FL") %in% names(custom$ADAE)
#' @export
make_synthetic_aesi_data <- function(seed = 1L, variable_set = c("standard", "custom")) {
  variable_set <- match.arg(variable_set)
  checkmate::assert_int(seed, null.ok = TRUE)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  trtsdt <- as.Date("2025-01-01") + rep(0:5, 2)
  adsl_raw <- tibble::tibble(
    STUDYID = "MOCK-STUDY",
    USUBJID = sprintf("SUBJ-%03d", 1:12),
    TRT01A = rep(c("Dose A", "Dose B"), each = 6),
    TRTSDT = trtsdt,
    TRTEDT = trtsdt + 84L,
    LSTALVDT = trtsdt + 114L,
    SAFFL = "Y",
    AGE = sample(35:75, 12, replace = TRUE),
    SEX = rep(c("F", "M"), 6),
    RACE = rep(c("Asian", "White", "Black or African American"), length.out = 12),
    COUNTRY = rep(c("Country A", "Country B", "Country C"), length.out = 12)
  )

  astdt <- as.Date("2025-01-10") + c(0, 8, 15, 20, 9, 18, 25)
  ae_days <- c(5, 3, 10, 7, 4, 8, 2)
  adae_raw <- tibble::tibble(
    STUDYID = "MOCK-STUDY",
    USUBJID = c("SUBJ-001", "SUBJ-002", "SUBJ-003", "SUBJ-004", "SUBJ-007", "SUBJ-008", "SUBJ-009"),
    ASEQ = seq_len(7),
    AEDECOD = c(
      "Pruritus",
      "Diarrhoea",
      "Nausea",
      "Rash",
      "Diarrhoea",
      "Vomiting",
      "Headache"
    ),
    ASTDT = astdt,
    AENDT = astdt + ae_days,
    SAFFL = "Y",
    TRTEMFL = "Y"
  )

  if (identical(variable_set, "standard")) {
    adae_raw$AEOUT <- c(
      "RECOVERED/RESOLVED", "RECOVERING/RESOLVING", "NOT RECOVERED/NOT RESOLVED",
      "RECOVERED/RESOLVED", "FATAL", "RECOVERED/RESOLVED WITH SEQUELAE", "UNKNOWN"
    )
    adae_raw$AECONTRT <- c("Y", "Y", "N", "Y", "N", "Y", "N")
    # ADURN: duration in days (ADURU = "DAY"), inclusive of start and end dates.
    adae_raw$ADURN <- as.numeric(ae_days) + 1
  } else {
    adae_raw$AE_OUTCOME <- c(
      "Recovered/Resolved", "Recovering", "Not recovered", "Recovered/Resolved",
      "Fatal", "Recovered/Resolved with Sequelae", "Unknown"
    )
    adae_raw$AE_OUTCOME_DETAIL <- c(
      "With Treatment", "With Treatment", "Without Treatment", "With Treatment",
      "Without Treatment", "With Treatment", "Without Treatment"
    )
    adae_raw$AE_TRT_FL <- c("Yes", "Yes", "No", "Yes", "No", "Yes", "No")
    adae_raw$AEDUR_MON <- (as.numeric(ae_days) + 1) / 30.4375
  }

  adsl <- standardize_adsl(adsl_raw)
  adae <- standardize_adae(adae_raw, adsl)
  list(ADSL = adsl, ADAE = adae, ADAETTE = derive_mock_adaette(adsl, adae))
}
