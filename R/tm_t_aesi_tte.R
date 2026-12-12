# ==============================================================================
# tm_t_aesi_tte.R
#
# teal module: summary of AESI / TEAE time-to-event categories.
#
# ADaM pattern:
#   - ADAE supplies event-level records and AESI query flags (`AESIxxFL`).
#   - ADAETTE supplies the selected time-to-first-event PARAMCD/PARAM context.
# ==============================================================================


# ==============================================================================
# Internal defaults and helpers
# ==============================================================================

.default_outcome_levels <- c(
  "Recovered/Resolved",
  "Recovered/Resolved with Sequelae",
  "Recovering",
  "Not recovered",
  "Fatal",
  "Unknown"
)

.default_t4_trt_outcomes <- c("Recovered/Resolved", "Recovered/Resolved with Sequelae")

.default_section_choices <- c(
  "Participant incidence" = "T1",
  "Event duration" = "T2",
  "Time to first event" = "T3",
  "Event outcome" = "T4",
  "Events received treatment" = "T5"
)

.ui_arg_names <- c(
  "group_vars", "show_total", "output_tables", "t4_trt_filter",
  "t4_trt_filter_choices", "section_choices", "show_hr", "show_pvalue", "ref_arm"
)

.server_arg_names <- c(
  "footnotes", "adsl_name", "ae_name", "tte_name", "subject_var", "paramcd_var",
  "param_var", "cnsr_var", "aedecod_var", "ae_duration_var",
  "ae_duration_fallback_var", "ae_duration_divisor", "aval_var",
  "ae_outcome_var", "ae_outcome_fallback_vars", "ae_outcome_detail_var",
  "ae_treatment_flag_var", "ae_treatment_flag_fallback_vars", "contrt_levels",
  "outcome_levels", "t4_trt_outcomes", "population_var", "population_value",
  "ae_population_var", "ae_treatment_emergent_var",
  "ae_treatment_emergent_value", "show_hr", "show_pvalue", "ref_arm",
  "pval_format", "event_categories", "param_to_aedecod_fn"
)

.code_var_arg_names <- c(
  "ae_outcome_var", "ae_outcome_fallback_vars", "ae_outcome_detail_var",
  "ae_treatment_flag_var", "ae_treatment_flag_fallback_vars",
  "ae_duration_var", "ae_duration_fallback_var"
)


#' @keywords internal
assert_strings <- function(env, required = character(0), optional = character(0)) {
  for (nm in required) checkmate::assert_string(env[[nm]], .var.name = nm)
  for (nm in optional) checkmate::assert_string(env[[nm]], null.ok = TRUE, .var.name = nm)
  invisible(TRUE)
}


#' @keywords internal
scalar_chr_or <- function(x, fallback = NULL) {
  if (length(x) == 1L && !is.na(x[[1L]]) && nzchar(as.character(x[[1L]]))) {
    as.character(x[[1L]])
  } else {
    fallback
  }
}


#' @keywords internal
assert_required_cols <- function(df, cols, df_name = deparse(substitute(df))) {
  checkmate::assert_data_frame(df)
  checkmate::assert_character(cols, min.len = 1L, any.missing = FALSE)
  checkmate::assert_string(df_name)

  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(
      sprintf("[%s] Missing required column(s): %s", df_name, paste(missing_cols, collapse = ", ")),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


#' @keywords internal
is_present_chr <- function(x) {
  !is.na(x) & nzchar(trimws(as.character(x)))
}


#' @keywords internal
eq_chr <- function(x, value) {
  toupper(trimws(as.character(x))) == toupper(trimws(as.character(value)))
}


#' @keywords internal
filter_by_value_if_present <- function(df, var, value) {
  if (is.null(var) || !(var %in% names(df))) {
    return(df)
  }

  if (is.logical(value)) {
    return(df[!is.na(df[[var]]) & df[[var]] == value, , drop = FALSE])
  }

  df[eq_chr(df[[var]], value), , drop = FALSE]
}


#' @keywords internal
first_nonmissing <- function(x) {
  x <- x[is_present_chr(x)]
  if (length(x) == 0L) NA_character_ else as.character(x[[1L]])
}


#' @keywords internal
format_count_fraction_fixed_dp <- function(x, ...) {
  if (is.null(x) || length(x) == 0L) {
    return("")
  }
  if (!is.numeric(x)) {
    return(as.character(x[[1L]]))
  }
  if (length(x) == 1L) {
    return(sprintf("%d", as.integer(x[[1L]])))
  }
  sprintf("%d (%.1f)", as.integer(x[[1L]]), x[[2L]])
}


#' @keywords internal
make_numeric_summary_cells <- function(x, number_label = "Number") {
  checkmate::assert_atomic_vector(x)
  checkmate::assert_string(number_label)

  x <- x[!is.na(x)]
  row_names <- c(number_label, "Mean (SD)", "Median", "Q1, Q3", "Min, Max")

  if (length(x) == 0L) {
    return(stats::setNames(
      c(
        list(rtables::rcell(0L, format = "xx")),
        rep(list(rtables::rcell(NULL)), length(row_names) - 1L)
      ),
      row_names
    ))
  }

  q <- stats::quantile(x, probs = c(0.25, 0.75), type = 2, names = FALSE)
  sdx <- if (length(x) > 1L) stats::sd(x) else NA_real_

  rows <- list(
    rtables::rcell(length(x), format = "xx"),
    rtables::rcell(c(mean(x), sdx), format = "xx.xx (xx.xxx)"),
    rtables::rcell(stats::median(x), format = "xx.xx"),
    rtables::rcell(c(q[[1L]], q[[2L]]), format = "xx.xx, xx.xx"),
    rtables::rcell(c(min(x), max(x)), format = "xx.x, xx.x")
  )
  names(rows) <- row_names
  rows
}


#' @keywords internal
count_pct_cell <- function(n, denom) {
  rtables::rcell(
    c(n, if (denom > 0L) n / denom * 100 else 0),
    format = format_count_fraction_fixed_dp
  )
}


#' Map CDISC-style AEOUT values to module T4 labels
#'
#' Recognized terms (case-insensitive) are mapped to the display labels used by
#' T4; unrecognized values are returned unchanged.
#'
#' @param x Character vector of outcome values (e.g. `AEOUT`).
#' @return Character vector of the same length.
#' @keywords internal
normalize_aeout <- function(x) {
  u <- toupper(trimws(as.character(x)))
  dplyr::case_when(
    u %in% c("FATAL") ~ "Fatal",
    u %in% c("NOT RECOVERED/NOT RESOLVED", "NOT RECOVERED", "NOT RESOLVED") ~ "Not recovered",
    u %in% c("RECOVERED/RESOLVED", "RECOVERED", "RESOLVED") ~ "Recovered/Resolved",
    u %in% c(
      "RECOVERED/RESOLVED WITH SEQUELAE",
      "RECOVERED WITH SEQUELAE",
      "RESOLVED WITH SEQUELAE"
    ) ~ "Recovered/Resolved with Sequelae",
    u %in% c("RECOVERING/RESOLVING", "RECOVERING") ~ "Recovering",
    u %in% c("UNKNOWN", "") | is.na(u) ~ "Unknown",
    TRUE ~ as.character(x)
  )
}


#' Map AECONTRT-style flags to Yes/No
#'
#' @param x Character vector of treatment flags (`Y`/`N`/`Yes`/`No`).
#' @return Character vector of the same length.
#' @keywords internal
normalize_contrt <- function(x) {
  u <- toupper(trimws(as.character(x)))
  dplyr::case_when(
    u %in% c("Y", "YES") ~ "Yes",
    u %in% c("N", "NO") ~ "No",
    TRUE ~ as.character(x)
  )
}


#' First candidate variable that exists in a data frame
#'
#' @param df A data frame.
#' @param candidates Character vector of variable names in priority order;
#'   `NULL` / `NA` entries are ignored.
#' @return `character(1)` name of the first candidate present in `df`, or `NULL`.
#' @keywords internal
resolve_first_present_var <- function(df, candidates) {
  checkmate::assert_data_frame(df)
  candidates <- unique(as.character(candidates))
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  hit <- candidates[candidates %in% names(df)]
  if (length(hit) == 0L) NULL else hit[[1L]]
}


#' Resolve configurable ADAE / ADAETTE variables and section availability
#'
#' Chooses, per analysis section, the variable that will actually be used and
#' records whether the section can be built from the supplied data. Missing
#' variables never raise an error here; the affected section is flagged as
#' unavailable together with a human-readable reason.
#'
#' @param adae,adaette Data frames.
#' @param ae_outcome_var,ae_outcome_fallback_vars Preferred and fallback T4
#'   outcome variables (first one present in `adae` wins).
#' @param ae_outcome_detail_var Optional T4 sub-row variable.
#' @param ae_treatment_flag_var,ae_treatment_flag_fallback_vars Preferred and
#'   fallback T5 treatment-flag variables.
#' @param ae_duration_var,ae_duration_fallback_var Preferred month-based and
#'   fallback day-based T2 duration variables.
#' @param aval_var T3 analysis value variable in `adaette`.
#' @return A list with the resolved variable names (`NULL` when unavailable),
#'   `duration_source` (day-based variable to convert, or `NULL`),
#'   `section_status` (named list `T1`-`T5` with `available` / `reason`), and
#'   `notes` (character vector of informational messages).
#' @keywords internal
resolve_aesi_variables <- function(
    adae,
    adaette,
    ae_outcome_var = "AEOUT",
    ae_outcome_fallback_vars = NULL,
    ae_outcome_detail_var = NULL,
    ae_treatment_flag_var = "AECONTRT",
    ae_treatment_flag_fallback_vars = NULL,
    ae_duration_var = "AEDUR_MON",
    ae_duration_fallback_var = "ADURN",
    aval_var = "AVAL") {
  checkmate::assert_data_frame(adae)
  checkmate::assert_data_frame(adaette)
  assert_strings(
    environment(),
    required = c("ae_outcome_var", "ae_treatment_flag_var", "ae_duration_var", "aval_var"),
    optional = c("ae_outcome_detail_var", "ae_duration_fallback_var")
  )
  checkmate::assert_character(ae_outcome_fallback_vars, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_character(ae_treatment_flag_fallback_vars, null.ok = TRUE, any.missing = FALSE)

  notes <- character(0)
  status_for <- function(var, candidates, dataset) {
    if (!is.null(var)) {
      return(list(available = TRUE, reason = NA_character_))
    }
    list(
      available = FALSE,
      reason = sprintf(
        "variable %s not found in %s",
        paste(sprintf("'%s'", unique(candidates)), collapse = " / "),
        dataset
      )
    )
  }

  # T2: preferred month-based variable, else day-based fallback (converted later)
  has_dur <- ae_duration_var %in% names(adae)
  has_dur_fb <- !is.null(ae_duration_fallback_var) && ae_duration_fallback_var %in% names(adae)
  duration_var <- if (has_dur || has_dur_fb) ae_duration_var else NULL
  duration_source <- if (!has_dur && has_dur_fb) ae_duration_fallback_var else NULL

  aval_resolved <- if (aval_var %in% names(adaette)) aval_var else NULL
  outcome_candidates <- c(ae_outcome_var, ae_outcome_fallback_vars)
  outcome_var <- resolve_first_present_var(adae, outcome_candidates)
  outcome_detail_var <- NULL
  if (!is.null(ae_outcome_detail_var)) {
    if (ae_outcome_detail_var %in% names(adae)) {
      outcome_detail_var <- ae_outcome_detail_var
    } else {
      notes <- c(notes, sprintf("T4 sub-rows omitted: variable '%s' not found in ADAE.", ae_outcome_detail_var))
    }
  }
  treatment_candidates <- c(ae_treatment_flag_var, ae_treatment_flag_fallback_vars)
  treatment_flag_var <- resolve_first_present_var(adae, treatment_candidates)

  list(
    outcome_var = outcome_var,
    outcome_detail_var = outcome_detail_var,
    treatment_flag_var = treatment_flag_var,
    duration_var = duration_var,
    duration_source = duration_source,
    aval_var = aval_resolved,
    section_status = list(
      T1 = list(available = TRUE, reason = NA_character_),
      T2 = status_for(duration_var, c(ae_duration_var, ae_duration_fallback_var), "ADAE"),
      T3 = status_for(aval_resolved, aval_var, "ADAETTE"),
      T4 = status_for(outcome_var, outcome_candidates, "ADAE"),
      T5 = status_for(treatment_flag_var, treatment_candidates, "ADAE")
    ),
    notes = notes
  )
}


#' Default function to derive AE preferred term from a PARAM string
#'
#' @param param_value `character(1)` PARAM label from the TTE dataset.
#' @return `character(1)` derived AE preferred-term string.
#' @export
default_param_to_aedecod <- function(param_value) {
  checkmate::assert_string(param_value, na.ok = FALSE)

  param_value |>
    stringr::str_replace("^Time to First\\s+", "") |>
    stringr::str_replace("\\s+TEAE \\(months\\)$", "") |>
    stringr::str_trim()
}


# ==============================================================================
# Layer 1 - AESI event model
# ==============================================================================

#' Default AESI event category definitions
#'
#' Generic adverse-events-of-special-interest (AESI) category map used by the module.
#' Categories are labeled `AESI01`–`AESI08` with corresponding `PARAMCD` values.
#' All categories use CDISC-style `AESIxxFL` flags (`Y`/`N`):
#' - `AESI01`–`AESI02`: composite flag baskets
#' - `AESI03`–`AESI08`: preferred-term (PT) flags (one PT per flag)
#'
#' @return A data frame of category definitions.
#' @export
default_aesi_event_categories <- function() {
  pt_labels <- c(
    "Pruritus",
    "Erythema",
    "Diarrhoea",
    "Nausea",
    "Headache",
    "Dizziness"
  )
  aesi_ids <- sprintf("AESI%02d", 1:8)
  aesi_fl <- paste0(aesi_ids, "FL")

  data.frame(
    flag_id = aesi_ids,
    # Composite flags use generic labels; PT flags keep AEDECOD text as the label.
    flag_label = c(aesi_ids[1:2], pt_labels),
    paramcd_prefix = aesi_ids,
    paramn_base = 1:8,
    category_paramcd = aesi_ids,
    filter_type = rep("flag", 8L),
    filter_col = aesi_fl,
    filter_value = rep("Y", 8L),
    aedecod = c(rep(NA_character_, 2L), pt_labels),
    stringsAsFactors = FALSE
  )
}


#' @keywords internal
normalize_event_categories <- function(event_categories) {
  required <- c(
    "flag_id", "flag_label", "paramcd_prefix", "paramn_base", "category_paramcd",
    "filter_type", "filter_col", "filter_value", "aedecod"
  )
  assert_required_cols(event_categories, required, "event_categories")

  # Category naming and flag columns are caller-defined; only the structure is checked.
  checkmate::assert_character(event_categories$filter_col, any.missing = FALSE, .var.name = "event_categories$filter_col")
  checkmate::assert_subset(
    unique(event_categories$filter_type),
    c("flag", "not_missing"),
    .var.name = "event_categories$filter_type"
  )
  event_categories
}


#' @keywords internal
match_category_row <- function(paramcd, param, aedecod, event_categories) {
  category_idx <- eq_chr(event_categories$category_paramcd, paramcd)
  prefix_idx <- startsWith(toupper(paramcd), toupper(event_categories$paramcd_prefix))
  label_idx <- eq_chr(event_categories$flag_label, aedecod) | eq_chr(event_categories$flag_label, param)

  idx <- which(category_idx | (prefix_idx & label_idx))
  if (length(idx) == 0L) {
    idx <- which(prefix_idx)
  }
  if (length(idx) == 0L) {
    return(NULL)
  }

  event_categories[idx[[1L]], , drop = FALSE]
}


#' @keywords internal
derive_selected_event_spec <- function(
    tte,
    paramcd,
    event_categories,
    paramcd_var = "PARAMCD",
    param_var = "PARAM",
    aedecod_var = "AEDECOD",
    param_to_aedecod_fn = default_param_to_aedecod) {
  assert_required_cols(tte, paramcd_var, "tte")

  tte_sel <- tte[eq_chr(tte[[paramcd_var]], paramcd), , drop = FALSE]
  selected_param <- if (param_var %in% names(tte_sel)) first_nonmissing(tte_sel[[param_var]]) else NA_character_
  selected_aedecod <- if (aedecod_var %in% names(tte_sel)) first_nonmissing(tte_sel[[aedecod_var]]) else NA_character_

  if (!is_present_chr(selected_aedecod) && is_present_chr(selected_param)) {
    selected_aedecod <- param_to_aedecod_fn(selected_param)
  }

  category_row <- match_category_row(paramcd, selected_param, selected_aedecod, event_categories)
  is_category_level <- !is.null(category_row) &&
    (eq_chr(paramcd, category_row$category_paramcd) ||
       eq_chr(selected_aedecod, category_row$flag_label))

  list(
    paramcd = paramcd,
    param = selected_param,
    aedecod = selected_aedecod,
    category = category_row,
    is_category_level = isTRUE(is_category_level),
    label = if (!is.null(category_row) && isTRUE(is_category_level)) {
      category_row$flag_label[[1L]]
    } else if (is_present_chr(selected_aedecod)) {
      selected_aedecod
    } else if (is_present_chr(selected_param)) {
      selected_param
    } else {
      paramcd
    }
  )
}


#' @keywords internal
filter_adae_by_event_spec <- function(ae, spec, aedecod_var = "AEDECOD") {
  out <- ae
  category <- spec$category
  unavailable_reason <- NULL

  if (!is.null(category)) {
    filter_col <- category$filter_col[[1L]]
    filter_type <- category$filter_type[[1L]]
    filter_value <- category$filter_value[[1L]]

    if (!filter_col %in% names(out)) {
      # A missing flag must not fall through to every adverse event.
      unavailable_reason <- sprintf("variable '%s' not found in ADAE", filter_col)
      out <- out[0L, , drop = FALSE]
    } else if (identical(filter_type, "not_missing")) {
      out <- out[is_present_chr(out[[filter_col]]), , drop = FALSE]
    } else if (identical(filter_type, "flag")) {
      out <- out[eq_chr(out[[filter_col]], filter_value), , drop = FALSE]
    }
  }

  target_pt <- spec$aedecod
  # Category-level rows are selected by the flag above. Other PARAMCDs match
  # AEDECOD exactly; a regular expression partial-matches and mishandles parentheses.
  needs_pt_filter <- is.null(unavailable_reason) &&
    is_present_chr(target_pt) &&
    !isTRUE(spec$is_category_level)

  if (needs_pt_filter && aedecod_var %in% names(out)) {
    out <- out[eq_chr(out[[aedecod_var]], target_pt), , drop = FALSE]
  }

  if (!is.null(unavailable_reason)) {
    attr(out, "unavailable_reason") <- unavailable_reason
  }
  out
}


# ==============================================================================
# Layer 2 - Data preparation
# ==============================================================================

#' Prepare datasets for the AESI event summary
#'
#' Filters the analysis populations, selects the ADAE / ADAETTE records for the
#' chosen category, and resolves the configurable ADAE variables used by the
#' T2, T4 and T5 sections (see [resolve_aesi_variables()]). Missing optional
#' variables do not raise an error; the affected sections are flagged in
#' `$vars$section_status`. A missing category filter column (for example
#' `AESI05FL`) does the same for the adverse-event sections instead of counting
#' every adverse event. Preferred-term matching is exact.
#'
#' @inheritParams tm_t_aesi_tte
#' @param adsl,adae,adaette Data frames.
#' @param paramcd (`character(1)`) Selected PARAMCD in `adaette`.
#' @param arm_var (`character(1)`) Treatment / grouping variable in ADSL.
#' @return A list with `anl_ae`, `anl_tte` (events only), `tte_all` (events and
#'   censored records of the selected PARAMCD), `alt_counts_df`, `event_spec`,
#'   `cat_label`, `arm_var`, `arm_levels` and `vars` (resolved variables and
#'   section availability).
#' @examples
#' data <- make_synthetic_aesi_data()
#' prepped <- prep_aesi_tte_data(data$ADSL, data$ADAE, data$ADAETTE, paramcd = "AESI01")
#' prepped$cat_label
#' @export
prep_aesi_tte_data <- function(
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
    param_to_aedecod_fn = default_param_to_aedecod) {
  event_categories <- normalize_event_categories(event_categories)
  checkmate::assert_data_frame(adsl)
  checkmate::assert_data_frame(adae)
  checkmate::assert_data_frame(adaette)
  checkmate::assert_number(ae_duration_divisor, lower = 0, finite = TRUE)

  assert_required_cols(adsl, c(subject_var, arm_var), "adsl")
  assert_required_cols(adae, c(subject_var, aedecod_var), "adae")
  assert_required_cols(adaette, c(subject_var, paramcd_var, param_var, cnsr_var), "adaette")

  pop_adsl <- filter_by_value_if_present(adsl, population_var, population_value)
  arm_levels <- if (is.factor(adsl[[arm_var]])) {
    levels(adsl[[arm_var]])
  } else {
    sort(unique(stats::na.omit(as.character(pop_adsl[[arm_var]]))))
  }
  if (length(arm_levels) == 0L) {
    arm_levels <- sort(unique(stats::na.omit(as.character(adsl[[arm_var]]))))
  }

  pop_adsl[[arm_var]] <- factor(as.character(pop_adsl[[arm_var]]), levels = arm_levels)
  arm_map <- pop_adsl[!duplicated(pop_adsl[[subject_var]]), c(subject_var, arm_var), drop = FALSE]

  add_arm <- function(df) {
    idx <- match(df[[subject_var]], arm_map[[subject_var]])
    df[[arm_var]] <- factor(as.character(arm_map[[arm_var]][idx]), levels = arm_levels)
    df
  }

  ae0 <- adae %>%
    filter_by_value_if_present(ae_population_var, population_value) %>%
    filter_by_value_if_present(ae_treatment_emergent_var, ae_treatment_emergent_value)
  ae0 <- ae0[ae0[[subject_var]] %in% pop_adsl[[subject_var]], , drop = FALSE]

  spec <- derive_selected_event_spec(
    tte = adaette,
    paramcd = paramcd,
    event_categories = event_categories,
    paramcd_var = paramcd_var,
    param_var = param_var,
    aedecod_var = aedecod_var,
    param_to_aedecod_fn = param_to_aedecod_fn
  )

  anl_ae <- filter_adae_by_event_spec(ae0, spec, aedecod_var = aedecod_var)
  event_filter_reason <- attr(anl_ae, "unavailable_reason")
  # All records (events and censored) of the selected PARAMCD: needed by the
  # Cox / log-rank comparison, whereas `anl_tte` keeps events only for T3 summaries.
  tte_all <- adaette[
    eq_chr(adaette[[paramcd_var]], paramcd) & adaette[[subject_var]] %in% pop_adsl[[subject_var]],
    ,
    drop = FALSE
  ]
  anl_tte <- tte_all[!is.na(tte_all[[cnsr_var]]) & tte_all[[cnsr_var]] == 0, , drop = FALSE]

  # Resolve configurable ADAE / ADAETTE variables; missing ones disable
  # the affected section instead of raising an error.
  vars <- resolve_aesi_variables(
    adae = adae,
    adaette = adaette,
    ae_outcome_var = ae_outcome_var,
    ae_outcome_fallback_vars = ae_outcome_fallback_vars,
    ae_outcome_detail_var = ae_outcome_detail_var,
    ae_treatment_flag_var = ae_treatment_flag_var,
    ae_treatment_flag_fallback_vars = ae_treatment_flag_fallback_vars,
    ae_duration_var = ae_duration_var,
    ae_duration_fallback_var = ae_duration_fallback_var,
    aval_var = aval_var
  )

  # T1, T2, T4 and T5 count ADAE rows, so a missing category flag makes them
  # unavailable. T3 is read from ADAETTE and does not use that flag.
  if (!is.null(event_filter_reason)) {
    for (section in c("T1", "T2", "T4", "T5")) {
      vars$section_status[[section]] <- list(available = FALSE, reason = event_filter_reason)
    }
  }

  # Day-based fallback (e.g. ADURN) is converted to months under the preferred name.
  if (!is.null(vars$duration_source)) {
    anl_ae[[vars$duration_var]] <- as.numeric(anl_ae[[vars$duration_source]]) / ae_duration_divisor
  }

  list(
    anl_ae = add_arm(anl_ae),
    anl_tte = add_arm(anl_tte),
    tte_all = add_arm(tte_all),
    alt_counts_df = pop_adsl,
    event_spec = spec,
    cat_label = spec$label,
    arm_var = arm_var,
    arm_levels = arm_levels,
    cnsr_var = cnsr_var,
    vars = vars
  )
}


# ==============================================================================
# Layer 3 - rtables analysis functions and layout builders
# ==============================================================================

#' @keywords internal
a_incidence <- function(df, .var, .N_col, subject_var = "USUBJID", ...) {
  assert_required_cols(df, subject_var, "df")
  rtables::in_rows(
    "Participant incidence, n (%)" = count_pct_cell(length(unique(df[[subject_var]])), .N_col)
  )
}


#' @keywords internal
a_event_duration <- function(df, .var, .N_col, duration_var = "AEDUR_MON", ...) {
  values <- if (duration_var %in% names(df)) df[[duration_var]] else numeric(0)
  rtables::in_rows(.list = make_numeric_summary_cells(values, number_label = "Number"))
}


#' T3 analysis function: summary of time to first event, optionally followed by
#' hazard-ratio and log-rank rows
#'
#' @param comparison Output of [compute_tte_comparison()] or `NULL`.
#' @param show_hr,show_pvalue (`logical(1)`) Append the HR / p-value rows.
#' @param pval_format (`character(1)`) `sprintf()` pattern for the p-value.
#' @param .spl_context Split context supplied by `rtables`; used to identify the
#'   arm of the column being filled.
#' @keywords internal
a_tte_desc <- function(
    df,
    .var,
    .N_col,
    aval_var = "AVAL",
    .spl_context = NULL,
    comparison = NULL,
    show_hr = FALSE,
    show_pvalue = FALSE,
    pval_format = "%.4f",
    ...) {
  values <- if (aval_var %in% names(df)) df[[aval_var]] else numeric(0)
  cells <- make_numeric_summary_cells(values, number_label = "Number")

  if (is.null(comparison) || !(isTRUE(show_hr) || isTRUE(show_pvalue))) {
    return(rtables::in_rows(.list = cells))
  }

  # Column identity: arm name for arm columns, anything else (e.g. "Total") is blank.
  col_id <- if (!is.null(.spl_context) && "cur_col_id" %in% names(.spl_context)) {
    as.character(.spl_context$cur_col_id[[1L]])
  } else {
    NA_character_
  }
  ref_arm <- comparison$ref_arm
  is_ref <- !is.na(col_id) && identical(col_id, ref_arm)
  hit <- comparison$results[comparison$results$arm %in% col_id, , drop = FALSE]
  comp_cell <- function(ref_txt, val_txt) {
    txt <- if (is_ref) ref_txt else if (nrow(hit) == 1L) val_txt else ""
    rtables::rcell(txt, format = "xx")
  }

  if (isTRUE(show_hr)) {
    cells[[sprintf("Hazard Ratio (95%% CI) vs %s", ref_arm)]] <- comp_cell(
      "Reference",
      if (nrow(hit) == 1L) format_hr_ci(hit$hr, hit$lcl, hit$ucl) else ""
    )
  }
  if (isTRUE(show_pvalue)) {
    cells[["p-value (Log-Rank)"]] <- comp_cell(
      "-",
      if (nrow(hit) == 1L) format_pvalue(hit$pvalue, pval_format) else ""
    )
  }
  rtables::in_rows(.list = cells)
}


#' @keywords internal
a_event_outcome <- function(
    df,
    .var,
    .N_col,
    outcome_var = "AEOUT",
    outcome_levels = .default_outcome_levels,
    subrow_var = NULL,
    subrow_levels = NULL,
    t4_trt_outcomes = .default_t4_trt_outcomes,
    ...) {
  total <- nrow(df)
  rows <- list()
  row_labels <- character(0)
  row_names <- character(0)
  add_row <- function(label, name, n) {
    rows[[length(rows) + 1L]] <<- count_pct_cell(n, total)
    row_labels <<- c(row_labels, label)
    row_names <<- c(row_names, name)
  }

  # Raw CDISC terms (e.g. "NOT RECOVERED/NOT RESOLVED") and display labels are
  # both mapped to the T4 labels; matching is case-insensitive.
  # Analyze on the subject id so a missing outcome stays in the event
  # denominator. normalize_aeout() maps NA and blank values to "Unknown".
  outcome_values <- if (outcome_var %in% names(df)) normalize_aeout(df[[outcome_var]]) else rep("Unknown", total)
  has_subrows <- !is.null(subrow_var) && !is.null(subrow_levels) && subrow_var %in% names(df)

  for (outcome in outcome_levels) {
    is_outcome <- !is.na(outcome_values) & eq_chr(outcome_values, outcome)
    add_row(outcome, outcome, sum(is_outcome))

    if (has_subrows && outcome %in% t4_trt_outcomes) {
      for (sub_level in subrow_levels) {
        is_sub <- !is.na(df[[subrow_var]]) & eq_chr(df[[subrow_var]], sub_level)
        # Internal names must be unique: the same sub-level repeats under each outcome.
        add_row(paste0("    ", sub_level), paste(outcome, sub_level, sep = " | "), sum(is_outcome & is_sub))
      }
    }
  }

  rtables::in_rows(.list = rows, .names = row_names, .labels = row_labels)
}


#' @keywords internal
a_event_treatment <- function(
    df,
    .var,
    .N_col,
    contrt_var = "AECONTRT",
    contrt_levels = c("Yes", "No"),
    ...) {
  total <- nrow(df)
  raw_values <- if (contrt_var %in% names(df)) as.character(df[[contrt_var]]) else rep(NA_character_, total)
  # "Y"/"N" (CDISC controlled terminology) and "Yes"/"No" are treated alike.
  norm_values <- normalize_contrt(raw_values)

  rows <- stats::setNames(
    lapply(contrt_levels, function(level_i) {
      hit <- !is.na(raw_values) & (eq_chr(raw_values, level_i) | eq_chr(norm_values, level_i))
      count_pct_cell(sum(hit), total)
    }),
    contrt_levels
  )
  rtables::in_rows(.list = rows)
}


#' Placeholder analysis function for sections that cannot be built
#'
#' Emits a single labelled row with empty cells so that the section stays
#' visible (and `rbind()`-compatible) in the final table.
#'
#' @keywords internal
a_section_unavailable <- function(df, .var, .N_col, reason = "variable not found", ...) {
  rows <- list(rtables::rcell(NULL))
  names(rows) <- paste0("Not available: ", reason)
  rtables::in_rows(.list = rows)
}


#' @keywords internal
aesi_section_titles <- function() {
  c(
    T1 = "Participant incidence",
    T2 = "Event duration (months)",
    T3 = "Time from first dose to first event (months)",
    T4 = "Event outcome",
    T5 = "Number of Events Received Treatment"
  )
}


#' @keywords internal
build_aesi_tte_layout <- function(section, arm_var, show_total, subject_var, vars, opts, unavailable_reason = NULL) {
  titles <- aesi_section_titles()
  if (!section %in% names(titles)) {
    stop(sprintf("[build_aesi_tte_layout] Unknown section: %s", section), call. = FALSE)
  }

  lyt <- rtables::basic_table() |> rtables::split_cols_by(arm_var)
  if (isTRUE(show_total)) {
    lyt <- lyt |> rtables::add_overall_col("Total")
  }

  # Config-driven section dispatch: unavailable sections emit an info row,
  # keeping full details in the footer to preserve a narrow label column.
  spec <- if (!is.null(unavailable_reason)) {
    list(
      var = subject_var,
      afun = a_section_unavailable,
      extra_args = list(reason = "required variable not found (see note)"),
      table_names = paste0("unavailable_", section),
      show_labels = "visible",
      var_labels = titles[[section]]
    )
  } else {
    switch(
      section,
      T1 = list(
        var = subject_var,
        afun = a_incidence,
        extra_args = list(subject_var = subject_var),
        table_names = "participant_incidence",
        show_labels = "hidden"
      ),
      T2 = list(
        var = vars$duration_var,
        afun = a_event_duration,
        extra_args = list(duration_var = vars$duration_var),
        var_labels = titles[["T2"]]
      ),
      T3 = list(
        var = vars$aval_var,
        afun = a_tte_desc,
        extra_args = list(
          aval_var = vars$aval_var,
          comparison = opts$t3_comparison,
          show_hr = opts$show_hr,
          show_pvalue = opts$show_pvalue,
          pval_format = opts$pval_format
        ),
        var_labels = titles[["T3"]]
      ),
      T4 = list(
        var = subject_var,
        afun = a_event_outcome,
        extra_args = list(
          outcome_var = vars$outcome_var,
          outcome_levels = opts$outcome_levels,
          subrow_var = if (!is.null(vars$outcome_detail_var) && length(opts$t4_subrow_levels) > 0L) {
            vars$outcome_detail_var
          } else {
            NULL
          },
          subrow_levels = opts$t4_subrow_levels,
          t4_trt_outcomes = opts$t4_trt_outcomes
        ),
        table_names = "event_outcome",
        var_labels = titles[["T4"]]
      ),
      T5 = list(
        var = subject_var,
        afun = a_event_treatment,
        extra_args = list(contrt_var = vars$treatment_flag_var, contrt_levels = opts$contrt_levels),
        table_names = "event_treatment",
        var_labels = titles[["T5"]]
      )
    )
  }

  analyze_args <- list(
    lyt = lyt,
    vars = spec$var,
    afun = spec$afun,
    extra_args = spec$extra_args,
    show_labels = spec$show_labels %||% "visible",
    section_div = " "
  )
  if (!is.null(spec$table_names)) analyze_args$table_names <- spec$table_names
  if (!is.null(spec$var_labels)) analyze_args$var_labels <- spec$var_labels
  do.call(rtables::analyze, analyze_args)
}


#' Build the combined AESI summary table
#'
#' Variables for T2 / T4 / T5 are taken from `prepped$vars` (resolved by
#' [prep_aesi_tte_data()]). Sections whose variable is missing are rendered as a
#' single "Not available" row, noted in the table footer, and (if `warn = TRUE`)
#' reported via `warning()`; they never raise an error.
#'
#' @param prepped Output of [prep_aesi_tte_data()].
#' @param output_tables (`character`) Sections to build (`"T1"`-`"T5"`).
#' @param show_total (`logical(1)`) Add a Total column.
#' @param subject_var (`character(1)`) Subject identifier variable.
#' @param contrt_levels,outcome_levels,t4_subrow_levels,t4_trt_outcomes Display
#'   levels; see [tm_t_aesi_tte()].
#' @param footnotes (`character`) Footer notes.
#' @param show_hr,show_pvalue (`logical(1)`) Add the hazard ratio (Cox model) and
#'   log-rank p-value rows to T3; every arm is compared with `ref_arm`.
#' @param ref_arm (`character(1)` or `NULL`) Reference arm; see [resolve_ref_arm()].
#' @param pval_format (`character(1)`) `sprintf()` pattern for the p-value.
#' @param warn (`logical(1)`) Emit a `warning()` for each skipped section.
#' @return An `rtables` table.
#' @examples
#' data <- make_synthetic_aesi_data()
#' prepped <- prep_aesi_tte_data(data$ADSL, data$ADAE, data$ADAETTE, paramcd = "AESI01")
#' build_aesi_tte_table(prepped, output_tables = "T1", show_total = FALSE)
#' @export
build_aesi_tte_table <- function(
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
    warn = TRUE) {
  checkmate::assert_character(output_tables, min.len = 1L, any.missing = FALSE)
  checkmate::assert_flag(show_hr)
  checkmate::assert_flag(show_pvalue)
  checkmate::assert_string(ref_arm, null.ok = TRUE)
  checkmate::assert_string(pval_format, pattern = "%[0-9]*\\.?[0-9]*f")
  checkmate::assert_flag(warn)

  vars <- prepped$vars %||% resolve_aesi_variables(prepped$anl_ae, prepped$anl_tte)

  built_sections <- list()
  section_notes <- character(0)

  # Arm comparison for T3 (HR / log-rank); computed once for all active arms.
  t3_comparison <- NULL
  want_comparison <- (isTRUE(show_hr) || isTRUE(show_pvalue)) &&
    "T3" %in% output_tables &&
    isTRUE(vars$section_status$T3$available)
  if (want_comparison) {
    arms <- present_arm_levels(prepped)
    if (length(arms) < 2L || is.null(prepped$tte_all)) {
      section_notes <- c(
        section_notes,
        "T3 hazard ratio / log-rank p-value not displayed: at least two arms with participants are required."
      )
    } else {
      t3_comparison <- compute_tte_comparison(
        tte = prepped$tte_all,
        arm_var = prepped$arm_var,
        arm_levels = arms,
        ref_arm = ref_arm,
        aval_var = vars$aval_var,
        cnsr_var = prepped$cnsr_var %||% "CNSR"
      )
      section_notes <- c(
        section_notes,
        c(
          if (isTRUE(show_hr)) "HR: Cox proportional hazards model (Efron ties), Wald 95% CI.",
          if (isTRUE(show_pvalue)) "p-value: log-rank test.",
          sprintf("Each arm is compared with the reference arm (%s). NE = not estimable.", t3_comparison$ref_arm),
          t3_comparison$note
        )
      )
    }
  }

  layout_opts <- list(
    contrt_levels = contrt_levels,
    outcome_levels = outcome_levels,
    t4_subrow_levels = t4_subrow_levels,
    t4_trt_outcomes = t4_trt_outcomes,
    t3_comparison = t3_comparison,
    show_hr = show_hr,
    show_pvalue = show_pvalue,
    pval_format = pval_format
  )

  for (section in output_tables) {
    status <- vars$section_status[[section]]
    reason <- if (!is.null(status) && !isTRUE(status$available)) status$reason else NULL

    if (!is.null(reason)) {
      section_notes <- c(
        section_notes,
        sprintf("%s - %s not displayed: %s.", section, aesi_section_titles()[[section]], reason)
      )
      if (isTRUE(warn)) {
        warning(
          sprintf("[build_aesi_tte_table] Section %s skipped: %s.", section, reason),
          call. = FALSE
        )
      }
    }

    lyt <- build_aesi_tte_layout(
      section = section,
      arm_var = prepped$arm_var,
      show_total = show_total,
      subject_var = subject_var,
      vars = vars,
      opts = layout_opts,
      unavailable_reason = reason
    )

    section_df <- if (identical(section, "T3")) prepped$anl_tte else prepped$anl_ae
    built_sections[[section]] <- rtables::build_table(
      lyt = lyt,
      df = section_df,
      alt_counts_df = prepped$alt_counts_df
    )
  }

  final_tbl <- if (length(built_sections) == 1L) {
    built_sections[[1L]]
  } else {
    do.call(rbind, unname(built_sections))
  }

  rtables::main_title(final_tbl) <- paste("Summary of TEAEs:", prepped$cat_label)
  rtables::subtitles(final_tbl) <- "Population: Safety"
  rtables::main_footer(final_tbl) <- c(footnotes, section_notes, vars$notes)
  final_tbl
}


# ==============================================================================
# Layer 4 - reproducible code
# ==============================================================================

#' Render an R character / logical literal (or `NULL`) for generated code
#'
#' @keywords internal
format_chr_literal <- function(x) {
  if (is.null(x) || length(x) == 0L) "NULL" else deparse1(if (is.logical(x)) x[[1L]] else x)
}


#' Format a named argument list as an R function call
#'
#' @keywords internal
format_call_lines <- function(lhs_call, args, raw = character(0)) {
  nms <- names(args)
  vals <- vapply(nms, function(nm) {
    if (nm %in% raw) as.character(args[[nm]]) else format_chr_literal(args[[nm]])
  }, character(1))
  body <- paste0("  ", nms, " = ", vals)
  if (length(body) > 1L) {
    body[-length(body)] <- paste0(body[-length(body)], ",")
  }
  c(paste0(lhs_call, "("), body, ")")
}


# `var_args` is a named list of the configurable ADAE variable arguments
# (`ae_outcome_var`, `ae_treatment_flag_var`, ...) echoed in the generated code.
# `table_args` holds extra `build_aesi_tte_table()` arguments (`show_hr`, `ref_arm`, ...).
#' @keywords internal
build_reproducible_code_text <- function(
    adsl_name,
    ae_name,
    tte_name,
    paramcd,
    arm_var,
    output_tables,
    show_total,
    t4_trt_filter,
    var_args = list(),
    table_args = list()) {
  prep_call <- format_call_lines(
    "prepped <- tm.aesi.tte::prep_aesi_tte_data",
    c(list(adsl = adsl_name, adae = ae_name, adaette = tte_name, paramcd = paramcd), var_args, list(arm_var = arm_var)),
    raw = c("adsl", "adae", "adaette")
  )
  tbl_call <- format_call_lines(
    "tbl <- tm.aesi.tte::build_aesi_tte_table",
    c(
      list(prepped = "prepped", output_tables = output_tables, show_total = isTRUE(show_total)),
      table_args,
      list(t4_subrow_levels = t4_trt_filter)
    ),
    raw = "prepped"
  )
  paste(c("# Reproducible equivalent:", prep_call, "", tbl_call), collapse = "\n")
}


# ==============================================================================
# Layer 5 - UI
# ==============================================================================

#' @keywords internal
ui_t_aesi_tte <- function(id, ...) {
  ns <- shiny::NS(id)
  a <- list(...)

  group_var_choices <- a$group_vars %||% c("Actual Treatment" = "TRT01A")
  section_choices <- a$section_choices %||% .default_section_choices

  shiny::tagList(
    shinyjs::useShinyjs(),
    teal.widgets::standard_layout(
      output = teal.widgets::white_small_well(
        shiny::uiOutput(ns("table_or_message"))
      ),
      encoding = shiny::tags$div(
        shiny::tags$label("Encodings", class = "text-primary"),
        shiny::tags$label("Select Category", class = "text-primary"),
        teal.picks::picks_ui(id = ns("tte_cat"), picks = a$tte_cat),
        shiny::tags$hr(),
        shiny::selectizeInput(
          inputId = ns("group_var"),
          label = "Select Treatment / Group Variable",
          choices = group_var_choices,
          selected = unname(group_var_choices[[1L]]),
          width = "100%"
        ),
        shiny::tags$hr(),
        shiny::checkboxInput(
          inputId = ns("show_total"),
          label = "Show Total Column",
          value = isTRUE(a$show_total)
        ),
        shinyjs::hidden(
          shiny::div(
            id = ns("comparison_panel"),
            style = "padding-left: 10px; border-left: 2px solid #dee2e6; margin-bottom: 10px;",
            shiny::tags$label("Time to first event: comparison", class = "text-primary"),
            shiny::checkboxInput(ns("show_hr"), "Include HR & 95% CI", value = isTRUE(a$show_hr)),
            shiny::checkboxInput(ns("show_pvalue"), "Include Log-Rank P-value", value = isTRUE(a$show_pvalue)),
            shiny::selectInput(
              inputId = ns("ref_arm"),
              label = "Reference Group",
              choices = a$ref_arm %||% character(0),
              selected = a$ref_arm,
              width = "100%"
            )
          )
        ),
        shiny::tags$hr(),
        shiny::checkboxGroupInput(
          inputId = ns("output_tables"),
          label = "Output sections",
          choices = section_choices,
          selected = a$output_tables %||% c("T1", "T2", "T3", "T4", "T5")
        ),
        shinyjs::hidden(
          shiny::div(
            id = ns("t4_filter_panel"),
            style = "margin-left: 12px; padding-left: 10px; border-left: 2px solid #dee2e6;",
            shiny::checkboxGroupInput(
              inputId = ns("t4_trt_filter"),
              label = "Break down recovered outcomes by treatment received",
              choices = a$t4_trt_filter_choices %||% c(
                "With treatment" = "With Treatment",
                "Without treatment" = "Without Treatment"
              ),
              selected = a$t4_trt_filter %||% c("With Treatment", "Without Treatment")
            )
          )
        )
      ),
      forms = shiny::tagList(
        teal.widgets::verbatim_popup_ui(ns("rcode"), button_label = "Show R Code")
      )
    )
  )
}


# ==============================================================================
# Layer 6 - Server
# ==============================================================================

#' @keywords internal
srv_t_aesi_tte <- function(id, data, tte_cat, ...) {
  checkmate::assert_class(data, "reactive")

  # Inherit defaults directly from tm_t_aesi_tte() so defaults have a single source of truth.
  dots <- list(...)
  missing_nms <- setdiff(.server_arg_names, names(dots))
  cfg <- c(
    dots,
    lapply(formals(tm_t_aesi_tte)[missing_nms], eval, envir = environment(tm_t_aesi_tte))
  )

  shiny::moduleServer(id, function(input, output, session) {
    checkmate::assert_class(tte_cat, "picks")

    resolved_cat <- teal.picks::picks_srv(
      id = "tte_cat",
      picks = tte_cat,
      data = data,
      clip_fixed = TRUE
    )

    iv <- shinyvalidate::InputValidator$new()
    iv$add_rule("output_tables", ~ if (length(.) == 0L) "Please select at least one output section.")
    iv$enable()

    selected_paramcd <- function() scalar_chr_or(resolved_cat()$values$selected)
    # Arguments echoed in the generated "Show R Code" snippet (drop NULL for readability).
    var_args <- Filter(Negate(is.null), cfg[.code_var_arg_names])
    prep_cfg_args <- cfg[intersect(names(cfg), names(formals(prep_aesi_tte_data)))]

    prepped_data_r <- shiny::reactive({
      teal::validate_inputs(iv)
      paramcd <- selected_paramcd()
      req_data <- data()

      shiny::validate(
        shiny::need(!is.null(paramcd), "Please select exactly 1 category."),
        shiny::need(cfg$adsl_name %in% names(req_data), sprintf("Dataset '%s' is missing.", cfg$adsl_name)),
        shiny::need(cfg$ae_name %in% names(req_data), sprintf("Dataset '%s' is missing.", cfg$ae_name)),
        shiny::need(cfg$tte_name %in% names(req_data), sprintf("Dataset '%s' is missing.", cfg$tte_name)),
        shiny::need(!is.null(input$group_var) && nzchar(input$group_var), "Select a treatment / group variable.")
      )

      do.call(
        prep_aesi_tte_data,
        c(
          list(
            adsl = req_data[[cfg$adsl_name]],
            adae = req_data[[cfg$ae_name]],
            adaette = req_data[[cfg$tte_name]],
            paramcd = paramcd,
            arm_var = input$group_var
          ),
          prep_cfg_args
        )
      )
    })

    no_data_r <- shiny::reactive({
      prepped <- prepped_data_r()
      nrow(prepped$anl_ae) == 0L && nrow(prepped$anl_tte) == 0L
    })

    # Selected sections whose source variables are missing (message per section).
    skipped_sections_r <- shiny::reactive({
      status <- prepped_data_r()$vars$section_status
      selected <- input$output_tables %||% character(0)
      skipped <- Filter(function(s) !isTRUE(status[[s]]$available), intersect(selected, names(status)))
      vapply(
        skipped,
        function(s) sprintf("%s - %s: %s", s, aesi_section_titles()[[s]], status[[s]]$reason),
        character(1)
      )
    })

    # T4 sub-rows are only offered when the optional detail variable exists in ADAE.
    t4_detail_available_r <- shiny::reactive(!is.null(prepped_data_r()$vars$outcome_detail_var))

    shiny::observe({
      show_panel <- "T4" %in% (input$output_tables %||% character(0)) &&
        isTRUE(tryCatch(t4_detail_available_r(), error = function(e) FALSE))
      shinyjs::toggle(id = "t4_filter_panel", condition = show_panel)
    })

    # Inform the user once per change instead of failing silently or crashing.
    shiny::observeEvent(skipped_sections_r(), {
      msgs <- skipped_sections_r()
      if (length(msgs) > 0L) {
        shiny::showNotification(
          shiny::tagList(
            shiny::tags$strong("Some sections cannot be displayed:"),
            shiny::tags$ul(lapply(unname(msgs), shiny::tags$li))
          ),
          type = "warning",
          duration = 10
        )
      }
    })

    # Arms with participants in the active grouping variable.
    arm_levels_r <- shiny::reactive(present_arm_levels(prepped_data_r()))

    # Offer the comparison controls only when at least two arms exist and T3 is selected.
    shiny::observe({
      arms <- tryCatch(arm_levels_r(), error = function(e) character(0))
      # Keep the current choice if still valid, else the module default, else auto.
      requested <- c(shiny::isolate(input$ref_arm), cfg$ref_arm)
      keep <- intersect(requested[!is.na(requested) & nzchar(requested)], arms)
      selected <- if (length(keep) > 0L) keep[[1L]] else resolve_ref_arm(arms)$ref_arm
      shiny::updateSelectInput(
        session, "ref_arm",
        choices = arms,
        selected = if (length(arms) > 0L) selected else character(0)
      )
      shinyjs::toggle(
        id = "comparison_panel",
        condition = length(arms) >= 2L && "T3" %in% (input$output_tables %||% character(0))
      )
    })

    # Effective comparison settings (UI value, falling back to the module argument).
    show_hr_r <- shiny::reactive(isTRUE(input$show_hr %||% cfg$show_hr))
    show_pvalue_r <- shiny::reactive(isTRUE(input$show_pvalue %||% cfg$show_pvalue))
    ref_arm_r <- shiny::reactive(scalar_chr_or(input$ref_arm, fallback = cfg$ref_arm))

    table_r <- shiny::reactive({
      shiny::validate(shiny::need(!no_data_r(), "No records available for the selected category."))
      output_tables <- input$output_tables %||% character(0)
      shiny::validate(shiny::need(length(output_tables) > 0L, "Please select at least one output section."))

      build_aesi_tte_table(
        prepped = prepped_data_r(),
        output_tables = output_tables,
        show_total = isTRUE(input$show_total),
        subject_var = cfg$subject_var,
        contrt_levels = cfg$contrt_levels,
        outcome_levels = cfg$outcome_levels,
        t4_subrow_levels = if ("T4" %in% output_tables) input$t4_trt_filter else NULL,
        t4_trt_outcomes = cfg$t4_trt_outcomes,
        footnotes = cfg$footnotes,
        show_hr = show_hr_r(),
        show_pvalue = show_pvalue_r(),
        ref_arm = ref_arm_r(),
        pval_format = cfg$pval_format,
        warn = FALSE
      )
    })

    # Comparison arguments echoed in the generated code (only when active).
    comparison_code_args <- function() {
      if (!("T3" %in% (input$output_tables %||% character(0))) ||
          !(show_hr_r() || show_pvalue_r()) ||
          length(arm_levels_r()) < 2L) {
        return(list())
      }
      list(
        show_hr = show_hr_r(),
        show_pvalue = show_pvalue_r(),
        ref_arm = resolve_ref_arm(arm_levels_r(), ref_arm_r())$ref_arm,
        pval_format = cfg$pval_format
      )
    }

    source_code_r <- shiny::reactive({
      paramcd <- selected_paramcd()
      shiny::req(paramcd, input$group_var)
      selected_tables <- input$output_tables %||% character(0)
      build_reproducible_code_text(
        adsl_name = cfg$adsl_name,
        ae_name = cfg$ae_name,
        tte_name = cfg$tte_name,
        paramcd = paramcd,
        arm_var = input$group_var,
        output_tables = selected_tables,
        show_total = isTRUE(input$show_total),
        t4_trt_filter = if ("T4" %in% selected_tables) input$t4_trt_filter else NULL,
        var_args = var_args,
        table_args = comparison_code_args()
      )
    })

    output$table_or_message <- shiny::renderUI({
      if (isTRUE(no_data_r())) {
        return(teal.widgets::white_small_well(
          shiny::div(shiny::tags$strong("No records available for the selected category."))
        ))
      }
      teal.widgets::table_with_settings_ui(session$ns("table_out"))
    })

    teal.widgets::table_with_settings_srv(id = "table_out", table_r = table_r)
    teal.widgets::verbatim_popup_srv(id = "rcode", verbatim_content = source_code_r, title = "TEAE Summary - R Code")

    list(
      table = table_r,
      prepped_data = prepped_data_r,
      no_data = no_data_r,
      skipped_sections = skipped_sections_r,
      source_code = source_code_r
    )
  })
}


# ==============================================================================
# Layer 7 - teal module entry point
# ==============================================================================

#' Category selector for [tm_t_aesi_tte()]
#'
#' Builds a [teal.picks::picks()] object that fixes the time-to-event dataset
#' and restricts the column to `paramcd_var`, while letting the user choose one
#' parameter code. Keeping `datasets()` fixed and `variables()` unfixed allows
#' `teal.picks::picks_srv(..., clip_fixed = TRUE)` to omit the dataset name from
#' the collapsed badge summary while retaining the key variable (`PARAMCD`) and
#' showing the full dataset/variable context in the hover tooltip.
#'
#' @param dataname (`character(1)`) Dataset name in `teal_data`. Must match
#'   `tte_name` passed to [tm_t_aesi_tte()].
#' @param paramcd_var (`character(1)`) Parameter-code column. Must match
#'   `paramcd_var` passed to [tm_t_aesi_tte()].
#' @param choices Parameter codes offered in the picker. A function is applied
#'   to the column by [teal.picks::values()]; the default keeps non-missing
#'   values. A character vector lists the codes explicitly.
#' @param selected (`character(1)` or `NULL`) Initially selected parameter code.
#'   `NULL` selects the first available choice.
#' @return A `picks` object.
#' @examples
#' aesi_category_picks(selected = "AESI01")
#' @export
aesi_category_picks <- function(
    dataname = "ADAETTE",
    paramcd_var = "PARAMCD",
    choices = function(x) !is.na(x),
    selected = NULL) {
  checkmate::assert_string(dataname)
  checkmate::assert_string(paramcd_var)
  value_args <- list(choices = choices, multiple = FALSE)
  if (!is.null(selected)) {
    checkmate::assert_string(selected)
    value_args$selected <- selected
  }
  teal.picks::picks(
    teal.picks::datasets(dataname, dataname, fixed = TRUE),
    teal.picks::variables(paramcd_var, paramcd_var, multiple = FALSE, fixed = FALSE),
    do.call(teal.picks::values, value_args)
  )
}


#' teal Module: Summary of Time-to-Event TEAEs and AESI Events
#'
#' Interactive teal module for summarization of treatment-emergent adverse events
#' (TEAEs) and time-to-first-event (TTE) outcomes by clinically defined
#' categories (AESI flags and preferred-term baskets). Tables are built with
#' [rtables](https://insightsengineering.github.io/rtables/) for exploratory
#' clinical review.
#'
#' @section Configurable ADAE variables and graceful degradation:
#' T2, T4 and T5 rely on ADAE variables that differ between studies. None is
#' hardcoded; each is selected through an argument, with a documented fallback
#' order (the first variable present in ADAE wins):
#'
#' | Section | Argument | Default | Fallback |
#' | :--- | :--- | :--- | :--- |
#' | T2 | `ae_duration_var` | `"AEDUR_MON"` (months) | `ae_duration_fallback_var = "ADURN"` (days, divided by `ae_duration_divisor`) |
#' | T4 | `ae_outcome_var` | `"AEOUT"` | `ae_outcome_fallback_vars = NULL` |
#' | T4 sub-rows | `ae_outcome_detail_var` | `NULL` (off) | none |
#' | T5 | `ae_treatment_flag_var` | `"AECONTRT"` | `ae_treatment_flag_fallback_vars = NULL` |
#'
#' If none of the candidate variables exists in ADAE, the module does **not**
#' fail: the section is rendered as a single "Not available" row, the reason is
#' added to the table footer, and a warning notification is shown in the app. A
#' configured `ae_outcome_detail_var` that is absent is ignored and noted in
#' the footer.
#'
#' Outcome values may be raw CDISC terms (e.g. `"NOT RECOVERED/NOT RESOLVED"`)
#' or display labels (e.g. `"Not recovered"`); treatment flags may be `Y`/`N` or
#' `Yes`/`No`. Matching is case-insensitive.
#'
#' AESI categories are defined entirely by `event_categories` (see
#' [default_aesi_event_categories()]): flag column names, `PARAMCD` values and
#' labels are caller-defined data, not code.
#'
#' @param label (`character(1)`) Module label shown in the teal UI.
#' @param cat (`picks`) Category selector from [teal.picks::picks()], usually
#'   built with [aesi_category_picks()]. The dataset is fixed (omitted from the
#'   collapsed badge summary via `picks_srv(..., clip_fixed = TRUE)`),
#'   `variables()` keeps the `PARAMCD` variable visible, and `values()` chooses
#'   one parameter code. The dataset name must match `tte_name` and the variable
#'   must match `paramcd_var`.
#' @param adsl_name (`character(1)`) Name of the ADSL dataset in `teal_data`.
#' @param ae_name (`character(1)`) Name of the ADAE dataset in `teal_data`.
#' @param tte_name (`character(1)`) Name of the ADAETTE dataset in `teal_data`.
#' @param group_vars Named `character` vector of ADSL grouping variables
#'   (display label = variable name).
#' @param show_total (`logical(1)`) Whether to show a Total column by default.
#' @param output_tables (`character`) Initial T1–T5 sections to display.
#' @param subject_var (`character(1)`) Subject identifier variable.
#' @param paramcd_var (`character(1)`) PARAMCD variable in the TTE dataset.
#' @param param_var (`character(1)`) PARAM variable in the TTE dataset.
#' @param cnsr_var (`character(1)`) Censor variable in the TTE dataset.
#' @param aedecod_var (`character(1)`) Preferred-term variable in ADAE / ADAETTE.
#' @param ae_duration_var (`character(1)`) Preferred ADAE event-duration variable
#'   in months, used by T2. Default `"AEDUR_MON"`.
#' @param ae_duration_fallback_var (`character(1)` or `NULL`) Day-based ADAE
#'   duration variable (default `"ADURN"`) used when `ae_duration_var` is absent;
#'   its values are divided by `ae_duration_divisor`. If neither variable exists,
#'   T2 is shown as "Not available".
#' @param ae_duration_divisor (`numeric(1)`) Divisor used when converting day
#'   durations to months.
#' @param aval_var (`character(1)`) Analysis value variable for TTE summaries.
#' @param ae_outcome_var (`character(1)`) ADAE outcome variable for T4. Defaults to
#'   the CDISC variable `"AEOUT"`. Raw CDISC terms (e.g.
#'   `"NOT RECOVERED/NOT RESOLVED"`) and display labels (e.g. `"Not recovered"`)
#'   are both recognized, case-insensitively.
#' @param ae_outcome_fallback_vars (`character` or `NULL`) Optional variables
#'   tried, in order, when `ae_outcome_var` is not present in ADAE. Defaults to
#'   `NULL`. If none is present, T4 is shown as "Not available" (no error).
#' @param ae_outcome_detail_var (`character(1)` or `NULL`) Optional ADAE variable
#'   (e.g. `"AE_OUTCOME_DETAIL"`) that splits the outcomes listed in `t4_trt_outcomes` into
#'   sub-rows whose values are given by `t4_trt_filter`. `NULL` (default) disables
#'   the sub-rows; a variable that is not found in ADAE is ignored with a footnote.
#' @param ae_treatment_flag_var (`character(1)`) ADAE flag for T5 (events that
#'   received treatment). Defaults to the CDISC variable `"AECONTRT"`. `Y`/`N`
#'   and `Yes`/`No` values are both accepted.
#' @param ae_treatment_flag_fallback_vars (`character` or `NULL`) Optional
#'   variables tried, in order, when `ae_treatment_flag_var` is not present in
#'   ADAE. Defaults to `NULL`. If none is present, T5 is shown as "Not available".
#' @param contrt_levels (`character`) Display levels for T5.
#' @param t4_trt_filter (`character` or `NULL`) Default T4 sub-row levels (values of
#'   `ae_outcome_detail_var`).
#' @param t4_trt_filter_choices (`character`) Choices shown for T4 sub-rows.
#' @param outcome_levels (`character`) Outcome levels for T4.
#' @param t4_trt_outcomes (`character`) Outcomes that may show sub-rows.
#' @param population_var (`character(1)` or `NULL`) ADSL population flag.
#' @param population_value (`character(1)`) Population flag value to keep.
#' @param ae_population_var (`character(1)` or `NULL`) ADAE population flag.
#' @param ae_treatment_emergent_var (`character(1)` or `NULL`) TEAE flag variable.
#' @param ae_treatment_emergent_value (`character(1)`) TEAE flag value to keep.
#' @param show_hr (`logical(1)`) Initially show the hazard ratio with 95% CI in T3.
#'   Computed with a Cox proportional hazards model
#'   (`survival::coxph(..., ties = "efron")`); the CI is the Wald interval
#'   `exp(coef +/- 1.96 * se)`. Not estimable results (no event in the reference
#'   or comparison arm, non-convergence) are shown as `NE`. Needs at least two arms.
#' @param show_pvalue (`logical(1)`) Initially show the log-rank p-value
#'   (`survival::survdiff()`) in T3. Not estimable results are shown as `NE`.
#' @param ref_arm (`character(1)` or `NULL`) Reference arm for the comparison.
#'   `NULL` (default) picks an arm named like a control (`Placebo`, `Control`,
#'   `Vehicle`) and otherwise the first arm level; users can change it in the UI.
#'   Every other arm is compared pairwise with the reference arm.
#' @param pval_format (`character(1)`) `sprintf()` pattern for the p-value, e.g.
#'   `"%.4f"`. Values that would display as zero are shown as `<0.0001`.
#' @param event_categories Data frame of category definitions; see
#'   [default_aesi_event_categories()].
#' @param section_choices Named `character` vector of UI section choices.
#' @param param_to_aedecod_fn (`function`) Mapper from PARAM to AEDECOD.
#' @param footnotes (`character` or `NULL`) Optional table footer notes.
#'   Defaults to none; analysis definitions are documented in the package README.
#'
#' @return A `teal` module object.
#'
#' @examples
#' if (interactive()) {
#'   data <- make_synthetic_aesi_data()
#'   app_data <- teal.data::cdisc_data(
#'     ADSL = data$ADSL,
#'     ADAE = data$ADAE,
#'     ADAETTE = data$ADAETTE
#'   )
#'   app <- teal::init(
#'     data = app_data,
#'     modules = teal::modules(
#'       tm_t_aesi_tte(
#'         label = "Time-to-Event AESI Analysis",
#'         cat = aesi_category_picks(selected = "AESI01")
#'       )
#'     )
#'   )
#'   shiny::shinyApp(app$ui, app$server)
#' }
#'
#' # Module for ADAE data that uses custom derived variables
#' mod <- tm_t_aesi_tte(
#'   label = "AESI (custom variables)",
#'   cat = aesi_category_picks(selected = "AESI01"),
#'   ae_outcome_var = "AE_OUTCOME",
#'   ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
#'   ae_treatment_flag_var = "AE_TRT_FL",
#'   ae_duration_var = "AEDUR_MON"
#' )
#' @export
tm_t_aesi_tte <- function(
    label,
    cat,
    adsl_name = "ADSL",
    ae_name = "ADAE",
    tte_name = "ADAETTE",
    group_vars = c("Actual Treatment" = "TRT01A"),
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
    footnotes = character(0)) {
  checkmate::assert_class(cat, "picks")
  if (!all(c("datasets", "variables", "values") %in% names(cat))) {
    stop("[tm_t_aesi_tte] `cat` must contain datasets(), variables(), and values() from teal.picks.", call. = FALSE)
  }
  check_cat_match <- function(selected, expected, kind, arg_name) {
    if (is.character(selected) && length(selected) == 1L && !identical(selected, expected)) {
      stop(
        sprintf("[tm_t_aesi_tte] `cat` selects %s '%s', but `%s` is '%s'.", kind, selected, arg_name, expected),
        call. = FALSE
      )
    }
  }
  check_cat_match(cat$datasets$selected, tte_name, "dataset", "tte_name")
  check_cat_match(cat$variables$selected, paramcd_var, "variable", "paramcd_var")

  assert_strings(
    environment(),
    required = c(
      "label", "adsl_name", "ae_name", "tte_name", "subject_var", "paramcd_var",
      "param_var", "cnsr_var", "aedecod_var", "ae_duration_var", "aval_var",
      "ae_outcome_var", "ae_treatment_flag_var"
    ),
    optional = c(
      "ae_duration_fallback_var", "ae_outcome_detail_var", "population_var",
      "ae_population_var", "ae_treatment_emergent_var", "ref_arm"
    )
  )
  checkmate::assert_character(group_vars, min.len = 1L, names = "named")
  checkmate::assert_flag(show_total)
  checkmate::assert_character(output_tables, min.len = 1L)
  checkmate::assert_number(ae_duration_divisor, lower = 0, finite = TRUE)
  checkmate::assert_character(ae_outcome_fallback_vars, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_character(ae_treatment_flag_fallback_vars, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_character(contrt_levels, min.len = 1L)
  checkmate::assert_character(t4_trt_filter, null.ok = TRUE)
  checkmate::assert_character(t4_trt_filter_choices, null.ok = TRUE)
  checkmate::assert_character(outcome_levels, min.len = 1L)
  checkmate::assert_character(t4_trt_outcomes, null.ok = TRUE)
  checkmate::assert_flag(show_hr)
  checkmate::assert_flag(show_pvalue)
  checkmate::assert_string(pval_format, pattern = "%[0-9]*\\.?[0-9]*f")
  checkmate::assert_character(section_choices, min.len = 1L, names = "named")
  checkmate::assert_function(param_to_aedecod_fn)
  checkmate::assert_character(footnotes, null.ok = TRUE)

  event_categories <- normalize_event_categories(event_categories)

  valid_tables <- unname(section_choices)
  bad_tables <- setdiff(output_tables, valid_tables)
  if (length(bad_tables) > 0L) {
    warning(
      sprintf("[tm_t_aesi_tte] Unknown table(s) in `output_tables` will be ignored: %s.", paste(bad_tables, collapse = ", ")),
      call. = FALSE
    )
  }

  output_tables <- intersect(output_tables, valid_tables)
  if (length(output_tables) == 0L) {
    stop("[tm_t_aesi_tte] `output_tables` contains no valid table identifiers.", call. = FALSE)
  }

  teal::module(
    label = label,
    server = srv_t_aesi_tte,
    ui = ui_t_aesi_tte,
    ui_args = c(list(tte_cat = cat), mget(.ui_arg_names)),
    server_args = c(list(tte_cat = cat), mget(.server_arg_names)),
    datanames = c(adsl_name, ae_name, tte_name)
  )
}
