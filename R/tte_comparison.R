# ==============================================================================
# tte_comparison.R
#
# Comparative statistics for section T3 (time to first event):
#   - Hazard ratio (HR) and Wald 95% CI from a Cox proportional hazards model
#   - Log-rank test p-value
# Every active arm is compared pairwise against one reference arm. All helpers
# are defensive: situations in which a statistic cannot be estimated return
# `NA` (displayed as "NE") instead of raising an error.
# ==============================================================================

.TTE_NE <- "NE"


#' Choose the reference arm
#'
#' Priority: explicit `ref_arm` (if it is one of `arm_levels`), then an arm
#' named like a control ("Placebo", "Control", "Vehicle", case-insensitive),
#' then the first level.
#'
#' @param arm_levels Character vector of arm levels that contain participants.
#' @param ref_arm `character(1)` requested reference arm or `NULL`.
#' @return A list with `ref_arm` (`character(1)` or `NA` when `arm_levels` is
#'   empty) and `note` (`character(1)` or `NULL`; set when the request was not
#'   honoured).
#' @keywords internal
resolve_ref_arm <- function(arm_levels, ref_arm = NULL) {
  checkmate::assert_character(arm_levels, any.missing = FALSE)
  checkmate::assert_string(ref_arm, null.ok = TRUE)

  if (length(arm_levels) == 0L) {
    return(list(ref_arm = NA_character_, note = NULL))
  }

  note <- NULL
  if (!is.null(ref_arm)) {
    hit <- arm_levels[eq_chr(arm_levels, ref_arm)]
    if (length(hit) > 0L) {
      return(list(ref_arm = hit[[1L]], note = NULL))
    }
    note <- sprintf(
      "Reference arm '%s' not found among the analysed arms; using default reference.",
      ref_arm
    )
  }

  control_like <- arm_levels[grepl("^(placebo|control|vehicle)", arm_levels, ignore.case = TRUE)]
  default_ref <- if (length(control_like) > 0L) control_like[[1L]] else arm_levels[[1L]]
  list(ref_arm = default_ref, note = note)
}


#' Arm levels that contain at least one analysed participant
#'
#' @param prepped Output of [prep_aesi_tte_data()].
#' @return `character` vector (possibly empty), in factor-level order.
#' @keywords internal
present_arm_levels <- function(prepped) {
  intersect(prepped$arm_levels, as.character(prepped$alt_counts_df[[prepped$arm_var]]))
}


#' Prepare time-to-event records for the arm comparison
#'
#' Maps CDISC censoring to an event indicator (`event = CNSR == 0`), drops
#' records with a missing time or arm, removes arms without participants and
#' sets `ref_arm` as the baseline level with [stats::relevel()].
#'
#' @param tte Data frame with the selected PARAMCD (events and censored records).
#' @param arm_var,aval_var,cnsr_var Variable names in `tte`.
#' @param ref_arm `character(1)` reference arm (must be present in `tte`).
#' @return A data frame with columns `time`, `event` (logical) and `arm`
#'   (factor, reference level first).
#' @keywords internal
prepare_tte_comparison_data <- function(tte, arm_var, ref_arm, aval_var = "AVAL", cnsr_var = "CNSR") {
  checkmate::assert_data_frame(tte)
  checkmate::assert_string(arm_var)
  checkmate::assert_string(ref_arm)
  assert_required_cols(tte, c(arm_var, aval_var, cnsr_var), "tte")

  d <- data.frame(
    time = as.numeric(tte[[aval_var]]),
    event = !is.na(tte[[cnsr_var]]) & tte[[cnsr_var]] == 0,
    arm = as.character(tte[[arm_var]]),
    stringsAsFactors = FALSE
  )
  d <- d[!is.na(d$time) & !is.na(d$arm), , drop = FALSE]

  # Drop empty arms and make the reference arm the baseline factor level.
  d$arm <- factor(d$arm)
  if (ref_arm %in% levels(d$arm)) {
    d$arm <- stats::relevel(d$arm, ref = ref_arm)
  }
  d
}


#' Run a two-arm survival model with shared degenerate-input and warning guards
#'
#' @keywords internal
safe_surv_eval <- function(d, fallback, fn) {
  d$arm <- droplevels(d$arm)
  if (nlevels(d$arm) < 2L || sum(d$event) < 1L) {
    return(fallback)
  }
  # Convergence warnings (e.g. infinite coefficient) are treated as not estimable.
  tryCatch(fn(d), warning = function(w) fallback, error = function(e) fallback)
}


#' Cox proportional hazards HR with Wald 95% CI for two arms
#'
#' @param d Output of [prepare_tte_comparison_data()] restricted to the reference
#'   arm and one active arm (reference arm is the first factor level).
#' @return A list with `hr`, `lcl`, `ucl` (numeric, `NA` when not estimable).
#' @keywords internal
estimate_cox_hr <- function(d) {
  na_res <- list(hr = NA_real_, lcl = NA_real_, ucl = NA_real_)
  safe_surv_eval(d, na_res, function(d) {
    if (any(tapply(d$event, d$arm, sum) < 1L)) {
      return(na_res)
    }
    fit <- survival::coxph(survival::Surv(time, event) ~ arm, data = d, ties = "efron")
    est <- unname(stats::coef(fit)[[1L]])
    se <- unname(sqrt(diag(stats::vcov(fit)))[[1L]])
    if (!is.finite(est) || !is.finite(se) || se <= 0) {
      return(na_res)
    }
    ci <- exp(est + c(0, -1.96, 1.96) * se)
    list(hr = ci[[1L]], lcl = ci[[2L]], ucl = ci[[3L]])
  })
}


#' Log-rank test p-value for two arms
#'
#' @inheritParams estimate_cox_hr
#' @return `numeric(1)` p-value, or `NA_real_` when not estimable.
#' @keywords internal
estimate_logrank_p <- function(d) {
  safe_surv_eval(d, NA_real_, function(d) {
    fit <- survival::survdiff(survival::Surv(time, event) ~ arm, data = d)
    df <- sum(fit$n > 0L) - 1L
    if (!is.finite(fit$chisq) || df <= 0L) NA_real_ else 1 - stats::pchisq(fit$chisq, df = df)
  })
}


#' Compare every active arm with the reference arm
#'
#' @param tte Data frame with the selected PARAMCD (events and censored records).
#' @param arm_var,aval_var,cnsr_var Variable names in `tte`.
#' @param arm_levels Character vector of arms with participants (defines the
#'   comparison set and order).
#' @param ref_arm `character(1)` or `NULL`; see [resolve_ref_arm()].
#' @return A list with `ref_arm`, `note` and `results`, a data frame with one row
#'   per active arm: `arm`, `hr`, `lcl`, `ucl`, `pvalue`, `n`, `events`.
#'   `results` has zero rows when fewer than two arms are available.
#' @keywords internal
compute_tte_comparison <- function(tte, arm_var, arm_levels, ref_arm = NULL, aval_var = "AVAL", cnsr_var = "CNSR") {
  checkmate::assert_data_frame(tte)
  ref <- resolve_ref_arm(arm_levels, ref_arm)

  empty <- data.frame(
    arm = character(0), hr = numeric(0), lcl = numeric(0), ucl = numeric(0),
    pvalue = numeric(0), n = integer(0), events = integer(0),
    stringsAsFactors = FALSE
  )
  out <- list(ref_arm = ref$ref_arm, note = ref$note, results = empty)

  if (length(arm_levels) < 2L || !all(c(arm_var, aval_var, cnsr_var) %in% names(tte))) {
    return(out)
  }

  d_all <- prepare_tte_comparison_data(tte, arm_var, ref$ref_arm, aval_var, cnsr_var)
  rows <- lapply(setdiff(arm_levels, ref$ref_arm), function(arm) {
    d <- d_all[d_all$arm %in% c(ref$ref_arm, arm), , drop = FALSE]
    d$arm <- factor(as.character(d$arm), levels = c(ref$ref_arm, arm))
    cox <- estimate_cox_hr(d)
    data.frame(
      arm = arm, hr = cox$hr, lcl = cox$lcl, ucl = cox$ucl,
      pvalue = estimate_logrank_p(d),
      n = sum(d$arm == arm), events = sum(d$event & d$arm == arm),
      stringsAsFactors = FALSE
    )
  })
  out$results <- do.call(rbind, rows)
  out
}


#' Format a p-value with a `sprintf()` pattern
#'
#' Values that would be displayed as zero are shown as `<` the smallest
#' representable value (e.g. `"<0.0001"` for `"%.4f"`).
#'
#' @param p `numeric(1)` p-value; `NA` returns the not-estimable label.
#' @param pval_format `character(1)` `sprintf()` pattern containing one `%f`.
#' @return `character(1)`.
#' @keywords internal
format_pvalue <- function(p, pval_format = "%.4f") {
  checkmate::assert_string(pval_format, pattern = "%[0-9]*\\.?[0-9]*f")
  if (length(p) != 1L || is.na(p)) {
    return(.TTE_NE)
  }
  txt <- sprintf(pval_format, p)
  digits <- regmatches(pval_format, regexec("%[0-9]*\\.([0-9]+)f", pval_format))[[1L]]
  # Exact 0 displays as zero under the pattern (for example "0.0000") and is
  # shown as below the smallest displayed unit, the same as a tiny positive p.
  if (length(digits) == 2L && p >= 0 && as.numeric(txt) == 0) {
    return(paste0("<", sprintf(pval_format, 10^-as.integer(digits[[2L]]))))
  }
  txt
}


#' Format an HR with its 95% CI as `HR (lower, upper)`
#'
#' @param hr,lcl,ucl `numeric(1)`; any `NA` returns the not-estimable label.
#' @return `character(1)`.
#' @keywords internal
format_hr_ci <- function(hr, lcl, ucl) {
  if (anyNA(c(hr, lcl, ucl))) {
    return(.TTE_NE)
  }
  sprintf("%.2f (%.2f, %.2f)", hr, lcl, ucl)
}
