# T3 comparison statistics: Cox hazard ratio and log-rank p-value.

# Independent reference implementation (direct survival calls) used to
# cross-check the package helpers.
reference_stats <- function(tte, arm_var, ref, arm) {
  d <- tte[tte[[arm_var]] %in% c(ref, arm), , drop = FALSE]
  d$arm <- factor(as.character(d[[arm_var]]), levels = c(ref, arm))
  d$ev <- d$CNSR == 0
  cox <- survival::coxph(survival::Surv(AVAL, ev) ~ arm, data = d, ties = "efron")
  lr <- survival::survdiff(survival::Surv(AVAL, ev) ~ arm, data = d)
  est <- unname(stats::coef(cox)[[1L]])
  se <- unname(sqrt(diag(stats::vcov(cox)))[[1L]])
  list(
    hr = exp(est),
    lcl = exp(est - 1.96 * se),
    ucl = exp(est + 1.96 * se),
    p = 1 - stats::pchisq(lr$chisq, df = 1)
  )
}

# Three-arm dataset with plenty of events (random but seeded; fully synthetic).
three_arm_tte <- function(seed = 7L) {
  set.seed(seed)
  n <- 30L
  data.frame(
    USUBJID = sprintf("SUBJ-%03d", seq_len(3L * n)),
    TRT01A = rep(c("Placebo", "Drug A", "Drug B"), each = n),
    AVAL = c(stats::rexp(n, 0.10), stats::rexp(n, 0.20), stats::rexp(n, 0.05)),
    CNSR = stats::rbinom(3L * n, 1L, 0.3),
    stringsAsFactors = FALSE
  )
}

cell_text <- function(lines, label) {
  line <- lines[grepl(label, lines, fixed = TRUE)]
  expect_length(line, 1L)
  line
}

# --- Helpers ------------------------------------------------------------------

test_that("resolve_ref_arm() honours the request, then control-like names, then the first level", {
  expect_equal(tm.aesi.tte:::resolve_ref_arm(c("Drug A", "Placebo"), "Drug A")$ref_arm, "Drug A")
  expect_equal(tm.aesi.tte:::resolve_ref_arm(c("Drug A", "Placebo"), "placebo")$ref_arm, "Placebo")
  expect_equal(tm.aesi.tte:::resolve_ref_arm(c("Drug A", "Placebo"))$ref_arm, "Placebo")
  expect_equal(tm.aesi.tte:::resolve_ref_arm(c("Dose A", "Dose B"))$ref_arm, "Dose A")

  unknown <- tm.aesi.tte:::resolve_ref_arm(c("Dose A", "Dose B"), "Nope")
  expect_equal(unknown$ref_arm, "Dose A")
  expect_match(unknown$note, "Nope")

  expect_true(is.na(tm.aesi.tte:::resolve_ref_arm(character(0))$ref_arm))
  expect_error(tm.aesi.tte:::resolve_ref_arm("A", ref_arm = 1), "Assertion")
})

test_that("format_pvalue() applies the pattern, handles tiny values and NA", {
  expect_equal(tm.aesi.tte:::format_pvalue(0.04567), "0.0457")
  expect_equal(tm.aesi.tte:::format_pvalue(0.04567, "%.2f"), "0.05")
  expect_equal(tm.aesi.tte:::format_pvalue(0), "<0.0001")
  expect_equal(tm.aesi.tte:::format_pvalue(0.0000001), "<0.0001")
  expect_equal(tm.aesi.tte:::format_pvalue(0.0000001, "%.3f"), "<0.001")
  expect_equal(tm.aesi.tte:::format_pvalue(NA_real_), "NE")
  expect_error(tm.aesi.tte:::format_pvalue(0.1, "no-format"), "Assertion")
})

test_that("format_hr_ci() formats HR (lower, upper) and returns NE for missing values", {
  expect_equal(tm.aesi.tte:::format_hr_ci(0.5, 0.25, 1), "0.50 (0.25, 1.00)")
  expect_equal(tm.aesi.tte:::format_hr_ci(NA_real_, NA_real_, NA_real_), "NE")
  expect_equal(tm.aesi.tte:::format_hr_ci(1, NA_real_, 2), "NE")
})

# --- Statistics ---------------------------------------------------------------

test_that("HR, 95% CI and log-rank p-value match direct survival calls (three arms)", {
  tte <- three_arm_tte()
  res <- tm.aesi.tte:::compute_tte_comparison(
    tte,
    arm_var = "TRT01A",
    arm_levels = c("Placebo", "Drug A", "Drug B")
  )

  expect_equal(res$ref_arm, "Placebo")
  expect_equal(res$results$arm, c("Drug A", "Drug B"))

  for (arm in res$results$arm) {
    expected <- reference_stats(tte, "TRT01A", "Placebo", arm)
    got <- res$results[res$results$arm == arm, ]
    expect_equal(got$hr, expected$hr, info = arm)
    expect_equal(got$lcl, expected$lcl, info = arm)
    expect_equal(got$ucl, expected$ucl, info = arm)
    expect_equal(got$pvalue, expected$p, info = arm)
  }
  expect_true(all(res$results$lcl < res$results$hr & res$results$hr < res$results$ucl))
})

test_that("an explicit reference arm re-baselines the model (HR becomes the reciprocal)", {
  tte <- three_arm_tte()
  arms <- c("Placebo", "Drug A", "Drug B")

  vs_placebo <- tm.aesi.tte:::compute_tte_comparison(tte, "TRT01A", arms, ref_arm = "Placebo")
  vs_drug_a <- tm.aesi.tte:::compute_tte_comparison(tte, "TRT01A", arms, ref_arm = "Drug A")

  expect_equal(vs_drug_a$ref_arm, "Drug A")
  expect_setequal(vs_drug_a$results$arm, c("Placebo", "Drug B"))

  placebo_row <- vs_drug_a$results[vs_drug_a$results$arm == "Placebo", ]
  drug_a_row <- vs_placebo$results[vs_placebo$results$arm == "Drug A", ]
  expect_equal(placebo_row$hr, 1 / drug_a_row$hr)
  expect_equal(placebo_row$lcl, 1 / drug_a_row$ucl)
  expect_equal(placebo_row$ucl, 1 / drug_a_row$lcl)
  # The log-rank test is symmetric in the two arms.
  expect_equal(placebo_row$pvalue, drug_a_row$pvalue)
})

test_that("prepare_tte_comparison_data() maps CNSR to events, relevels and drops empty arms", {
  tte <- three_arm_tte()
  tte$TRT01A <- factor(tte$TRT01A, levels = c("Drug B", "Drug A", "Placebo", "Unused"))
  tte$AVAL[[1L]] <- NA_real_

  d <- tm.aesi.tte:::prepare_tte_comparison_data(tte, "TRT01A", "Placebo")

  expect_equal(levels(d$arm)[[1L]], "Placebo")
  expect_false("Unused" %in% levels(d$arm))
  expect_equal(nrow(d), nrow(tte) - 1L)
  expect_equal(d$event, tte$CNSR[-1L] == 0)
})

# --- Edge cases: never crash, return NE ---------------------------------------

test_that("an arm without events gives NE for the HR but still a log-rank p-value", {
  tte <- three_arm_tte()
  tte$CNSR[tte$TRT01A == "Drug A"] <- 1L # No event in Drug A.

  res <- tm.aesi.tte:::compute_tte_comparison(tte, "TRT01A", c("Placebo", "Drug A", "Drug B"))$results

  drug_a <- res[res$arm == "Drug A", ]
  expect_true(is.na(drug_a$hr) && is.na(drug_a$lcl) && is.na(drug_a$ucl))
  expect_equal(tm.aesi.tte:::format_hr_ci(drug_a$hr, drug_a$lcl, drug_a$ucl), "NE")
  expect_false(is.na(drug_a$pvalue))
  # The other comparison is unaffected.
  expect_false(is.na(res$hr[res$arm == "Drug B"]))
})

test_that("zero events in the reference arm give NE without an error", {
  tte <- three_arm_tte()
  tte$CNSR[tte$TRT01A == "Placebo"] <- 1L

  res <- expect_no_error(
    tm.aesi.tte:::compute_tte_comparison(tte, "TRT01A", c("Placebo", "Drug A", "Drug B"))
  )
  expect_true(all(is.na(res$results$hr)))
})

test_that("no events at all give NE for both HR and p-value", {
  tte <- three_arm_tte()
  tte$CNSR <- 1L

  res <- expect_no_error(
    tm.aesi.tte:::compute_tte_comparison(tte, "TRT01A", c("Placebo", "Drug A", "Drug B"))
  )
  expect_true(all(is.na(res$results$hr)))
  expect_true(all(is.na(res$results$pvalue)))
})

test_that("a single arm, empty data and missing columns return an empty result", {
  tte <- three_arm_tte()

  one_arm <- tm.aesi.tte:::compute_tte_comparison(tte[tte$TRT01A == "Placebo", ], "TRT01A", "Placebo")
  expect_equal(nrow(one_arm$results), 0L)

  empty <- expect_no_error(
    tm.aesi.tte:::compute_tte_comparison(tte[0, ], "TRT01A", c("Placebo", "Drug A"))
  )
  expect_true(all(is.na(empty$results$hr)))

  no_cols <- expect_no_error(
    tm.aesi.tte:::compute_tte_comparison(tte[, c("USUBJID", "TRT01A")], "TRT01A", c("Placebo", "Drug A"))
  )
  expect_equal(nrow(no_cols$results), 0L)
})

test_that("estimate_cox_hr() / estimate_logrank_p() never throw on degenerate input", {
  d <- data.frame(time = c(1, 2, 3, 4), event = c(TRUE, TRUE, FALSE, FALSE), arm = factor(c("a", "a", "b", "b")))

  # Separation: all events in one arm.
  expect_no_error(cox <- tm.aesi.tte:::estimate_cox_hr(d))
  expect_true(is.na(cox$hr))
  # Single level and zero rows.
  expect_true(is.na(tm.aesi.tte:::estimate_cox_hr(d[d$arm == "a", ])$hr))
  expect_true(is.na(tm.aesi.tte:::estimate_logrank_p(d[d$arm == "a", ])))
  expect_true(is.na(tm.aesi.tte:::estimate_cox_hr(d[0, ])$hr))
  expect_true(is.na(tm.aesi.tte:::estimate_logrank_p(d[0, ])))
})

# --- Synthetic data -----------------------------------------------------------

test_that("synthetic data has two arms with events and censored records in ADAETTE", {
  data <- synthetic_aesi_fixture()
  arm_of <- stats::setNames(data$ADSL$TRT01A, data$ADSL$USUBJID)
  tte <- data$ADAETTE
  tte$TRT01A <- arm_of[tte$USUBJID]

  expect_equal(length(unique(data$ADSL$TRT01A)), 2L)
  # AESI05: events and censored records in both arms.
  aesi05 <- tte[tte$PARAMCD == "AESI05", ]
  counts <- table(aesi05$TRT01A, aesi05$CNSR)
  expect_true(all(counts > 0L))
  # AESI01: one arm has no events (zero-event edge case).
  aesi01 <- tte[tte$PARAMCD == "AESI01", ]
  events_by_arm <- tapply(aesi01$CNSR == 0, aesi01$TRT01A, sum)
  expect_true(any(events_by_arm == 0L) && any(events_by_arm > 0L))
})

# --- Table integration --------------------------------------------------------

test_that("T3 shows HR and log-rank rows under the active arm and 'Reference' under the reference arm", {
  data <- synthetic_aesi_fixture()
  prepped <- prep_fixture(data, "AESI05")
  expected <- reference_stats(prepped$tte_all, "TRT01A", "Dose A", "Dose B")

  tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped,
    output_tables = c("T1", "T3"),
    show_hr = TRUE,
    show_pvalue = TRUE
  ))
  lines <- table_lines(tbl)

  hr_line <- cell_text(lines, "Hazard Ratio (95% CI) vs Dose A")
  expect_match(hr_line, "Reference", fixed = TRUE)
  expect_match(
    hr_line,
    sprintf("%.2f (%.2f, %.2f)", expected$hr, expected$lcl, expected$ucl),
    fixed = TRUE
  )

  p_line <- cell_text(lines, "p-value (Log-Rank)")
  expect_match(p_line, sprintf("%.4f", expected$p), fixed = TRUE)

  # The comparison rows come after the usual summary rows.
  expect_lt(which(grepl("Min, Max", lines)), which(grepl("Hazard Ratio", lines)))
  footer <- paste(rtables::main_footer(tbl), collapse = "\n")
  expect_match(footer, "Cox proportional hazards", fixed = TRUE)
  expect_match(footer, "reference arm (Dose A)", fixed = TRUE)
})

test_that("the reference arm can be set explicitly", {
  data <- synthetic_aesi_fixture()
  prepped <- prep_fixture(data, "AESI05")
  expected <- reference_stats(prepped$tte_all, "TRT01A", "Dose B", "Dose A")

  tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped,
    output_tables = "T3",
    show_hr = TRUE,
    show_pvalue = FALSE,
    ref_arm = "Dose B"
  ))
  lines <- table_lines(tbl)

  hr_line <- cell_text(lines, "Hazard Ratio (95% CI) vs Dose B")
  expect_match(hr_line, sprintf("%.2f (%.2f, %.2f)", expected$hr, expected$lcl, expected$ucl), fixed = TRUE)
  expect_false(any(grepl("p-value", lines)))
})

test_that("only the requested rows are added", {
  prepped <- prep_fixture(synthetic_aesi_fixture(), "AESI05")

  only_p <- table_lines(suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, "T3", show_pvalue = TRUE
  )))
  expect_true(any(grepl("p-value (Log-Rank)", only_p, fixed = TRUE)))
  expect_false(any(grepl("Hazard Ratio", only_p)))
})

test_that("p-value format and unknown reference arm are handled", {
  prepped <- prep_fixture(synthetic_aesi_fixture(), "AESI05")

  tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, "T3", show_pvalue = TRUE, ref_arm = "Nope", pval_format = "%.2f"
  ))
  lines <- table_lines(tbl)

  expect_match(cell_text(lines, "p-value (Log-Rank)"), "0\\.95")
  footer <- paste(rtables::main_footer(tbl), collapse = "\n")
  expect_match(footer, "Reference arm 'Nope' not found", fixed = TRUE)
  expect_error(
    tm.aesi.tte:::build_aesi_tte_table(prepped, "T3", pval_format = "bad"),
    "Assertion"
  )
})

test_that("a zero-event arm shows NE in the table without error", {
  prepped <- prep_fixture(synthetic_aesi_fixture(), "AESI01")

  tbl <- expect_no_error(suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, "T3", show_hr = TRUE, show_pvalue = TRUE
  )))
  lines <- table_lines(tbl)

  expect_match(cell_text(lines, "Hazard Ratio (95% CI) vs Dose A"), "NE", fixed = TRUE)
})

test_that("with a single arm the comparison rows are omitted and a note is added", {
  data <- synthetic_aesi_fixture()
  data$ADSL <- data$ADSL[data$ADSL$TRT01A == "Dose A", ]
  prepped <- prep_fixture(data, "AESI05")

  tbl <- expect_no_error(suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, c("T1", "T3"), show_hr = TRUE, show_pvalue = TRUE
  )))
  lines <- table_lines(tbl)

  # Table body has no comparison rows (the footer explains why).
  expect_false(any(grepl("^\\s+(Hazard Ratio|p-value)", lines)))
  footer <- paste(rtables::main_footer(tbl), collapse = "\n")
  expect_match(footer, "at least two arms", fixed = TRUE)
})

test_that("multi-arm tables give one HR per active arm", {
  adsl <- data.frame(
    USUBJID = sprintf("SUBJ-%03d", 1:90),
    TRT01A = rep(c("Placebo", "Drug A", "Drug B"), each = 30),
    SAFFL = "Y",
    stringsAsFactors = FALSE
  )
  tte <- three_arm_tte()
  tte$PARAMCD <- "AESI01"
  tte$PARAM <- "Time to First AESI01 TEAE (months)"
  tte$AEDECOD <- "AESI01"
  ae <- data.frame(
    USUBJID = tte$USUBJID[tte$CNSR == 0],
    AEDECOD = "Pruritus",
    AESI01FL = "Y",
    SAFFL = "Y",
    TRTEMFL = "Y",
    stringsAsFactors = FALSE
  )

  prepped <- tm.aesi.tte:::prep_aesi_tte_data(adsl, ae, tte, "AESI01", arm_var = "TRT01A")
  tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, "T3", show_hr = TRUE, show_pvalue = TRUE, show_total = TRUE
  ))
  lines <- table_lines(tbl)

  # Placebo is the control-like reference even though it is not the first level.
  hr_line <- cell_text(lines, "Hazard Ratio (95% CI) vs Placebo")
  expect_equal(lengths(regmatches(hr_line, gregexpr("\\(", hr_line))), 3L) # 2 HR cells + label "(95% CI)"
  expect_match(hr_line, "Reference", fixed = TRUE)
})

# --- Backward compatibility ---------------------------------------------------

test_that("default arguments add no comparison rows and leave T3 unchanged", {
  prepped <- prep_fixture(synthetic_aesi_fixture(), "AESI05")

  default_lines <- table_lines(suppressMessages(tm.aesi.tte:::build_aesi_tte_table(prepped, "T3")))
  explicit_lines <- table_lines(suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, "T3", show_hr = FALSE, show_pvalue = FALSE
  )))

  expect_identical(default_lines, explicit_lines)
  expect_false(any(grepl("Hazard Ratio|p-value|Reference", default_lines)))
  expect_equal(
    sum(grepl("^\\s+(Number|Mean \\(SD\\)|Median|Q1, Q3|Min, Max)\\s", default_lines)),
    5L
  )
})

test_that("comparison flags are ignored when T3 is not requested", {
  prepped <- prep_fixture(synthetic_aesi_fixture(), "AESI05")

  tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prepped, c("T1", "T2"), show_hr = TRUE, show_pvalue = TRUE
  ))
  expect_false(any(grepl("Hazard Ratio|p-value", table_lines(tbl))))
  expect_length(rtables::main_footer(tbl), 0L)
})

test_that("prep_aesi_tte_data() keeps events and censored records for the comparison", {
  prepped <- prep_fixture(synthetic_aesi_fixture(), "AESI05")

  expect_true(all(c(0L, 1L) %in% prepped$tte_all$CNSR))
  expect_true(all(prepped$anl_tte$CNSR == 0L))
  expect_true(all(prepped$tte_all$PARAMCD == "AESI05"))
  expect_equal(nrow(prepped$tte_all), nrow(prepped$alt_counts_df))
})

# --- Module constructor / server ----------------------------------------------

test_that("tm_t_aesi_tte() exposes the comparison arguments with safe defaults", {
  fmls <- formals(tm_t_aesi_tte)
  expect_false(fmls$show_hr)
  expect_false(fmls$show_pvalue)
  expect_null(fmls$ref_arm)
  expect_identical(fmls$pval_format, "%.4f")

  cat_arg <- aesi_category_picks(choices = "AESI01", selected = "AESI01")
  mod <- expect_silent(tm_t_aesi_tte(
    "x", cat_arg, show_hr = TRUE, show_pvalue = TRUE, ref_arm = "Placebo", pval_format = "%.3f"
  ))
  expect_true(mod$server_args$show_hr)
  expect_equal(mod$server_args$ref_arm, "Placebo")
  expect_equal(mod$server_args$pval_format, "%.3f")
  expect_true(mod$ui_args$show_pvalue)

  expect_error(tm_t_aesi_tte("x", cat_arg, show_hr = "yes"), "Assertion|show_hr")
  expect_error(tm_t_aesi_tte("x", cat_arg, ref_arm = c("A", "B")), "Assertion|ref_arm")
  expect_error(tm_t_aesi_tte("x", cat_arg, pval_format = "p"), "Assertion|pval_format")
})

test_that("the UI contains the comparison controls", {
  html <- as.character(tm.aesi.tte:::ui_t_aesi_tte(
    "m",
    tte_cat = aesi_category_picks(selected = "AESI01"),
    show_hr = TRUE
  ))

  expect_match(html, "Include HR &amp; 95% CI", fixed = TRUE)
  expect_match(html, "Include Log-Rank P-value", fixed = TRUE)
  expect_match(html, "Reference Group", fixed = TRUE)
  expect_match(html, "m-comparison_panel", fixed = TRUE)
})

test_that("server builds the comparison rows and echoes them in the R code", {
  run_module_server(
    inputs = list(show_hr = TRUE, show_pvalue = TRUE, ref_arm = "Dose B"),
    code = quote({
      expect_setequal(arm_levels_r(), c("Dose A", "Dose B"))
      printed <- suppressMessages(capture.output(print(table_r())))
      expect_true(any(grepl("Hazard Ratio (95% CI) vs Dose B", printed, fixed = TRUE)))
      expect_true(any(grepl("p-value (Log-Rank)", printed, fixed = TRUE)))
      code <- source_code_r()
      expect_match(code, "show_hr = TRUE", fixed = TRUE)
      expect_match(code, 'ref_arm = "Dose B"', fixed = TRUE)
      expect_no_error(parse(text = code))
    })
  )
})

test_that("server uses the module arguments when the UI has not set the comparison inputs", {
  run_module_server(
    show_hr = TRUE,
    ref_arm = "Dose B",
    code = quote({
      printed <- suppressMessages(capture.output(print(table_r())))
      expect_true(any(grepl("Hazard Ratio (95% CI) vs Dose B", printed, fixed = TRUE)))
      expect_false(any(grepl("p-value", printed)))
    })
  )
})

test_that("server default has no comparison rows and no extra code arguments", {
  run_module_server(code = quote({
    printed <- suppressMessages(capture.output(print(table_r())))
    expect_false(any(grepl("Hazard Ratio|p-value", printed)))
    expect_false(grepl("show_hr", source_code_r(), fixed = TRUE))
  }))
})
