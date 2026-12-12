# Configurable ADAE variables (T2 duration, T4 outcome, T5 treatment flag) and
# graceful degradation when they are missing.

# --- Variable resolution ------------------------------------------------------

test_that("resolve_first_present_var() returns the first existing candidate", {
  df <- data.frame(B = 1, C = 2)

  expect_equal(tm.aesi.tte:::resolve_first_present_var(df, c("A", "B", "C")), "B")
  expect_null(tm.aesi.tte:::resolve_first_present_var(df, c("A", "Z")))
  expect_null(tm.aesi.tte:::resolve_first_present_var(df, NULL))
  expect_equal(tm.aesi.tte:::resolve_first_present_var(df, c(NA_character_, "C")), "C")
})

test_that("resolve_aesi_variables() picks standard variables first", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  vars <- tm.aesi.tte:::resolve_aesi_variables(data$ADAE, data$ADAETTE)

  expect_equal(vars$outcome_var, "AEOUT")
  expect_equal(vars$treatment_flag_var, "AECONTRT")
  expect_null(vars$outcome_detail_var)
  # AEDUR_MON is derived by the module from the day-based ADURN.
  expect_equal(vars$duration_var, "AEDUR_MON")
  expect_equal(vars$duration_source, "ADURN")
  expect_true(all(vapply(vars$section_status, function(x) x$available, logical(1))))
})

test_that("resolve_aesi_variables() falls back to configured custom variables when standard ones are absent", {
  data <- synthetic_aesi_fixture(variable_set = "custom")
  vars <- tm.aesi.tte:::resolve_aesi_variables(
    data$ADAE,
    data$ADAETTE,
    ae_outcome_fallback_vars = "AE_OUTCOME",
    ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
    ae_treatment_flag_fallback_vars = "AE_TRT_FL"
  )

  expect_equal(vars$outcome_var, "AE_OUTCOME")
  expect_equal(vars$outcome_detail_var, "AE_OUTCOME_DETAIL")
  expect_equal(vars$treatment_flag_var, "AE_TRT_FL")
  expect_equal(vars$duration_var, "AEDUR_MON")
  expect_null(vars$duration_source)
})

test_that("a preferred variable wins over fallbacks when both exist", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$AE_OUTCOME <- "Unknown"
  vars <- tm.aesi.tte:::resolve_aesi_variables(
    data$ADAE,
    data$ADAETTE,
    ae_outcome_fallback_vars = "AE_OUTCOME"
  )
  expect_equal(vars$outcome_var, "AEOUT")

  # ... and the caller can reverse the priority explicitly.
  vars <- tm.aesi.tte:::resolve_aesi_variables(
    data$ADAE,
    data$ADAETTE,
    ae_outcome_var = "AE_OUTCOME",
    ae_outcome_fallback_vars = "AEOUT"
  )
  expect_equal(vars$outcome_var, "AE_OUTCOME")
})

test_that("user-supplied variable names are honoured", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  names(data$ADAE)[names(data$ADAE) == "AEOUT"] <- "MYOUT"
  names(data$ADAE)[names(data$ADAE) == "AECONTRT"] <- "MYTRT"

  vars <- tm.aesi.tte:::resolve_aesi_variables(
    data$ADAE,
    data$ADAETTE,
    ae_outcome_var = "MYOUT",
    ae_treatment_flag_var = "MYTRT"
  )
  expect_equal(vars$outcome_var, "MYOUT")
  expect_equal(vars$treatment_flag_var, "MYTRT")
})

test_that("resolve_aesi_variables() validates argument types with checkmate", {
  data <- synthetic_aesi_fixture()

  expect_error(
    tm.aesi.tte:::resolve_aesi_variables(data$ADAE, data$ADAETTE, ae_outcome_var = 1),
    "Assertion"
  )
  expect_error(
    tm.aesi.tte:::resolve_aesi_variables(data$ADAE, data$ADAETTE, ae_treatment_flag_var = c("A", "B")),
    "Assertion"
  )
  expect_error(
    tm.aesi.tte:::resolve_aesi_variables(data$ADAE, data$ADAETTE, ae_outcome_fallback_vars = NA_character_),
    "Assertion"
  )
  expect_error(tm.aesi.tte:::resolve_aesi_variables("not a df", data$ADAETTE), "Assertion")
})

# --- Standard vs custom variables give the same table ------------------------

test_that("standard (AEOUT / AECONTRT / ADURN) and custom (AE_OUTCOME / AE_TRT_FL / AEDUR_MON) inputs give identical tables", {
  std <- synthetic_aesi_fixture(variable_set = "standard")
  cst <- synthetic_aesi_fixture(variable_set = "custom")

  for (paramcd in c("AESI01", "AESI05")) {
    tbl_std <- suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(prep_fixture(std, paramcd))
    )
    tbl_cst <- suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(prep_fixture(
        cst,
        paramcd,
        ae_outcome_var = "AE_OUTCOME",
        ae_treatment_flag_var = "AE_TRT_FL"
      ))
    )
    expect_identical(table_lines(tbl_std), table_lines(tbl_cst), info = paramcd)
  }
})

test_that("T4 counts map raw AEOUT terms and T5 counts map Y/N flags", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  # AESI05 = Diarrhoea: SUBJ-002 (Dose A, RECOVERING/RESOLVING, AECONTRT = Y)
  #                      SUBJ-007 (Dose B, FATAL, AECONTRT = N)
  tbl <- suppressMessages(
    tm.aesi.tte:::build_aesi_tte_table(
      prep_fixture(data, "AESI05"),
      output_tables = c("T4", "T5")
    )
  )
  lines <- table_lines(tbl)
  row <- function(label) lines[grepl(paste0("^\\s+", label, "\\s"), lines)][[1L]]

  expect_match(row("Recovering"), "1 \\(100\\.0\\)\\s+0 \\(0\\.0\\)\\s+1 \\(50\\.0\\)")
  expect_match(row("Fatal"), "0 \\(0\\.0\\)\\s+1 \\(100\\.0\\)\\s+1 \\(50\\.0\\)")
  expect_match(row("Yes"), "1 \\(100\\.0\\)\\s+0 \\(0\\.0\\)\\s+1 \\(50\\.0\\)")
  expect_match(row("No"), "0 \\(0\\.0\\)\\s+1 \\(100\\.0\\)\\s+1 \\(50\\.0\\)")
})

test_that("T4 / T5 value matching is case-insensitive and accepts custom levels", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$AEOUT <- tolower(data$ADAE$AEOUT)
  data$ADAE$AECONTRT <- tolower(data$ADAE$AECONTRT)

  tbl <- suppressMessages(
    tm.aesi.tte:::build_aesi_tte_table(
      prep_fixture(data, "AESI05"),
      output_tables = c("T4", "T5"),
      contrt_levels = c("Y", "N")
    )
  )
  lines <- table_lines(tbl)
  expect_true(any(grepl("^\\s+Fatal\\s+0 \\(0\\.0\\)\\s+1 \\(100\\.0\\)", lines)))
  expect_true(any(grepl("^\\s+Y\\s+1 \\(100\\.0\\)", lines)))
})

# --- T4 sub-rows --------------------------------------------------------------

test_that("T4 sub-rows are shown only when ae_outcome_detail_var is set and present", {
  cst <- synthetic_aesi_fixture(variable_set = "custom")
  levels <- c("With Treatment", "Without Treatment")

  # Detail variable not requested (default NULL): no sub-rows, no error.
  tbl_default <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prep_fixture(cst, "AESI01", ae_outcome_var = "AE_OUTCOME"),
    output_tables = "T4",
    t4_subrow_levels = levels
  ))
  expect_false(any(grepl("With Treatment", table_lines(tbl_default))))

  # Detail variable requested and present.
  tbl_detail <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
    prep_fixture(cst, "AESI01", ae_outcome_var = "AE_OUTCOME", ae_outcome_detail_var = "AE_OUTCOME_DETAIL"),
    output_tables = "T4",
    t4_subrow_levels = levels
  ))
  expect_true(any(grepl("With Treatment", table_lines(tbl_detail))))
})

test_that("a missing ae_outcome_detail_var is ignored with a footnote, T4 still builds", {
  std <- synthetic_aesi_fixture(variable_set = "standard")
  prepped <- prep_fixture(std, "AESI01", ae_outcome_detail_var = "AE_OUTCOME_DETAIL")

  expect_null(prepped$vars$outcome_detail_var)
  expect_match(prepped$vars$notes, "AE_OUTCOME_DETAIL")

  expect_no_warning(
    tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(
      prepped,
      output_tables = "T4",
      t4_subrow_levels = "With Treatment"
    ))
  )
  expect_true(any(grepl("Recovered/Resolved", table_lines(tbl))))
  expect_match(paste(rtables::main_footer(tbl), collapse = " "), "AE_OUTCOME_DETAIL")
})

# --- Graceful degradation -----------------------------------------------------

test_that("prep_aesi_tte_data() does not fail when outcome / treatment / duration variables are missing", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$AEOUT <- NULL
  data$ADAE$AECONTRT <- NULL
  data$ADAE$ADURN <- NULL

  prepped <- expect_no_error(prep_fixture(data, "AESI01"))

  status <- prepped$vars$section_status
  expect_true(status$T1$available)
  expect_true(status$T3$available)
  expect_false(status$T2$available)
  expect_false(status$T4$available)
  expect_false(status$T5$available)
  expect_match(status$T4$reason, "AEOUT")
  expect_match(status$T5$reason, "AECONTRT")
  expect_match(status$T2$reason, "AEDUR_MON")
  expect_match(status$T2$reason, "ADURN")
  expect_null(prepped$vars$outcome_var)
  expect_null(prepped$vars$treatment_flag_var)
})

test_that("build_aesi_tte_table() renders skipped sections as info rows and warns", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$AEOUT <- NULL
  data$ADAE$AECONTRT <- NULL
  prepped <- prep_fixture(data, "AESI01")

  expect_warning(
    expect_warning(
      tbl <- suppressMessages(
        tm.aesi.tte:::build_aesi_tte_table(prepped, output_tables = c("T1", "T4", "T5"))
      ),
      "Section T4 skipped"
    ),
    "Section T5 skipped"
  )

  expect_s4_class(tbl, "VTableTree")
  lines <- table_lines(tbl)
  expect_true(any(grepl("Participant incidence", lines)))
  expect_true(any(grepl("Event outcome", lines)))
  expect_equal(sum(grepl("Not available", lines)), 2L)
  footer <- paste(rtables::main_footer(tbl), collapse = "\n")
  expect_match(footer, "T4 - Event outcome not displayed")
  expect_match(footer, "T5 - Number of Events Received Treatment not displayed")
})

test_that("build_aesi_tte_table(warn = FALSE) is silent for skipped sections", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$AEOUT <- NULL
  prepped <- prep_fixture(data, "AESI01")

  expect_no_warning(
    tbl <- suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(prepped, output_tables = c("T1", "T4"), warn = FALSE)
    )
  )
  expect_true(any(grepl("Not available", table_lines(tbl))))
})

test_that("a table with only unavailable sections still builds", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$AEOUT <- NULL
  data$ADAE$AECONTRT <- NULL
  prepped <- prep_fixture(data, "AESI01")

  tbl <- expect_no_error(
    suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(prepped, output_tables = c("T4", "T5"), warn = FALSE)
    )
  )
  expect_equal(sum(grepl("Not available", table_lines(tbl))), 2L)
})

test_that("missing AVAL disables T3 without an error", {
  data <- synthetic_aesi_fixture()
  data$ADAETTE$AVAL <- NULL
  prepped <- prep_fixture(data, "AESI01")

  expect_false(prepped$vars$section_status$T3$available)
  tbl <- expect_no_error(
    suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(prepped, output_tables = c("T1", "T3"), warn = FALSE)
    )
  )
  expect_true(any(grepl("Not available", table_lines(tbl))))
})

test_that("an AE_OUTCOME-only dataset builds T4 via explicit fallback", {
  data <- synthetic_aesi_fixture(variable_set = "custom")
  prepped <- prep_fixture(data, "AESI01", ae_outcome_fallback_vars = "AE_OUTCOME")

  expect_equal(prepped$vars$outcome_var, "AE_OUTCOME")
  expect_no_warning(
    tm.aesi.tte:::build_aesi_tte_table(prepped, output_tables = "T4") |> suppressMessages()
  )
})

test_that("T2 can be disabled by pointing to a missing duration variable", {
  data <- synthetic_aesi_fixture(variable_set = "custom")
  prepped <- prep_fixture(data, "AESI01", ae_duration_var = "NOPE_M", ae_duration_fallback_var = NULL)

  expect_false(prepped$vars$section_status$T2$available)
  expect_match(prepped$vars$section_status$T2$reason, "NOPE_M")
})

test_that("a user-supplied duration variable in months is used as-is", {
  data <- synthetic_aesi_fixture(variable_set = "custom")
  data$ADAE$MY_DUR <- 2
  prepped <- prep_fixture(data, "AESI01", ae_duration_var = "MY_DUR")

  expect_equal(prepped$vars$duration_var, "MY_DUR")
  expect_null(prepped$vars$duration_source)
  expect_true(all(prepped$anl_ae$MY_DUR == 2))
})

# --- Generic AESI / category model --------------------------------------------

test_that("event_categories are caller-defined: no AESIxxFL naming is required", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  data$ADAE$BASKET1FL <- ifelse(data$ADAE$AEDECOD %in% c("Diarrhoea", "Nausea"), "Y", "N")
  data$ADAETTE <- data.frame(
    STUDYID = "MOCK-STUDY",
    USUBJID = data$ADSL$USUBJID,
    PARAMCD = "GIBASKET",
    PARAM = "Time to First GI basket TEAE (months)",
    AEDECOD = "GI basket",
    AVAL = 1,
    CNSR = ifelse(data$ADSL$USUBJID %in% c("SUBJ-002", "SUBJ-003", "SUBJ-007"), 0L, 1L),
    stringsAsFactors = FALSE
  )
  categories <- data.frame(
    flag_id = "GI",
    flag_label = "GI basket",
    paramcd_prefix = "GIBASKET",
    paramn_base = 1L,
    category_paramcd = "GIBASKET",
    filter_type = "flag",
    filter_col = "BASKET1FL",
    filter_value = "Y",
    aedecod = NA_character_,
    stringsAsFactors = FALSE
  )

  prepped <- prep_fixture(data, "GIBASKET", event_categories = categories)

  expect_equal(prepped$cat_label, "GI basket")
  expect_setequal(unique(prepped$anl_ae$AEDECOD), c("Diarrhoea", "Nausea"))
  tbl <- suppressMessages(tm.aesi.tte:::build_aesi_tte_table(prepped, warn = FALSE))
  expect_match(rtables::main_title(tbl), "GI basket", fixed = TRUE)
})

test_that("event_categories with an invalid filter_type are rejected", {
  categories <- default_aesi_event_categories()
  categories$filter_type[[1L]] <- "regex"

  expect_error(tm.aesi.tte:::normalize_event_categories(categories), "filter_type")
})

test_that("default categories carry no sponsor-specific naming", {
  cats <- default_aesi_event_categories()

  expect_true(all(grepl("^AESI[0-9]{2}$", cats$flag_id)))
  expect_true(all(grepl("^AESI[0-9]{2}FL$", cats$filter_col)))
  expect_true(all(grepl("^AESI[0-9]{2}$", cats$category_paramcd)))
})

# --- Generated code -----------------------------------------------------------

test_that("build_reproducible_code_text() echoes the configured variables", {
  code <- tm.aesi.tte:::build_reproducible_code_text(
    adsl_name = "ADSL",
    ae_name = "ADAE",
    tte_name = "ADAETTE",
    paramcd = "AESI01",
    arm_var = "TRT01A",
    output_tables = c("T1", "T4"),
    show_total = TRUE,
    t4_trt_filter = NULL,
    var_args = list(
      ae_outcome_var = "AEOUT",
      ae_outcome_fallback_vars = "AE_OUTCOME",
      ae_treatment_flag_fallback_vars = c("AE_TRT_FL", "ALT_TRT_FL")
    )
  )

  expect_match(code, 'ae_outcome_var = "AEOUT"', fixed = TRUE)
  expect_match(code, 'ae_outcome_fallback_vars = "AE_OUTCOME"', fixed = TRUE)
  expect_match(code, 'ae_treatment_flag_fallback_vars = c("AE_TRT_FL", "ALT_TRT_FL")', fixed = TRUE)
  expect_match(code, "tm.aesi.tte::prep_aesi_tte_data(", fixed = TRUE)
  expect_match(code, "tm.aesi.tte::build_aesi_tte_table(", fixed = TRUE)
  expect_no_error(parse(text = code))
})

test_that("build_reproducible_code_text() works without variable arguments", {
  code <- tm.aesi.tte:::build_reproducible_code_text(
    "ADSL", "ADAE", "ADAETTE", "AESI01", "TRT01A", "T1", FALSE, NULL
  )
  expect_no_error(parse(text = code))
  expect_false(grepl("\n\n  arm_var", code, fixed = TRUE))
})
