test_that("tm_t_aesi_tte() returns a teal module object", {
  mod <- expect_silent(
    tm_t_aesi_tte(
      label = "AESI Demo",
      cat = aesi_category_picks(choices = c("AESI01", "AESI05"), selected = "AESI01"),
      group_vars = c("Actual Treatment" = "TRT01A"),
      output_tables = c("T1", "T2")
    )
  )

  expect_s3_class(mod, "teal_module")
  expect_equal(mod$label, "AESI Demo")
  expect_true(all(c("ADSL", "ADAE", "ADAETTE") %in% mod$datanames))
})

test_that("tm_t_aesi_tte() validates cat class", {
  expect_error(
    tm_t_aesi_tte(
      label = "AESI Demo",
      cat = "AESI01"
    ),
    regexp = "picks|Assertion"
  )
})

test_that("tm_t_aesi_tte() validates named group_vars", {
  expect_error(
    tm_t_aesi_tte(
      label = "AESI Demo",
      cat = aesi_category_picks(selected = "AESI01"),
      group_vars = c("TRT01A")
    ),
    regexp = "named|Assertion"
  )
})

test_that("tm_t_aesi_tte() rejects empty valid output_tables", {
  expect_error(
    suppressWarnings(
      tm_t_aesi_tte(
        label = "AESI Demo",
        cat = aesi_category_picks(selected = "AESI01"),
        output_tables = "T99"
      )
    ),
    regexp = "no valid table identifiers"
  )
})

test_that("tm_t_aesi_tte() warns and drops unknown output_tables", {
  expect_warning(
    mod <- tm_t_aesi_tte(
      label = "AESI Demo",
      cat = aesi_category_picks(selected = "AESI01"),
      output_tables = c("T1", "T99")
    ),
    regexp = "Unknown table"
  )
  expect_s3_class(mod, "teal_module")
})

test_that("make_synthetic_aesi_data() returns ADSL/ADAE/ADAETTE", {
  data <- make_synthetic_aesi_data(seed = 42L)

  expect_named(data, c("ADSL", "ADAE", "ADAETTE"))
  expect_true(nrow(data$ADSL) > 0L)
  expect_true(nrow(data$ADAE) > 0L)
  expect_true(nrow(data$ADAETTE) > 0L)
  expect_true(all(c("USUBJID", "TRT01A", "SAFFL") %in% names(data$ADSL)))
  expect_true(all(c("USUBJID", "AEDECOD", "AESI01FL", "AESI05FL") %in% names(data$ADAE)))
  expect_true(all(c("USUBJID", "PARAMCD", "PARAM", "CNSR", "AVAL") %in% names(data$ADAETTE)))
  expect_true(all(c("AESI01", "AESI05") %in% data$ADAETTE$PARAMCD))
})

test_that("standardize_adae() derives composite and PT flags case-insensitively", {
  adsl <- data.frame(
    USUBJID = c("S1", "S2"),
    TRT01A = c("A", "B"),
    SAFFL = "Y",
    stringsAsFactors = FALSE
  )
  adae <- data.frame(
    USUBJID = c("S1", "S2", "S2"),
    AEDECOD = c("PRURITUS", "DIARRHOEA", "COUGH"),
    SAFFL = "Y",
    TRTEMFL = "Y",
    stringsAsFactors = FALSE
  )

  out <- tm.aesi.tte:::standardize_adae(adae, tm.aesi.tte:::standardize_adsl(adsl))
  expect_equal(out$AESI01FL[[1L]], "Y")
  expect_equal(out$AESI01FL[[2L]], "N")
  expect_equal(out$AESI05FL[[2L]], "Y")
  expect_equal(out$AESI05FL[[3L]], "N")
  expect_true(all(c("AESI01FL", "AESI05FL", "AESI08FL") %in% names(out)))
})

test_that("tm_t_aesi_tte() exposes configurable variable arguments with documented defaults", {
  fmls <- formals(tm_t_aesi_tte)

  expect_identical(fmls$ae_outcome_var, "AEOUT")
  expect_null(fmls$ae_outcome_fallback_vars)
  expect_null(fmls$ae_outcome_detail_var)
  expect_identical(fmls$ae_treatment_flag_var, "AECONTRT")
  expect_null(fmls$ae_treatment_flag_fallback_vars)
  expect_identical(fmls$ae_duration_var, "AEDUR_MON")
  expect_identical(fmls$ae_duration_fallback_var, "ADURN")
  # Legacy unprefixed argument names are not part of the API.
  expect_false(any(c("outcome_var", "contrt_var", "t4_subrow_var", "duration_var") %in% names(fmls)))
})

test_that("tm_t_aesi_tte() accepts custom variable mappings", {
  mod <- expect_silent(
    tm_t_aesi_tte(
      label = "AESI Demo",
      cat = aesi_category_picks(selected = "AESI01"),
      ae_outcome_var = "AE_OUTCOME",
      ae_outcome_fallback_vars = NULL,
      ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
      ae_treatment_flag_var = "AE_TRT_FL",
      ae_treatment_flag_fallback_vars = NULL,
      ae_duration_var = "AEDUR_MON",
      ae_duration_fallback_var = NULL
    )
  )

  expect_s3_class(mod, "teal_module")
  expect_identical(mod$server_args$ae_outcome_var, "AE_OUTCOME")
  expect_identical(mod$server_args$ae_outcome_detail_var, "AE_OUTCOME_DETAIL")
  expect_null(mod$server_args$ae_duration_fallback_var)
})

test_that("tm_t_aesi_tte() validates variable arguments with checkmate", {
  cat_arg <- aesi_category_picks(selected = "AESI01")

  expect_error(tm_t_aesi_tte("x", cat_arg, ae_outcome_var = c("AEOUT", "AE_OUTCOME")), "Assertion|ae_outcome_var")
  expect_error(tm_t_aesi_tte("x", cat_arg, ae_outcome_var = NULL), "Assertion|ae_outcome_var")
  expect_error(tm_t_aesi_tte("x", cat_arg, ae_outcome_detail_var = 1), "Assertion|ae_outcome_detail_var")
  expect_error(tm_t_aesi_tte("x", cat_arg, ae_treatment_flag_var = NA_character_), "Assertion|ae_treatment_flag_var")
  expect_error(
    tm_t_aesi_tte("x", cat_arg, ae_treatment_flag_fallback_vars = 1),
    "Assertion|ae_treatment_flag_fallback_vars"
  )
  expect_error(tm_t_aesi_tte("x", cat_arg, ae_duration_divisor = -1), "Assertion|ae_duration_divisor")
})

test_that("make_synthetic_aesi_data() provides standard and custom variable sets", {
  std <- make_synthetic_aesi_data(variable_set = "standard")
  cst <- make_synthetic_aesi_data(variable_set = "custom")

  expect_true(all(c("AEOUT", "AECONTRT", "ADURN") %in% names(std$ADAE)))
  expect_false(any(c("AE_OUTCOME", "AE_OUTCOME_DETAIL", "AE_TRT_FL", "AEDUR_MON") %in% names(std$ADAE)))

  expect_true(all(c("AE_OUTCOME", "AE_OUTCOME_DETAIL", "AE_TRT_FL", "AEDUR_MON") %in% names(cst$ADAE)))
  expect_false(any(c("AEOUT", "AECONTRT", "ADURN") %in% names(cst$ADAE)))

  # Both sets describe the same events.
  expect_equal(std$ADAETTE, cst$ADAETTE)
  expect_equal(std$ADAE$AEDECOD, cst$ADAE$AEDECOD)

  expect_error(make_synthetic_aesi_data(variable_set = "other"), "should be one of")
})

test_that("standardize_adae() passes outcome / treatment variables through without fabricating them", {
  adsl <- tm.aesi.tte:::standardize_adsl(
    data.frame(USUBJID = c("S1", "S2"), TRT01A = c("A", "B"), SAFFL = "Y", stringsAsFactors = FALSE)
  )
  adae <- data.frame(
    USUBJID = c("S1", "S2"),
    AEDECOD = c("Nausea", "Rash"),
    AEOUT = c("RECOVERED/RESOLVED", "FATAL"),
    ADURN = c(3, 5),
    stringsAsFactors = FALSE
  )

  out <- tm.aesi.tte:::standardize_adae(adae, adsl)

  expect_equal(out$AEOUT, adae$AEOUT)
  expect_equal(out$ADURN, adae$ADURN)
  expect_false(any(c("AE_OUTCOME", "AE_OUTCOME_DETAIL", "AE_TRT_FL", "AECONTRT", "AEDUR_MON") %in% names(out)))
})

test_that("standardize_adae() derives AEDUR_MON from dates only when no duration variable exists", {
  adsl <- tm.aesi.tte:::standardize_adsl(
    data.frame(USUBJID = "S1", TRT01A = "A", SAFFL = "Y", stringsAsFactors = FALSE)
  )
  adae <- data.frame(
    USUBJID = "S1",
    AEDECOD = "Nausea",
    ASTDT = as.Date("2025-02-01"),
    AENDT = as.Date("2025-02-10"),
    stringsAsFactors = FALSE
  )

  out <- tm.aesi.tte:::standardize_adae(adae, adsl)
  expect_equal(out$AEDUR_MON, 10 / 30.4375)
})
