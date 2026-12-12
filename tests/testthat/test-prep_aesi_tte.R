test_that("prep_aesi_tte_data() returns expected structure for AESI01", {
  data <- synthetic_aesi_fixture()
  prepped <- expect_silent(
    tm.aesi.tte:::prep_aesi_tte_data(
      adsl = data$ADSL,
      adae = data$ADAE,
      adaette = data$ADAETTE,
      paramcd = "AESI01",
      arm_var = "TRT01A"
    )
  )

  expect_type(prepped, "list")
  expect_true(all(
    c("anl_ae", "anl_tte", "alt_counts_df", "event_spec", "cat_label", "arm_var", "arm_levels") %in%
      names(prepped)
  ))
  expect_true(nrow(prepped$alt_counts_df) > 0L)
  expect_true(nrow(prepped$anl_ae) > 0L)
  expect_equal(prepped$arm_var, "TRT01A")
  expect_equal(prepped$cat_label, "AESI01")
  expect_true("TRT01A" %in% names(prepped$anl_ae))
  expect_s3_class(prepped$anl_ae$TRT01A, "factor")
})

test_that("prep_aesi_tte_data() applies TEAE / population filters", {
  data <- synthetic_aesi_fixture()
  data$ADAE$TRTEMFL[data$ADAE$USUBJID == "SUBJ-001"] <- "N"

  prepped <- tm.aesi.tte:::prep_aesi_tte_data(
    adsl = data$ADSL,
    adae = data$ADAE,
    adaette = data$ADAETTE,
    paramcd = "AESI01",
    arm_var = "TRT01A"
  )

  expect_false("SUBJ-001" %in% prepped$anl_ae$USUBJID)
})

test_that("prep_aesi_tte_data() converts day-based ADURN fallback to months", {
  data <- synthetic_aesi_fixture(variable_set = "custom")
  data$ADAE$ADURN <- data$ADAE$AEDUR_MON * 30.4375
  data$ADAE$AEDUR_MON <- NULL

  prepped <- prep_fixture(
    data,
    "AESI01",
    ae_duration_var = "AEDUR_MON",
    ae_duration_fallback_var = "ADURN",
    ae_duration_divisor = 30.4375
  )

  expect_true("AEDUR_MON" %in% names(prepped$anl_ae))
  expect_true(all(is.finite(prepped$anl_ae$AEDUR_MON)))
  expect_equal(prepped$anl_ae$AEDUR_MON, prepped$anl_ae$ADURN / 30.4375)
  expect_equal(prepped$vars$duration_source, "ADURN")
})

test_that("prep_aesi_tte_data() handles empty population gracefully", {
  data <- synthetic_aesi_fixture()
  data$ADSL$SAFFL <- "N"

  prepped <- tm.aesi.tte:::prep_aesi_tte_data(
    adsl = data$ADSL,
    adae = data$ADAE,
    adaette = data$ADAETTE,
    paramcd = "AESI01",
    arm_var = "TRT01A"
  )

  expect_equal(nrow(prepped$alt_counts_df), 0L)
  expect_equal(nrow(prepped$anl_ae), 0L)
  expect_equal(nrow(prepped$anl_tte), 0L)
})
