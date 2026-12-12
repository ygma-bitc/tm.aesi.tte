test_that("build_aesi_tte_table() builds T1–T5 for AESI01 with standard CDISC variables", {
  data <- synthetic_aesi_fixture(variable_set = "standard")
  prepped <- prep_fixture(data, "AESI01")

  tbl <- expect_no_error(
    suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(
        prepped = prepped,
        output_tables = c("T1", "T2", "T3", "T4", "T5"),
        show_total = TRUE
      )
    )
  )

  expect_s4_class(tbl, "VTableTree")
  expect_match(rtables::main_title(tbl), "AESI01", fixed = TRUE)
  printed <- capture.output(suppressMessages(print(tbl)))
  expect_true(length(printed) > 5L)
  expect_true(any(grepl("Participant incidence", printed)))
  expect_true(any(grepl("Event duration", printed)))
  expect_true(any(grepl("Time from first dose", printed)))
  expect_true(any(grepl("Event outcome", printed)))
  expect_true(any(grepl("Received Treatment", printed)))
  expect_false(any(grepl("Not available", printed)))
})

test_that("build_aesi_tte_table() builds T1–T5 with custom AE_OUTCOME / AE_TRT_FL mappings", {
  data <- synthetic_aesi_fixture(variable_set = "custom")
  prepped <- prep_fixture(
    data,
    "AESI01",
    ae_outcome_var = "AE_OUTCOME",
    ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
    ae_treatment_flag_var = "AE_TRT_FL"
  )

  tbl <- expect_no_error(
    suppressMessages(
      tm.aesi.tte:::build_aesi_tte_table(
        prepped = prepped,
        output_tables = c("T1", "T2", "T3", "T4", "T5"),
        t4_subrow_levels = c("With Treatment", "Without Treatment")
      )
    )
  )

  printed <- table_lines(tbl)
  expect_false(any(grepl("Not available", printed)))
  # Sub-rows below the recovered outcomes come from the detail variable.
  expect_true(any(grepl("^\\s+With Treatment\\s", printed)))
})

test_that("T2 Number is 0 when an arm has no event durations", {
  data <- synthetic_aesi_fixture()
  prepped <- prep_fixture(data, "AESI01")

  tbl <- suppressMessages(
    tm.aesi.tte:::build_aesi_tte_table(
      prepped = prepped,
      output_tables = c("T1", "T2"),
      show_total = TRUE
    )
  )
  printed <- capture.output(suppressMessages(print(tbl)))
  number_line <- printed[grepl("^\\s+Number\\s", printed)]
  expect_length(number_line, 1L)
  expect_match(number_line, "0")
})

test_that("T4 counts a missing outcome as Unknown in the event denominator", {
  data <- synthetic_aesi_fixture()
  data$ADAE$AEOUT[data$ADAE$USUBJID == "SUBJ-001"] <- NA
  prepped <- prep_fixture(data, "AESI01")
  tbl <- suppressMessages(
    tm.aesi.tte:::build_aesi_tte_table(prepped, output_tables = "T4", show_total = FALSE, warn = FALSE)
  )
  printed <- paste(table_lines(tbl), collapse = "\n")
  expect_match(printed, "Recovered/Resolved\\s+1 \\(50\\.0\\)")
  expect_match(printed, "Unknown\\s+1 \\(50\\.0\\)")
})

test_that("build_aesi_tte_table() can build a T1-only table", {
  data <- synthetic_aesi_fixture()
  prepped <- prep_fixture(data, "AESI05")

  tbl <- suppressMessages(
    tm.aesi.tte:::build_aesi_tte_table(
      prepped = prepped,
      output_tables = "T1",
      show_total = FALSE
    )
  )

  expect_s4_class(tbl, "VTableTree")
  printed <- paste(capture.output(suppressMessages(print(tbl))), collapse = "\n")
  expect_match(printed, "Participant incidence")
  expect_false(grepl("Event duration", printed))
})

test_that("build_aesi_tte_table() snapshot for T1+T3 remains stable", {
  data <- synthetic_aesi_fixture()
  prepped <- prep_fixture(data, "AESI01")

  tbl <- tm.aesi.tte:::build_aesi_tte_table(
    prepped = prepped,
    output_tables = c("T1", "T3"),
    show_total = TRUE
  )

  expect_snapshot(print(tbl))
})
