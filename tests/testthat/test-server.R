# Server-level checks: missing optional ADAE variables must not crash the module.

test_that("server builds all sections for standard CDISC variables", {
  run_module_server(code = quote({
    expect_length(skipped_sections_r(), 0L)
    tbl <- suppressMessages(table_r())
    printed <- suppressMessages(capture.output(print(tbl)))
    expect_false(any(grepl("Not available", printed)))
    expect_false(t4_detail_available_r())
  }))
})

test_that("server builds all sections for custom variables incl. T4 sub-rows", {
  run_module_server(
    variable_set = "custom",
    ae_outcome_var = "AE_OUTCOME",
    ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
    ae_treatment_flag_var = "AE_TRT_FL",
    code = quote({
      expect_length(skipped_sections_r(), 0L)
      expect_true(t4_detail_available_r())
      printed <- suppressMessages(capture.output(print(table_r())))
      expect_true(any(grepl("With Treatment", printed)))
      expect_match(source_code_r(), 'ae_outcome_detail_var = "AE_OUTCOME_DETAIL"', fixed = TRUE)
    })
  )
})

test_that("server degrades gracefully when outcome, treatment and duration variables are missing", {
  run_module_server(
    adae_modifier = function(adae) {
      adae$AEOUT <- NULL
      adae$AECONTRT <- NULL
      adae$ADURN <- NULL
      adae
    },
    code = quote({
      skipped <- skipped_sections_r()
      expect_setequal(names(skipped), c("T2", "T4", "T5"))

      expect_no_error(tbl <- suppressMessages(table_r()))
      printed <- suppressMessages(capture.output(print(tbl)))
      expect_equal(sum(grepl("Not available", printed)), 3L)
      expect_true(any(grepl("Participant incidence", printed)))
      expect_false(no_data_r())
    })
  )
})

test_that("server ignores a configured but absent T4 detail variable", {
  run_module_server(
    ae_outcome_detail_var = "AE_OUTCOME_DETAIL",
    code = quote({
      expect_false(t4_detail_available_r())
      expect_length(skipped_sections_r(), 0L)
      expect_no_error(suppressMessages(table_r()))
    })
  )
})

test_that("aesi_category_picks() clips fixed dataset name in summary while keeping variable info", {
  skip_if_not_installed("teal.data")

  cat_picks <- aesi_category_picks(choices = c("AESI01", "AESI05"), selected = "AESI01")
  expect_true(teal.picks::is_pick_fixed(cat_picks$datasets))
  expect_false(teal.picks::is_pick_fixed(cat_picks$variables))

  d <- make_synthetic_aesi_data()
  td <- teal.data::teal_data(ADSL = d$ADSL, ADAE = d$ADAE, ADAETTE = d$ADAETTE)

  shiny::testServer(
    teal.picks::picks_srv,
    args = list(id = "tte_cat", picks = cat_picks, data = shiny::reactive(td), clip_fixed = TRUE),
    expr = {
      html <- as.character(output$summary$html)
      # Tooltip keeps the full dataset + variable context.
      expect_match(html, "datasets: ADAETTE", fixed = TRUE)
      expect_match(html, "variables: PARAMCD", fixed = TRUE)
      # Collapsed badge body omits the fixed dataset name and keeps PARAMCD.
      body <- sub("^<span[^>]*>(.*)</span>$", "\\1", html)
      expect_match(body, "PARAMCD", fixed = TRUE)
      expect_false(grepl("ADAETTE", body, fixed = TRUE))
    }
  )
})
