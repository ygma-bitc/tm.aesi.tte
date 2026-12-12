test_that("default_aesi_event_categories() uses AESIxxFL for all categories", {
  cats <- default_aesi_event_categories()

  expect_s3_class(cats, "data.frame")
  expect_equal(nrow(cats), 8L)
  expect_true(all(cats$filter_type == "flag"))
  expect_true(all(grepl("FL$", cats$filter_col)))
  expect_equal(cats$filter_col, sprintf("AESI%02dFL", 1:8))
  expect_equal(cats$flag_label[1:2], c("AESI01", "AESI02"))
  expect_equal(cats$flag_label[[5L]], "Diarrhoea")
  expect_false(any(cats$filter_col == "AEDECOD"))
})

test_that("derive_selected_event_spec() maps AESI01 to first composite flag", {
  data <- synthetic_aesi_fixture()
  spec <- tm.aesi.tte:::derive_selected_event_spec(
    tte = data$ADAETTE,
    paramcd = "AESI01",
    event_categories = default_aesi_event_categories()
  )

  expect_equal(spec$paramcd, "AESI01")
  expect_true(isTRUE(spec$is_category_level))
  expect_equal(spec$category$filter_col[[1L]], "AESI01FL")
  expect_equal(spec$label, "AESI01")
})

test_that("filter_adae_by_event_spec() retains AESI01 flag rows", {
  data <- synthetic_aesi_fixture()
  spec <- tm.aesi.tte:::derive_selected_event_spec(
    tte = data$ADAETTE,
    paramcd = "AESI01",
    event_categories = default_aesi_event_categories()
  )
  filtered <- tm.aesi.tte:::filter_adae_by_event_spec(data$ADAE, spec)

  expect_true(nrow(filtered) > 0L)
  expect_true(all(toupper(trimws(as.character(filtered$AESI01FL))) == "Y"))
})

test_that("a missing AESI flag column does not keep every adverse event", {
  data <- synthetic_aesi_fixture()
  data$ADAE$AESI05FL <- NULL
  spec <- tm.aesi.tte:::derive_selected_event_spec(
    tte = data$ADAETTE,
    paramcd = "AESI05",
    event_categories = default_aesi_event_categories()
  )

  filtered <- tm.aesi.tte:::filter_adae_by_event_spec(data$ADAE, spec)

  expect_equal(nrow(filtered), 0L)
  expect_false(any(c("Pruritus", "Rash", "Nausea", "Diarrhoea") %in% filtered$AEDECOD))
  expect_match(attr(filtered, "unavailable_reason"), "AESI05FL", fixed = TRUE)

  prepped <- prep_fixture(data, "AESI05")
  expect_equal(nrow(prepped$anl_ae), 0L)
  expect_equal(prepped$cat_label, "Diarrhoea")
  expect_false(prepped$vars$section_status$T1$available)
  expect_false(prepped$vars$section_status$T2$available)
  expect_false(prepped$vars$section_status$T4$available)
  expect_false(prepped$vars$section_status$T5$available)
  expect_match(prepped$vars$section_status$T1$reason, "AESI05FL", fixed = TRUE)
  # Time-to-event rows come from ADAETTE and do not use the missing ADAE flag.
  expect_true(prepped$vars$section_status$T3$available)

  tbl <- suppressMessages(
    tm.aesi.tte:::build_aesi_tte_table(
      prepped,
      output_tables = c("T1", "T2", "T4", "T5"),
      warn = FALSE
    )
  )
  expect_match(rtables::main_title(tbl), "Summary of TEAEs: Diarrhoea", fixed = TRUE)
  lines <- table_lines(tbl)
  expect_false(any(grepl("Participant incidence, n", lines, fixed = TRUE)))
  expect_equal(sum(grepl("Not available", lines)), 4L)
  expect_match(paste(rtables::main_footer(tbl), collapse = "\n"), "AESI05FL", fixed = TRUE)
})

test_that("preferred-term matching is exact and ignores regular-expression syntax", {
  ae <- data.frame(
    USUBJID = c("A", "B", "C", "D"),
    AEDECOD = c("Rash", "Rash pustular", "Pain (severe)", "Pain severe"),
    stringsAsFactors = FALSE
  )
  spec_for <- function(pt) {
    list(aedecod = pt, category = NULL, is_category_level = FALSE)
  }

  rash <- tm.aesi.tte:::filter_adae_by_event_spec(ae, spec_for("Rash"))
  expect_equal(rash$AEDECOD, "Rash")

  pain <- tm.aesi.tte:::filter_adae_by_event_spec(ae, spec_for("Pain (severe)"))
  expect_equal(pain$AEDECOD, "Pain (severe)")

  broken <- data.frame(USUBJID = "A", AEDECOD = "other", stringsAsFactors = FALSE)
  expect_no_error(
    unmatched <- tm.aesi.tte:::filter_adae_by_event_spec(broken, spec_for("Rash ("))
  )
  expect_equal(nrow(unmatched), 0L)
})

test_that("filter_adae_by_event_spec() retains AESI05 PT flag rows", {
  data <- synthetic_aesi_fixture()
  spec <- tm.aesi.tte:::derive_selected_event_spec(
    tte = data$ADAETTE,
    paramcd = "AESI05",
    event_categories = default_aesi_event_categories()
  )
  filtered <- tm.aesi.tte:::filter_adae_by_event_spec(data$ADAE, spec)

  expect_true(nrow(filtered) > 0L)
  expect_true(all(toupper(trimws(as.character(filtered$AESI05FL))) == "Y"))
  expect_true(all(toupper(trimws(as.character(filtered$AEDECOD))) == "DIARRHOEA"))
})

test_that("derive_mock_adaette() includes every non-empty AESI basket", {
  data <- synthetic_aesi_fixture()
  expect_true(all(c("AESI01", "AESI05") %in% data$ADAETTE$PARAMCD))
  expect_false("AESI04" %in% data$ADAETTE$PARAMCD)
  expect_true(any(data$ADAETTE$PARAMCD == "AESI01" & data$ADAETTE$CNSR == 0L))
  expect_true(any(data$ADAETTE$PARAMCD == "AESI05" & data$ADAETTE$CNSR == 0L))
})

test_that("default_param_to_aedecod() strips TTE PARAM wrappers", {
  expect_equal(
    default_param_to_aedecod("Time to First Diarrhoea TEAE (months)"),
    "Diarrhoea"
  )
  expect_equal(
    default_param_to_aedecod("Time to First AESI01 TEAE (months)"),
    "AESI01"
  )
})
