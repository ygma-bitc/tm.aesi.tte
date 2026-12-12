# ==============================================================================
# Local teal demo for tm_t_aesi_tte() using CDISC Pilot ADaM
#
# Data: public CDISC Pilot ADSL / ADAE XPTs in data-raw/ (gitignored) when present:
#   source("data-raw/download_cdisc_pilot.R")
# Otherwise the app falls back to make_synthetic_aesi_data() (no external data).
# Attribution: cdisc-org/sdtm-adam-pilot-project (CDISCPILOT01).
#
# From a source checkout:
#   shiny::runApp("app.R")
# From an installed package, run from a directory that contains data-raw/*.xpt:
#   shiny::runApp(system.file("examples", "app.R", package = "tm.aesi.tte"))
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(teal)
  library(teal.data)
  library(teal.picks)
  library(tm.aesi.tte)
})

find_data_raw_file <- function(filename) {
  existing <- Filter(file.exists, file.path(c("data-raw", "../data-raw", "../../data-raw"), filename))
  if (length(existing) == 0L) NULL else normalizePath(existing[[1L]], winslash = "/", mustWork = TRUE)
}

adsl_path <- find_data_raw_file("adsl.xpt")
adae_path <- find_data_raw_file("adae.xpt")
use_pilot <- !is.null(adsl_path) &&
  !is.null(adae_path) &&
  requireNamespace("haven", quietly = TRUE)

if (use_pilot) {
  message(
    "Loading CDISC Pilot ADaM XPTs from data-raw/ ",
    "(source: cdisc-org/sdtm-adam-pilot-project; attribute to CDISC)."
  )
  ADSL <- tm.aesi.tte:::standardize_adsl(haven::read_xpt(adsl_path))
  ADAE <- tm.aesi.tte:::standardize_adae(haven::read_xpt(adae_path), ADSL)
  ADAETTE <- tm.aesi.tte:::derive_mock_adaette(ADSL, ADAE)
  demo_label <- "CDISC Pilot"
  demo_default_outputs <- c("T1", "T2", "T3", "T4")
} else {
  # Optional external data is absent: fall back to the built-in synthetic fixtures.
  message(
    "CDISC Pilot XPTs were not found in data-raw/ (or package 'haven' is missing).\n",
    "Using built-in synthetic data from make_synthetic_aesi_data().\n",
    "To use the public Pilot data, run from the repository root:\n",
    "  source(\"data-raw/download_cdisc_pilot.R\")\n",
    "The XPT files stay local and must not be committed."
  )
  synthetic <- tm.aesi.tte::make_synthetic_aesi_data()
  ADSL <- synthetic$ADSL
  ADAE <- synthetic$ADAE
  ADAETTE <- synthetic$ADAETTE
  demo_label <- "Synthetic"
  demo_default_outputs <- c("T1", "T2", "T3", "T4", "T5")
}

paramcds <- unique(ADAETTE$PARAMCD)
selected_paramcd <- c(intersect(c("AESI01", "AESI05"), paramcds), paramcds)[[1L]]

message(sprintf(
  "Demo data source: %s (STUDYID = %s; PARAMCD = %s)",
  demo_label,
  paste(unique(ADSL$STUDYID), collapse = ", "),
  paste(paramcds, collapse = ", ")
))

app_data <- teal.data::cdisc_data(
  ADSL = ADSL,
  ADAE = ADAE,
  ADAETTE = ADAETTE,
  code = c(
    "# ADSL / ADAE: CDISC Pilot ADaM (cdisc-org/sdtm-adam-pilot-project) or synthetic fixtures",
    "# ADAETTE: derived time-to-first-event records for non-empty AESI baskets",
    "app_data <- teal.data::cdisc_data(ADSL = ADSL, ADAE = ADAE, ADAETTE = ADAETTE)"
  )
)

candidate_group_vars <- c("Actual Treatment" = "TRT01A", "Country" = "COUNTRY", "Race" = "RACE", "Sex" = "SEX")
group_vars <- candidate_group_vars[candidate_group_vars %in% names(ADSL)]
if (length(group_vars) == 0L) group_vars <- c("Actual Treatment" = "TRT01A")

app <- teal::init(
  data = app_data,
  modules = teal::modules(
    tm_t_aesi_tte(
      label = paste0("AESI Time-to-Event (", demo_label, ")"),
      cat = aesi_category_picks(selected = selected_paramcd),
      group_vars = group_vars,
      output_tables = demo_default_outputs
    )
  )
)

shinyApp(ui = app$ui, server = app$server)
