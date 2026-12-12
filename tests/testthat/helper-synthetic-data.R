# Shared synthetic fixtures for unit tests (no real patient data).

# `variable_set = "standard"`: AEOUT / AECONTRT / ADURN (CDISC-style).
# `variable_set = "custom"`:   AE_OUTCOME / AE_OUTCOME_DETAIL / AE_TRT_FL / AEDUR_MON.
synthetic_aesi_fixture <- function(seed = 1L, variable_set = "standard") {
  make_synthetic_aesi_data(seed = seed, variable_set = variable_set)
}

# Prepare the data for one PARAMCD, forwarding extra arguments to the preparation step.
prep_fixture <- function(data, paramcd = "AESI01", ...) {
  tm.aesi.tte:::prep_aesi_tte_data(
    adsl = data$ADSL,
    adae = data$ADAE,
    adaette = data$ADAETTE,
    paramcd = paramcd,
    arm_var = "TRT01A",
    ...
  )
}

# Printed table body (header and footer notes excluded) as a character vector.
table_lines <- function(tbl) {
  suppressMessages(capture.output(print(tbl)))
}

# Runs `code` inside the module server using a synthetic `teal_data` object.
# `...` are forwarded to `tm_t_aesi_tte()`.
run_module_server <- function(code, adae_modifier = identity, variable_set = "standard", inputs = list(), ...) {
  skip_if_not_installed("teal.data")

  d <- make_synthetic_aesi_data(variable_set = variable_set)
  d$ADAE <- adae_modifier(d$ADAE)
  td <- teal.data::teal_data(ADSL = d$ADSL, ADAE = d$ADAE, ADAETTE = d$ADAETTE)

  cat_arg <- aesi_category_picks(choices = c("AESI01", "AESI05"), selected = "AESI01")
  mod <- tm_t_aesi_tte(label = "AESI Demo", cat = cat_arg, ...)

  shiny::testServer(
    tm.aesi.tte:::srv_t_aesi_tte,
    args = c(mod$server_args, list(data = shiny::reactive(td))),
    expr = {
      do.call(session$setInputs, c(
        list(
          group_var = "TRT01A",
          show_total = TRUE,
          output_tables = c("T1", "T2", "T3", "T4", "T5"),
          t4_trt_filter = c("With Treatment", "Without Treatment")
        ),
        inputs
      ))
      session$flushReact()
      eval(code)
    }
  )
}
