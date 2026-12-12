# tm.aesi.tte 0.1.0

* Initial open-source release of `tm_t_aesi_tte()`, a 'teal' module for
  treatment-emergent adverse event (TEAE) and adverse event of special interest
  (AESI) time-to-event summary tables (T1–T5) built with 'rtables'.
* Category selection uses `teal.picks` (`aesi_category_picks()`) with
  `picks_srv(..., clip_fixed = TRUE)` so the collapsed badge omits the fixed
  dataset name while keeping `PARAMCD` and full hover tooltip context.
  `prep_aesi_tte_data()` and `build_aesi_tte_table()` are exported.
* Configurable ADAE variables default to standard CDISC names (`AEOUT`,
  `AECONTRT`, `AEDUR_MON` with day-based `ADURN` fallback). Missing variables
  or missing category flags (such as `AESI05FL`) render affected sections as
  "Not available" with a footer note instead of failing. Preferred-term
  matching is exact.
* Optional T3 arm comparison reports a Cox proportional hazards ratio with a
  Wald 95% confidence interval and a log-rank p-value (`survival`). Non-estimable
  results are shown as `NE`.
* Includes synthetic data helpers (`make_synthetic_aesi_data()`) and a demo app
  compatible with public CDISC Pilot ADaM datasets.
