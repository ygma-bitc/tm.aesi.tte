find_pilot_xpt <- function(filename) {
  candidates <- c(
    file.path("data-raw", filename),
    file.path("..", "..", "data-raw", filename),
    file.path("..", "data-raw", filename)
  )
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0L) {
    return(NULL)
  }
  existing[[1L]]
}

test_that("CDISC Pilot XPTs prepare AESI flags and ADAETTE baskets", {
  skip_if_not_installed("haven")
  adsl_path <- find_pilot_xpt("adsl.xpt")
  adae_path <- find_pilot_xpt("adae.xpt")
  skip_if(is.null(adsl_path) || is.null(adae_path), "CDISC Pilot XPTs are not present in data-raw/")

  adsl <- tm.aesi.tte:::standardize_adsl(haven::read_xpt(adsl_path))
  adae <- tm.aesi.tte:::standardize_adae(haven::read_xpt(adae_path), adsl)
  adaette <- tm.aesi.tte:::derive_mock_adaette(adsl, adae)

  expect_true(nrow(adsl) > 0L)
  expect_true(nrow(adae) > 0L)
  expect_true(all(c("AESI01FL", "AESI03FL", "AESI04FL", "AESI05FL") %in% names(adae)))
  expect_true(any(toupper(trimws(as.character(adae$AESI05FL))) == "Y"))
  expect_true(any(toupper(trimws(as.character(adae$AESI03FL))) == "Y"))
  expect_true(all(c("AESI01", "AESI05") %in% adaette$PARAMCD))
  expect_true(any(c("AESI03", "AESI04") %in% adaette$PARAMCD))
  expect_true(any(adaette$PARAMCD == "AESI01" & adaette$CNSR == 0L))
})
