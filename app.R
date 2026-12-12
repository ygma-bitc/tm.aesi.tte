# Convenience wrapper for local development.
# The installable demo lives at inst/examples/app.R.
#
# Usage from the repository root:
#   shiny::runApp("app.R")

demo_app <- file.path("inst", "examples", "app.R")

if (file.exists(demo_app)) {
  if (requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(quiet = TRUE)
  } else if (!requireNamespace("tm.aesi.tte", quietly = TRUE)) {
    stop("Install the package or install pkgload and run from the repository root.", call. = FALSE)
  }
  target_app <- demo_app
} else {
  if (!requireNamespace("tm.aesi.tte", quietly = TRUE)) {
    stop("Package tm.aesi.tte is not installed.", call. = FALSE)
  }
  target_app <- system.file("examples", "app.R", package = "tm.aesi.tte")
}

shiny::runApp(target_app, launch.browser = TRUE)
