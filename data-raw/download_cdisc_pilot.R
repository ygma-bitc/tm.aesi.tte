# Download public CDISC Pilot ADSL / ADAE XPTs for the local demo.
#
# These files are CDISC clinical test data. Do not commit them (see .gitignore).
# Attribution: https://github.com/cdisc-org/sdtm-adam-pilot-project
# Terms of Use: https://github.com/cdisc-org/sdtm-adam-pilot-project/blob/master/README.md
#
# Usage from the repository root:
#   source("data-raw/download_cdisc_pilot.R")

dir.create("data-raw", showWarnings = FALSE)

base_url <- paste0(
  "https://raw.githubusercontent.com/cdisc-org/sdtm-adam-pilot-project/master/",
  "updated-pilot-submission-package/900172/m5/datasets/cdiscpilot01/",
  "analysis/adam/datasets"
)

files <- c("adsl.xpt", "adae.xpt")
for (nm in files) {
  dest <- file.path("data-raw", nm)
  message("Downloading ", nm, " -> ", dest)
  utils::download.file(
    url = paste(base_url, nm, sep = "/"),
    destfile = dest,
    mode = "wb",
    quiet = FALSE
  )
}

message(
  "CDISC Pilot XPTs are ready in data-raw/. ",
  "Run shiny::runApp(\"app.R\"). Do not commit the XPT files."
)
