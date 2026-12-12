# =============================================================================
# 00_packages.R — dependency check (fails fast with an actionable message)
# v18 loaded 27 packages (several twice), some never used, and assumed
# 'bsicons' was installed without loading it.
# =============================================================================

REQUIRED_PKGS <- c("shiny", "bslib", "htmltools", "dplyr", "tidyr", "tibble", "stringr", "purrr",
                   "readr", "readxl", "jsonlite", "httr", "plotly", "leaflet", "DT", "sf",
                   "countrycode", "DBI", "RSQLite", "forecast", "mgcv", "ggplot2", "scales")
OPTIONAL_PKGS <- c(
  rnaturalearthdata = "country boundaries for maps",
  strucchange = "structural break detection",
  nlme = "AR(1) errors in interrupted time-series",
  cluster = "silhouette-optimised clustering",
  tseries = "ADF / KPSS stationarity tests",
  shinyjs = "UI conveniences (reset inputs, toggles)",
  shinycssloaders = "loading spinners",
  rmarkdown = "report generation", knitr = "report generation", kableExtra = "report tables",
  writexl = "Excel export", zip = "bundled exports", terra = "raster / NetCDF uploads",
  tinytex = "PDF reports"
)

local({
  missing <- REQUIRED_PKGS[!vapply(REQUIRED_PKGS, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing required packages: ", paste(missing, collapse = ", "),
         "\nInstall with: install.packages(c(", paste0('"', missing, '"', collapse = ", "), "))",
         "\nor run: Rscript scripts/install_packages.R", call. = FALSE)
  }
  opt_missing <- names(OPTIONAL_PKGS)[!vapply(names(OPTIONAL_PKGS), requireNamespace, logical(1), quietly = TRUE)]
  if (length(opt_missing)) {
    message("Optional packages not installed (features degrade gracefully): ",
            paste(sprintf("%s [%s]", opt_missing, OPTIONAL_PKGS[opt_missing]), collapse = "; "))
  }
})

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr, warn.conflicts = FALSE)
  library(plotly, warn.conflicts = FALSE)
  library(leaflet)
})
