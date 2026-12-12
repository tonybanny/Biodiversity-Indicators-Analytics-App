# Install all packages used by the platform (run once).
required <- c("shiny", "bslib", "htmltools", "dplyr", "tidyr", "tibble", "stringr", "purrr", "readr", "readxl",
              "jsonlite", "httr", "plotly", "leaflet", "DT", "sf", "countrycode", "DBI", "RSQLite",
              "forecast", "mgcv", "ggplot2", "scales")
optional <- c("rnaturalearthdata", "strucchange", "nlme", "cluster", "tseries", "sandwich", "shinyjs", "shinycssloaders",
              "rmarkdown", "knitr", "kableExtra", "writexl", "zip", "terra", "ncdf4", "commonmark", "viridisLite",
              "testthat", "plumber", "tinytex")
pkgs <- c(required, optional)
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
message("All set. For PDF reports also run: tinytex::install_tinytex()")
