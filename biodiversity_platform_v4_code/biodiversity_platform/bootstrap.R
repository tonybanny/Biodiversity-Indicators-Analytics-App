# =============================================================================
# bootstrap.R — load the platform outside Shiny (tests, scripts, plumber API)
#   source("bootstrap.R"); P <- init_platform()
# Inside Shiny, the R/ directory is auto-sourced and app.R calls init_platform().
# Run from the project root.
# =============================================================================
local({
  files <- sort(list.files("R", pattern = "\\.R$", full.names = TRUE))
  for (f in files) sys.source(f, envir = globalenv())
})
