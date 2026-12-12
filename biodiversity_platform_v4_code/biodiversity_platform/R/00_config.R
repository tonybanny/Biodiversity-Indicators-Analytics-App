# =============================================================================
# 00_config.R — platform-wide configuration
# Every tunable lives here (or in an environment variable) instead of being
# scattered through the code as it was in v18.
# =============================================================================

APP_NAME    <- "Biodiversity Indicator Analytics Platform"
APP_SHORT   <- "Biodiversity Indicator Analytics Platform"
APP_VERSION <- "4.0.0"
APP_ROOT    <- normalizePath(".", winslash = "/")

env_or <- function(var, default) {
  v <- Sys.getenv(var, unset = "")
  if (identical(v, "")) default else v
}
env_flag <- function(var, default = FALSE) {
  v <- tolower(Sys.getenv(var, unset = ""))
  if (identical(v, "")) return(default)
  v %in% c("1", "true", "yes", "y", "on")
}

CONFIG <- list(
  # ---- paths ---------------------------------------------------------------
  data_dir      = env_or("BIODIV_DATA_DIR", "data"),
  db_file       = env_or("BIODIV_DB", file.path(env_or("BIODIV_DATA_DIR", "data"), "platform.sqlite")),
  cache_dir     = file.path(env_or("BIODIV_DATA_DIR", "data"), "cache"),
  report_dir    = file.path(tempdir(), "biodiv_reports"),

  # ---- temporal scope --------------------------------------------------------
  year_min      = as.integer(env_or("BIODIV_YEAR_MIN", "1990")),
  year_max      = as.integer(env_or("BIODIV_YEAR_MAX", "2025")),

  # ---- live data -------------------------------------------------------------
  # Fetch World Bank / UN SDG / GBIF data the first time the app starts with
  # an empty cache. Cached data are re-used for `cache_days` days.
  auto_fetch_first_run = env_flag("BIODIV_AUTO_FETCH", TRUE),
  cache_days    = as.numeric(env_or("BIODIV_CACHE_DAYS", "30")),
  http_timeout  = as.numeric(env_or("BIODIV_HTTP_TIMEOUT", "25")),

  # ---- modelled (illustrative) data -----------------------------------------
  # Indicators without an open API are filled with deterministic, clearly
  # flagged *modelled* series so the analytical workflow can be demonstrated.
  # They are never silently mixed with observations of the same series.
  generate_modelled = env_flag("BIODIV_MODELLED", FALSE),   # v4: real data only (set true for illustrative teaching data)
  # Real-data library shipped in inst/extdata/library (see data-raw/build_data_library.R)
  use_library       = env_flag("BIODIV_LIBRARY", TRUE),
  modelled_seed     = 20240601L,

  # ---- AI assistant ----------------------------------------------------------
  ai_provider   = env_or("BIODIV_AI_PROVIDER", "auto"),   # auto | anthropic | openai | offline
  ai_model_anthropic = env_or("BIODIV_AI_MODEL", "claude-sonnet-5-5"),
  ai_model_openai    = env_or("BIODIV_OPENAI_MODEL", "gpt-4o-mini"),
  ai_base_url_openai = env_or("BIODIV_OPENAI_BASE_URL", "https://api.openai.com/v1"),
  ai_max_tokens = as.integer(env_or("BIODIV_AI_MAX_TOKENS", "1200")),

  # ---- misc ------------------------------------------------------------------
  contact       = env_or("BIODIV_CONTACT", "biodiversity-platform@example.org"),
  max_upload_mb = as.numeric(env_or("BIODIV_MAX_UPLOAD_MB", "200"))
)

options(
  shiny.maxRequestSize = CONFIG$max_upload_mb * 1024^2,
  dplyr.summarise.inform = FALSE,
  readr.show_col_types = FALSE,
  timeout = max(60, getOption("timeout"))
)

dir.create(CONFIG$data_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(CONFIG$cache_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(CONFIG$report_dir, showWarnings = FALSE, recursive = TRUE)
