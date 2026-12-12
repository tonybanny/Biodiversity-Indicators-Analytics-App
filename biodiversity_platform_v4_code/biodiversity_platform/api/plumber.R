# =============================================================================
# api/plumber.R — read-only REST API over the platform database
# Run from the project root:
#   Rscript -e 'plumber::pr_run(plumber::pr("api/plumber.R"), port = 8001)'
# =============================================================================
if (!file.exists("bootstrap.R") && file.exists("../bootstrap.R")) setwd("..")   # plumber runs from api/
source("bootstrap.R")
P <- init_platform()

#* @apiTitle Biodiversity Indicator Analytics Platform API
#* @apiDescription Read-only access to indicator metadata, observations and trend statistics.

#* Health check
#* @get /health
function() list(status = "ok", version = APP_VERSION, indicators = nrow(P$catalogue), started = format(P$started))

#* Indicator catalogue
#* @get /catalogue
function() as.data.frame(P$catalogue[, c("id", "name", "theme", "macro", "dpsir", "unit", "dir", "source", "url", "wdi", "sdg_series", "gbf", "sdg", "has_api", "custom")])

#* Monitored countries
#* @get /countries
function() as.data.frame(COUNTRY_REGISTRY[COUNTRY_REGISTRY$iso3 %in% P$iso3s, c("iso3", "name", "region", "megadiverse")])

#* Observations (long format)
#* @param indicator Comma-separated indicator ids (required)
#* @param country Comma-separated ISO3 codes (optional)
#* @param from First year
#* @param to Last year
#* @param modelled Include modelled placeholders (true/false, default false)
#* @param format json or csv
#* @get /data
function(indicator, country = "", from = CONFIG$year_min, to = CONFIG$year_max, modelled = "false", format = "json", res) {
  ids <- trimws(strsplit(indicator, ",")[[1]])
  iso <- if (nzchar(country)) toupper(trimws(strsplit(country, ",")[[1]])) else NULL
  d <- get_obs(P$view, ids, iso, as.integer(from):as.integer(to), tolower(modelled) %in% c("true", "1", "yes"))
  d$country <- iso3_to_name(d$iso3)
  if (tolower(format) == "csv") {
    res$setHeader("Content-Type", "text/csv")
    res$body <- paste(utils::capture.output(utils::write.csv(d, row.names = FALSE, na = "")), collapse = "\n")
    return(res)
  }
  as.data.frame(d)
}

#* Trend statistics (Mann-Kendall, Sen slope, status)
#* @param indicator Indicator id
#* @param country ISO3 code
#* @get /summary
function(indicator, country) {
  m <- ind_meta(P$catalogue, indicator)
  if (is.null(m)) return(list(error = "unknown indicator"))
  d <- get_obs(P$view, indicator, toupper(country), year_seq(), TRUE)
  s <- series_summary(d, m)
  c(list(indicator = m$name, country = iso3_to_name(toupper(country)), unit = m$unit), s[setdiff(names(s), "types")],
    list(data_types = paste(s$types, collapse = ",")))
}
