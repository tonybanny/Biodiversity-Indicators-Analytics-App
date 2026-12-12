# Refresh live data from the World Bank, UN SDG and GBIF APIs (run from the project root).
# Schedule weekly on a server, e.g. cron:  0 3 * * 1  cd /srv/biodiv && Rscript scripts/refresh_data.R
source("bootstrap.R")
con <- store_connect()
catalogue <- dplyr::bind_rows(CATALOGUE_CORE, store_custom_indicators(con))
iso3s <- unique(c(DEFAULT_ISO3, DBI::dbGetQuery(con, "SELECT iso3 FROM custom_countries")$iso3))
res <- refresh_observed(catalogue, iso3s, progress = function(p, lab) message(sprintf("%3.0f%%  %s", p * 100, lab)))
if (nrow(res$data)) {
  store_replace_observed(con, res$data)
  meta_set(con, "observed_refreshed", format(Sys.time(), "%Y-%m-%d %H:%M"))
}
DBI::dbExecute(con, "DELETE FROM refresh_log")
DBI::dbAppendTable(con, "refresh_log", as.data.frame(dplyr::mutate(res$log, ok = as.integer(ok))))
message(sprintf("Done: %d observations; %d/%d requests succeeded.", nrow(res$data), sum(res$log$ok), nrow(res$log)))
print(res$log[!res$log$ok, c("source", "indicator", "code", "detail")], n = 50)
DBI::dbDisconnect(con)
