# =============================================================================
# 06_store.R — persistence (SQLite) + in-memory indexed data view
#
# v18 held ~37k rows in a single global data frame, re-filtered it inside
# competing observers, and rebuilt the 80-indicator dataset three times at
# start-up. Now:
#   * SQLite (indexed) persists observed + user data, custom indicators,
#     countries, policies, annotations, analysis history and refresh logs;
#   * the in-memory view is split by indicator so lookups are O(1) and only
#     the requested indicator is touched (lazy access);
#   * modelled series are derived deterministically and cached on disk.
# =============================================================================

store_connect <- function(path = CONFIG$db_file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "PRAGMA journal_mode = WAL;")
  DBI::dbExecute(con, "PRAGMA synchronous = NORMAL;")
  ddl <- c(
    "CREATE TABLE IF NOT EXISTS observations (iso3 TEXT, subunit TEXT, indicator_id TEXT, year INTEGER,
       value REAL, lower REAL, upper REAL, data_type TEXT, source TEXT, dataset TEXT, retrieved TEXT)",
    "CREATE INDEX IF NOT EXISTS idx_obs ON observations (indicator_id, iso3, year)",
    "CREATE INDEX IF NOT EXISTS idx_obs_ds ON observations (dataset)",
    "CREATE TABLE IF NOT EXISTS custom_indicators (id TEXT PRIMARY KEY, json TEXT)",
    "CREATE TABLE IF NOT EXISTS custom_countries (iso3 TEXT PRIMARY KEY, added TEXT)",
    "CREATE TABLE IF NOT EXISTS datasets (dataset TEXT PRIMARY KEY, name TEXT, description TEXT,
       created TEXT, n_rows INTEGER, files TEXT, license TEXT)",
    "CREATE TABLE IF NOT EXISTS annotations (id INTEGER PRIMARY KEY AUTOINCREMENT, iso3 TEXT,
       indicator_id TEXT, year INTEGER, text TEXT, author TEXT, created TEXT)",
    "CREATE TABLE IF NOT EXISTS history (id INTEGER PRIMARY KEY AUTOINCREMENT, ts TEXT, session TEXT,
       module TEXT, action TEXT, params TEXT)",
    "CREATE TABLE IF NOT EXISTS policies_custom (id INTEGER PRIMARY KEY AUTOINCREMENT, iso3 TEXT,
       year INTEGER, title TEXT, type TEXT, scope TEXT, description TEXT, url TEXT, added TEXT)",
    "CREATE TABLE IF NOT EXISTS refresh_log (source TEXT, indicator_id TEXT, indicator TEXT, code TEXT,
       ok INTEGER, detail TEXT, fetched TEXT, seconds REAL)",
    "CREATE TABLE IF NOT EXISTS spatial_layers (layer TEXT PRIMARY KEY, name TEXT, geojson TEXT, created TEXT)",
    "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT)"
  )
  for (q in ddl) DBI::dbExecute(con, q)
  con
}

meta_get <- function(con, key, default = NA) {
  r <- DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = ?", params = list(key))
  if (nrow(r)) r$value[1] else default
}
meta_set <- function(con, key, value) {
  DBI::dbExecute(con, "INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)", params = list(key, as.character(value)))
}

store_replace_dataset <- function(con, df, dataset) {
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM observations WHERE dataset = ?", params = list(dataset))
    if (nrow(df)) DBI::dbAppendTable(con, "observations", as.data.frame(conform_obs(df)))
  })
  invisible(TRUE)
}

store_replace_observed <- function(con, df) {
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM observations WHERE data_type = 'observed'")
    if (nrow(df)) DBI::dbAppendTable(con, "observations", as.data.frame(conform_obs(df)))
  })
}

store_read_obs <- function(con, types = c("observed", "user")) {
  q <- sprintf("SELECT * FROM observations WHERE data_type IN (%s)",
               paste(sprintf("'%s'", types), collapse = ","))
  conform_obs(DBI::dbGetQuery(con, q))
}

store_custom_indicators <- function(con) {
  r <- DBI::dbGetQuery(con, "SELECT json FROM custom_indicators")
  if (!nrow(r)) return(CATALOGUE_CORE[0, ])
  rows <- lapply(r$json, function(j) safely({
    x <- jsonlite::unserializeJSON(j)
    x <- lapply(x, function(v) if (is.null(v) || !length(v)) NA else v[1])
    tibble::as_tibble(x)
  }, label = "custom indicator"))
  out <- dplyr::bind_rows(Filter(Negate(is.null), rows))
  if (!nrow(out)) return(CATALOGUE_CORE[0, ])
  # enforce catalogue column types
  for (nm in intersect(names(CATALOGUE_CORE), names(out))) {
    cls <- class(CATALOGUE_CORE[[nm]])[1]
    out[[nm]] <- switch(cls, numeric = as.numeric(out[[nm]]), integer = as.integer(out[[nm]]),
                        logical = as.logical(out[[nm]]), character = as.character(out[[nm]]), out[[nm]])
  }
  out
}

store_add_custom_indicator <- function(con, meta) {
  DBI::dbExecute(con, "INSERT OR REPLACE INTO custom_indicators (id, json) VALUES (?, ?)",
                 params = list(meta$id, as.character(jsonlite::serializeJSON(as.list(meta)))))
}

store_log_history <- function(con, session, module, action, params = list()) {
  safely(DBI::dbExecute(con, "INSERT INTO history (ts, session, module, action, params) VALUES (?,?,?,?,?)",
                        params = list(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), session, module, action,
                                      as.character(jsonlite::toJSON(params, auto_unbox = TRUE, null = "null")))),
         label = "history")
}

# ---------------------------------------------------------------------------
# Data view: combine sources with explicit precedence and NO splicing.
# For each (country, indicator): user > live API > data library > modelled.
# (The library is real data — dataset "library:*" — ranked below a fresh live
# API pull of the same series so refreshes always win.) A modelled series
# is only used when no observation exists for that country-indicator, so
# real and synthetic years are never stitched into one line (v18 did this
# with distinct(.keep_all = TRUE)).
# ---------------------------------------------------------------------------
build_view <- function(observed, modelled, user = NULL, catalogue, library = NULL) {
  parts <- list(user, observed, library, modelled)
  parts <- parts[!vapply(parts, is.null, logical(1))]
  all <- dplyr::bind_rows(lapply(parts, conform_obs))
  if (!nrow(all)) return(list(by_ind = list(), catalogue = catalogue, n = 0))
  rank <- c(user = 1L, observed = 2L, imputed = 2L, modelled = 4L)
  all$rank <- rank[all$data_type]
  all$rank[all$data_type == "observed" & startsWith(dplyr::coalesce(all$dataset, ""), "library:")] <- 3L
  all$subkey <- ifelse(is.na(all$subunit), "", all$subunit)
  best <- all |>
    dplyr::group_by(indicator_id, iso3, subkey) |>
    dplyr::mutate(keep = rank == min(rank)) |>
    dplyr::ungroup() |>
    dplyr::filter(keep) |>
    dplyr::distinct(indicator_id, iso3, subkey, year, .keep_all = TRUE) |>
    dplyr::select(-rank, -keep, -subkey) |>
    dplyr::arrange(indicator_id, iso3, year)
  list(by_ind = split(best, best$indicator_id), catalogue = catalogue, n = nrow(best))
}

# Retrieve observations from a view -------------------------------------------
get_obs <- function(view, ids, iso3s = NULL, years = NULL, include_modelled = TRUE,
                    subnational = FALSE) {
  ids <- intersect(ids, names(view$by_ind))
  if (!length(ids)) return(empty_obs())
  d <- dplyr::bind_rows(view$by_ind[ids])
  if (!is.null(iso3s)) d <- d[d$iso3 %in% iso3s, ]
  if (!is.null(years)) d <- d[d$year >= min(years) & d$year <= max(years), ]
  if (!include_modelled) d <- d[d$data_type != "modelled", ]
  d <- if (subnational) d[!is.na(d$subunit), ] else d[is.na(d$subunit), ]
  d
}

# Which indicators have data for a country (for filtering pickers)
available_ids <- function(view, iso3 = NULL, include_modelled = TRUE) {
  ids <- names(view$by_ind)
  if (is.null(iso3) && include_modelled) return(ids)
  keep <- vapply(ids, function(i) {
    d <- view$by_ind[[i]]
    if (!is.null(iso3)) d <- d[d$iso3 %in% iso3, ]
    if (!include_modelled) d <- d[d$data_type != "modelled", ]
    nrow(d) > 0
  }, logical(1))
  ids[keep]
}

# Provenance summary for About/Home/Data Hub
view_provenance <- function(view) {
  if (!length(view$by_ind)) return(tibble::tibble())
  dplyr::bind_rows(lapply(view$by_ind, function(d)
    dplyr::count(d, indicator_id, data_type))) |>
    dplyr::group_by(data_type) |>
    dplyr::summarise(indicators = dplyr::n_distinct(indicator_id), observations = sum(n), .groups = "drop")
}

# ---------------------------------------------------------------------------
# Platform initialisation (called once per R process from global.R)
# ---------------------------------------------------------------------------
init_platform <- function() {
  con <- store_connect()
  custom_iso <- DBI::dbGetQuery(con, "SELECT iso3 FROM custom_countries")$iso3
  iso3s <- unique(c(DEFAULT_ISO3, custom_iso, "WLD"))
  catalogue <- finalize_catalogue(dplyr::bind_rows(CATALOGUE_CORE, store_custom_indicators(con)))

  # Live data: first-run fetch or stale-cache notice
  last <- meta_get(con, "observed_refreshed", NA)
  n_obs <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM observations WHERE data_type = 'observed'")$n
  last_try <- suppressWarnings(as.POSIXct(meta_get(con, "observed_last_attempt", NA)))
  recently_tried <- !is.na(last_try) && difftime(Sys.time(), last_try, units = "hours") < 24
  if ((is.na(last) || n_obs == 0) && CONFIG$auto_fetch_first_run && !recently_tried) {
    meta_set(con, "observed_last_attempt", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
    msg("First run: retrieving live data from World Bank, UN SDG and GBIF APIs (cached afterwards)...")
    res <- refresh_observed(catalogue, iso3s, progress = function(p, lab) if (round(p * 100) %% 10 == 0) msg(sprintf("  %3.0f%%  %s", p * 100, lab)))
    if (nrow(res$data)) {
      store_replace_observed(con, res$data)
      meta_set(con, "observed_refreshed", format(Sys.time(), "%Y-%m-%d %H:%M"))
    }
    DBI::dbExecute(con, "DELETE FROM refresh_log")
    DBI::dbAppendTable(con, "refresh_log", as.data.frame(dplyr::mutate(res$log, ok = as.integer(ok))))
    msg(sprintf("Live data: %d observations retrieved (%d/%d requests succeeded).",
                nrow(res$data), sum(res$log$ok), nrow(res$log)))
  }

  observed_user <- store_read_obs(con, c("observed", "user"))
  modelled <- if (CONFIG$generate_modelled) cached_modelled(catalogue, iso3s) else NULL
  library <- load_library(iso3s)
  view <- build_view(observed_user[observed_user$data_type == "observed", ], modelled,
                     observed_user[observed_user$data_type == "user", ], catalogue, library)
  list(con = con, catalogue = catalogue, iso3s = iso3s, view = view, modelled = modelled,
       library = library, observed_user = observed_user, started = Sys.time())
}

cached_modelled <- function(catalogue, iso3s) {
  key <- hash_seed(paste(sort(iso3s), collapse = ","), paste(catalogue$id[!catalogue$custom], collapse = ","),
                   CONFIG$modelled_seed, APP_VERSION, CONFIG$year_max)
  f <- file.path(CONFIG$cache_dir, sprintf("modelled_%s.rds", key))
  if (file.exists(f)) return(readRDS(f))
  t0 <- Sys.time()
  m <- generate_modelled(catalogue, iso3s)
  saveRDS(m, f)
  msg(sprintf("Modelled series generated: %d rows in %.1fs", nrow(m), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  m
}

# Rebuild the view after user changes (uploads, refresh, new countries)
rebuild_platform_view <- function(P) {
  P$catalogue <- finalize_catalogue(dplyr::bind_rows(CATALOGUE_CORE, store_custom_indicators(P$con)))
  custom_iso <- DBI::dbGetQuery(P$con, "SELECT iso3 FROM custom_countries")$iso3
  P$iso3s <- unique(c(DEFAULT_ISO3, custom_iso, "WLD"))
  if (CONFIG$generate_modelled) P$modelled <- cached_modelled(P$catalogue, P$iso3s)
  P$observed_user <- store_read_obs(P$con, c("observed", "user"))
  P$library <- load_library(P$iso3s)
  P$view <- build_view(P$observed_user[P$observed_user$data_type == "observed", ], P$modelled,
                       P$observed_user[P$observed_user$data_type == "user", ], P$catalogue, P$library)
  P
}
