# =============================================================================
# 05_sources.R — live data connectors with timeouts, caching and fallbacks
#
# v18 called WDI() directly for 7 indicators (any network error crashed the
# app at start-up), queried indicator codes that do not exist in WDI
# (ER.RLI), used wrong codes for the label (ER.MRN.PTMR.ZS — marine protected
# areas — was shown as "Wetland Extent"; EN.MAM.THRD.NO — threatened mammals —
# as "Species Richness") and matched on country *names*. This module calls the
# public APIs directly, keys everything on ISO3, never throws, and records
# a status line per request so the Data Hub can show what was retrieved.
# =============================================================================

.http_get_json <- function(url, query = list()) {
  resp <- httr::GET(url, query = query, httr::timeout(CONFIG$http_timeout),
                    httr::user_agent(paste0(APP_SHORT, "/", APP_VERSION, " (R)")))
  if (httr::http_error(resp)) stop("HTTP ", httr::status_code(resp))
  jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"), simplifyVector = TRUE)
}

# ---- World Bank WDI (API v2) -----------------------------------------------
fetch_wdi <- function(code, iso3s, years = year_seq()) {
  iso3s <- setdiff(iso3s, "WLD")
  chunks <- split(iso3s, ceiling(seq_along(iso3s) / 50))
  out <- lapply(chunks, function(ch) {
    url <- sprintf("https://api.worldbank.org/v2/country/%s/indicator/%s",
                   paste(ch, collapse = ";"), code)
    js <- .http_get_json(url, list(format = "json", date = paste0(min(years), ":", max(years)),
                                   per_page = 20000))
    if (length(js) < 2 || is.null(js[[2]]) || !is.data.frame(js[[2]])) {
      stop("no data returned (indicator retired or unknown)")
    }
    d <- js[[2]]
    tibble::tibble(iso3 = d$countryiso3code, year = as.integer(d$date), value = as.numeric(d$value))
  })
  dplyr::bind_rows(out) |> dplyr::filter(!is.na(value), iso3 %in% iso3s)
}

# ---- UN SDG Global Database ---------------------------------------------------
fetch_sdg <- function(series, iso3s, years = year_seq()) {
  m49 <- COUNTRY_REGISTRY$m49[match(setdiff(iso3s, "WLD"), COUNTRY_REGISTRY$iso3)]
  m49 <- stats::na.omit(m49)
  q <- c(list(seriesCode = series, timePeriodStart = min(years), timePeriodEnd = max(years),
              pageSize = 50000), stats::setNames(as.list(m49), rep("areaCode", length(m49))))
  js <- .http_get_json("https://unstats.un.org/sdgapi/v1/sdg/Series/Data", q)
  d <- js$data
  if (is.null(d) || !NROW(d)) stop("no data returned")
  iso <- COUNTRY_REGISTRY$iso3[match(as.integer(d$geoAreaCode), COUNTRY_REGISTRY$m49)]
  tibble::tibble(iso3 = iso, year = as.integer(d$timePeriodStart),
                 value = suppressWarnings(as.numeric(d$value))) |>
    dplyr::filter(!is.na(iso3), !is.na(value)) |>
    dplyr::group_by(iso3, year) |>
    dplyr::summarise(value = mean(value), .groups = "drop")
}

# ---- GBIF occurrence counts per event year ------------------------------------
fetch_gbif_records <- function(iso3s, years = year_seq()) {
  iso2 <- COUNTRY_REGISTRY$iso2[match(setdiff(iso3s, "WLD"), COUNTRY_REGISTRY$iso3)]
  res <- lapply(stats::na.omit(iso2), function(cc) {
    js <- .http_get_json("https://api.gbif.org/v1/occurrence/search",
                         list(country = cc, limit = 0, facet = "year", facetLimit = 400))
    cnt <- js$facets$counts[[1]]
    if (is.null(cnt) || !NROW(cnt)) return(NULL)
    tibble::tibble(iso3 = COUNTRY_REGISTRY$iso3[match(cc, COUNTRY_REGISTRY$iso2)],
                   year = as.integer(cnt$name), value = as.numeric(cnt$count))
  })
  dplyr::bind_rows(res) |> dplyr::filter(year %in% years)
}

# ---- Orchestrator -------------------------------------------------------------
# Returns list(data = observations tibble, log = status tibble)
refresh_observed <- function(catalogue, iso3s, years = year_seq(), progress = NULL,
                             sources = c("wdi", "sdg", "gbif")) {
  api <- catalogue[catalogue$has_api & catalogue$scale == "national" & !catalogue$custom, ]
  jobs <- list()
  if ("wdi" %in% sources) for (i in which(!is.na(api$wdi))) jobs[[length(jobs) + 1]] <- list(type = "wdi", row = api[i, ])
  if ("sdg" %in% sources) for (i in which(!is.na(api$sdg_series))) jobs[[length(jobs) + 1]] <- list(type = "sdg", row = api[i, ])
  if ("gbif" %in% sources && "gbif_records" %in% api$id) jobs[[length(jobs) + 1]] <- list(type = "gbif", row = api[api$id == "gbif_records", ])

  stamp <- format(Sys.time(), "%Y-%m-%d %H:%M")
  logs <- list(); datas <- list()
  consecutive_fail <- 0
  for (k in seq_along(jobs)) {
    j <- jobs[[k]]; meta <- j$row
    if (!is.null(progress)) progress(k / length(jobs), meta$name)
    t0 <- Sys.time()
    res <- tryCatch({
      d <- switch(j$type,
        wdi = tryCatch(fetch_wdi(meta$wdi, iso3s, years),
                       error = function(e) if (!is.na(meta$wdi_alt)) fetch_wdi(meta$wdi_alt, iso3s, years) else stop(e)),
        sdg = fetch_sdg(meta$sdg_series, iso3s, years),
        gbif = fetch_gbif_records(iso3s, years))
      list(ok = TRUE, d = d, msg = sprintf("%d observations", nrow(d)))
    }, error = function(e) list(ok = FALSE, d = NULL, msg = conditionMessage(e)))
    code <- switch(j$type, wdi = meta$wdi, sdg = meta$sdg_series, gbif = "occurrence/search")
    logs[[k]] <- tibble::tibble(source = toupper(j$type), indicator_id = meta$id, indicator = meta$name,
                                code = code, ok = res$ok, detail = res$msg, fetched = stamp,
                                seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
    if (res$ok && NROW(res$d)) {
      d <- res$d
      d$indicator_id <- meta$id; d$data_type <- "observed"; d$source <- meta$source
      d$dataset <- paste0("api-", j$type); d$retrieved <- stamp
      d$value <- clamp(d$value, meta$min_b, meta$max_b)
      datas[[length(datas) + 1]] <- d
      consecutive_fail <- 0
    } else {
      consecutive_fail <- consecutive_fail + 1
    }
    # If the first several requests fail we are almost certainly offline: stop early
    if (consecutive_fail >= 4 && k == consecutive_fail) {
      msg("Live sources unreachable — skipping remaining requests (working offline).")
      logs[[k + 1]] <- tibble::tibble(source = "ALL", indicator_id = NA, indicator = "Remaining requests",
                                      code = NA, ok = FALSE, detail = "skipped: network unreachable",
                                      fetched = stamp, seconds = 0)
      break
    }
  }
  list(data = conform_obs(dplyr::bind_rows(datas)), log = dplyr::bind_rows(logs))
}

# ---- OpenAlex literature lookup (for indicator metadata panels) ---------------
fetch_literature <- function(query, n = 5) {
  safely({
    js <- .http_get_json("https://api.openalex.org/works",
                         list(search = query, `per-page` = n, sort = "cited_by_count:desc",
                              select = "display_name,publication_year,doi,cited_by_count,primary_location"))
    r <- js$results
    if (is.null(r) || !NROW(r)) return(NULL)
    venue <- tryCatch(r$primary_location$source$display_name, error = function(e) rep(NA, NROW(r)))
    tibble::tibble(title = r$display_name, year = r$publication_year,
                   venue = venue %||% NA_character_, cited_by = r$cited_by_count,
                   doi = r$doi)
  }, default = NULL, label = "OpenAlex")
}
