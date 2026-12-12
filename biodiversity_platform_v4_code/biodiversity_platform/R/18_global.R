# =============================================================================
# 18_global.R — global trends and spatial analytics (engine)
#
# Works on the full data library (≈250 countries), not only the countries
# loaded in the session, overlaid with the session's user uploads and live
# refreshes (same precedence as everywhere else: user > live > library).
#
#   global_panel()        country-year panel for one indicator
#   global_aggregate()    world aggregates per year: median/IQR, mean,
#                         population- or area-weighted mean; optional
#                         balanced panel to avoid composition bias
#   regional_aggregate()  the same by region
#   trend_classes()       per-country Mann-Kendall / Sen trend, classified as
#                         improving / deteriorating / no significant trend
#   change_between()      level change between two years (nearest obs.)
#   knn_weights(), morans_i(), local_moran()  spatial autocorrelation with
#                         permutation inference (no extra packages needed)
#   latitude_gradient()   value vs absolute latitude (Spearman + LOESS)
#   concentration()       Gini coefficient and top-decile share
# =============================================================================

GLOBAL_EXCLUDE <- c("WLD")

# Indicators with any real (non-modelled) data in the library or the session
global_indicator_ids <- function(P) {
  lib <- unique(load_library_all()$indicator_id)
  ses <- names(Filter(function(d) any(d$data_type %in% c("observed", "user")), P$view$by_ind))
  intersect(P$catalogue$id, union(lib, ses))
}

global_panel <- function(P, id, years = NULL) {
  lib <- load_library_all(); lib <- lib[lib$indicator_id == id, ]
  ses <- if (id %in% names(P$view$by_ind)) P$view$by_ind[[id]] else empty_obs()
  ses <- ses[ses$data_type %in% c("observed", "user") & is.na(ses$subunit), ]
  # session data (user / live / library rows already resolved) replace library rows for those countries
  lib <- lib[!lib$iso3 %in% unique(ses$iso3), ]
  d <- dplyr::bind_rows(ses, lib)
  if (!is.null(years)) d <- d[d$year >= min(years) & d$year <= max(years), ]
  d <- d[is.finite(d$value), c("iso3", "year", "value", "lower", "upper", "data_type", "dataset", "source")]
  d$name <- iso3_to_name(d$iso3)
  reg <- COUNTRY_REGISTRY[match(d$iso3, COUNTRY_REGISTRY$iso3), ]
  d$region <- reg$region; d$continent <- reg$continent; d$wb_region <- reg$wb_region
  d[order(d$iso3, d$year), ]
}

# Weights (population or land area) for each country-year, nearest year within 5
weights_for <- function(panel, by = c("none", "pop", "land_area")) {
  by <- match.arg(by)
  if (by == "none" || !nrow(panel)) return(rep(1, nrow(panel)))
  w <- load_library_all(); w <- w[w$indicator_id == by, c("iso3", "year", "value")]
  if (!nrow(w)) return(rep(NA_real_, nrow(panel)))
  out <- rep(NA_real_, nrow(panel))
  sp <- split(w, w$iso3)
  for (i in seq_len(nrow(panel))) {
    s <- sp[[panel$iso3[i]]]
    if (is.null(s)) next
    k <- which.min(abs(s$year - panel$year[i]))
    if (abs(s$year[k] - panel$year[i]) <= 5) out[i] <- s$value[k]
  }
  out
}

# Countries observed in at least `share` of the years spanned by the panel
balanced_countries <- function(panel, share = 0.8) {
  yrs <- sort(unique(panel$year))
  if (length(yrs) < 2) return(unique(panel$iso3))
  cnt <- table(panel$iso3[panel$year %in% yrs])
  names(cnt)[cnt >= share * length(yrs)]
}

global_aggregate <- function(panel, weight_by = "none", balanced = FALSE, share = 0.8) {
  d <- panel[!panel$iso3 %in% GLOBAL_EXCLUDE, ]
  if (!nrow(d)) return(tibble::tibble())
  if (balanced) d <- d[d$iso3 %in% balanced_countries(d, share), ]
  d$w <- weights_for(d, weight_by)
  d |> dplyr::group_by(year) |>
    dplyr::summarise(n = dplyr::n(), median = stats::median(value), q25 = stats::quantile(value, 0.25), q75 = stats::quantile(value, 0.75),
                     q10 = stats::quantile(value, 0.10), q90 = stats::quantile(value, 0.90), mean = mean(value),
                     wmean = if (all(is.na(w))) NA_real_ else stats::weighted.mean(value[!is.na(w)], w[!is.na(w)]),
                     wcover = mean(!is.na(w)), min = min(value), max = max(value), .groups = "drop")
}

regional_aggregate <- function(panel, group = c("region", "continent", "wb_region"), stat = c("median", "mean"), balanced = FALSE) {
  group <- match.arg(group); stat <- match.arg(stat)
  d <- panel[!panel$iso3 %in% GLOBAL_EXCLUDE & !is.na(panel[[group]]), ]
  if (balanced) d <- d[d$iso3 %in% balanced_countries(d), ]
  if (!nrow(d)) return(tibble::tibble())
  d$grp <- d[[group]]
  d |> dplyr::group_by(grp, year) |>
    dplyr::summarise(n = dplyr::n(), value = if (stat == "median") stats::median(value) else mean(value), .groups = "drop")
}

# Per-country trend classification over a window, respecting indicator direction
trend_classes <- function(panel, dir = 1, years = NULL, alpha = 0.05, min_n = 4) {
  d <- panel[!panel$iso3 %in% GLOBAL_EXCLUDE, ]
  if (!is.null(years)) d <- d[d$year >= min(years) & d$year <= max(years), ]
  sp <- split(d, d$iso3)
  out <- lapply(sp, function(s) {
    if (nrow(s) < min_n) return(NULL)
    mk <- mann_kendall(s$year, s$value)
    rel <- if (is.finite(mk$slope) && mean(abs(s$value)) > 0) 100 * mk$slope / mean(abs(s$value)) else NA_real_
    tibble::tibble(iso3 = s$iso3[1], name = s$name[1], region = s$region[1], n = nrow(s),
                   first = min(s$year), last = max(s$year), slope = mk$slope, rel_slope = rel, p = mk$p, tau = mk$tau)
  })
  out <- dplyr::bind_rows(out)
  if (!nrow(out)) return(out)
  dd <- if (is.na(dir) || dir == 0) 1 else dir
  out$class <- dplyr::case_when(
    is.na(out$p) ~ "Insufficient data",
    out$p >= alpha ~ "No significant trend",
    sign(out$slope) == sign(dd) ~ "Improving",
    TRUE ~ "Deteriorating")
  if (is.na(dir) || dir == 0) out$class <- dplyr::recode(out$class, Improving = "Increasing", Deteriorating = "Decreasing")
  out
}

# Values at two years (nearest observation within tolerance) and the change
change_between <- function(panel, y1, y2, tolerance = 3) {
  d <- panel[!panel$iso3 %in% GLOBAL_EXCLUDE, ]
  pick_at <- function(y) d |> dplyr::filter(abs(year - y) <= tolerance) |> dplyr::group_by(iso3) |>
    dplyr::slice_min(abs(year - y), n = 1, with_ties = FALSE) |> dplyr::ungroup() |> dplyr::select(iso3, year, value)
  a <- pick_at(y1); b <- pick_at(y2)
  j <- dplyr::inner_join(a, b, by = "iso3", suffix = c("_1", "_2"))
  j <- j[j$year_2 > j$year_1, ]
  j$change <- j$value_2 - j$value_1
  j$pct_change <- ifelse(abs(j$value_1) > 0, 100 * j$change / abs(j$value_1), NA_real_)
  j$annual <- j$change / (j$year_2 - j$year_1)
  j$name <- iso3_to_name(j$iso3)
  j
}

# ---- Spatial autocorrelation ----------------------------------------------------
# Row-standardised k-nearest-neighbour weights on great-circle distances.
knn_weights <- function(lon, lat, k = 6) {
  n <- length(lon)
  D <- outer(seq_len(n), seq_len(n), function(i, j) haversine_km(lon[i], lat[i], lon[j], lat[j]))
  diag(D) <- Inf
  k <- min(k, n - 1)
  W <- matrix(0, n, n)
  for (i in seq_len(n)) W[i, order(D[i, ])[seq_len(k)]] <- 1
  W / rowSums(W)
}

morans_i <- function(x, W, nsim = 999, seed = 1) {
  n <- length(x); z <- x - mean(x)
  I <- function(zz) as.numeric((n / sum(W)) * (t(zz) %*% W %*% zz) / sum(zz^2))
  obs <- I(z)
  set.seed(seed)
  sims <- replicate(nsim, I(sample(z)))
  p <- (sum(abs(sims - mean(sims)) >= abs(obs - mean(sims))) + 1) / (nsim + 1)
  list(I = obs, expected = -1 / (n - 1), p = p, z = (obs - mean(sims)) / stats::sd(sims), sims = sims, n = n)
}

local_moran <- function(x, W, nsim = 499, seed = 1, alpha = 0.05) {
  n <- length(x); z <- (x - mean(x)) / stats::sd(x)
  lag <- as.numeric(W %*% z)
  Ii <- z * lag
  set.seed(seed)
  p <- vapply(seq_len(n), function(i) {
    nb <- which(W[i, ] > 0); w <- W[i, nb]
    sims <- replicate(nsim, z[i] * sum(w * sample(z[-i], length(nb))))
    (sum(abs(sims) >= abs(Ii[i])) + 1) / (nsim + 1)
  }, numeric(1))
  cl <- ifelse(p >= alpha, "Not significant",
         ifelse(z > 0 & lag > 0, "High-High", ifelse(z < 0 & lag < 0, "Low-Low",
         ifelse(z > 0 & lag < 0, "High-Low", "Low-High"))))
  tibble::tibble(z = z, lag = lag, Ii = Ii, p = p, cluster = cl)
}

LISA_COLS <- c("High-High" = "#b2182b", "Low-Low" = "#2166ac", "High-Low" = "#f4a582",
               "Low-High" = "#92c5de", "Not significant" = "#eeeeee")

# Spatial statistics for one indicator-year (countries with polygons and data)
spatial_stats <- function(vals, meta, k = 6, nsim = 999) {
  w <- WORLD_SF
  if (is.null(w)) return(NULL)
  v <- vals[vals$iso3 %in% w$iso3 & is.finite(vals$value), ]
  if (nrow(v) < 10) return(NULL)
  v$lon <- w$lon[match(v$iso3, w$iso3)]; v$lat <- w$lat[match(v$iso3, w$iso3)]
  W <- knn_weights(v$lon, v$lat, k)
  mi <- morans_i(v$value, W, nsim)
  lm <- local_moran(v$value, W)
  v <- dplyr::bind_cols(v, lm)
  v$gi_z <- getis_ord_gi_star(v$value, v$lon, v$lat, k)
  v$gi_class <- cut(v$gi_z, c(-Inf, -2.58, -1.96, -1.65, 1.65, 1.96, 2.58, Inf),
                    labels = c("Coldspot 99%", "Coldspot 95%", "Coldspot 90%", "Not significant", "Hotspot 90%", "Hotspot 95%", "Hotspot 99%"))
  v$name <- iso3_to_name(v$iso3)
  list(values = v, moran = mi, k = k)
}

latitude_gradient <- function(v) {
  if (nrow(v) < 8) return(NULL)
  v$abslat <- abs(v$lat)
  ct <- suppressWarnings(stats::cor.test(v$abslat, v$value, method = "spearman", exact = FALSE))
  fit <- tryCatch(stats::loess(value ~ abslat, data = v, span = 0.75), error = function(e) NULL)
  grid <- seq(min(v$abslat), max(v$abslat), length.out = 60)
  list(rho = unname(ct$estimate), p = ct$p.value,
       curve = if (!is.null(fit)) tibble::tibble(abslat = grid, fit = stats::predict(fit, data.frame(abslat = grid))) else NULL)
}

concentration <- function(x) {
  x <- sort(x[is.finite(x) & x >= 0])
  n <- length(x)
  if (n < 3 || sum(x) == 0) return(list(gini = NA_real_, top10 = NA_real_))
  gini <- (2 * sum(seq_len(n) * x) / (n * sum(x))) - (n + 1) / n
  top <- sum(utils::tail(x, max(1, ceiling(n / 10)))) / sum(x)
  list(gini = gini, top10 = 100 * top)
}

# Summary used by the Global dashboard and reports
global_indicator_summary <- function(P, ids = NULL) {
  cat <- P$catalogue
  lib <- load_library_all()
  if (is.null(ids)) ids <- intersect(cat$id[cat$scale == "global"], unique(lib$indicator_id))
  out <- lapply(ids, function(id) {
    d <- lib[lib$indicator_id == id & lib$iso3 == "WLD", ]
    if (!nrow(d)) return(NULL)
    d <- d[order(d$year), ]
    m <- ind_meta(cat, id)
    f0 <- d[1, ]; l0 <- d[nrow(d), ]
    mk <- if (nrow(d) >= 4) mann_kendall(d$year, d$value) else list(slope = NA, p = NA)
    tibble::tibble(id = id, name = m$name, unit = m$unit, dir = m$dir, first_year = f0$year, first = f0$value,
                   last_year = l0$year, last = l0$value, change = l0$value - f0$value,
                   slope = mk$slope, p = mk$p, n = nrow(d), source = m$lib_publisher %||% m$source)
  })
  dplyr::bind_rows(out)
}

# Global context for a report: world distribution, rank of report countries,
# share of countries improving and spatial autocorrelation
global_context <- function(P, ids, iso3s, years) {
  out <- lapply(utils::head(ids, 8), function(id) {
    m <- ind_meta(P$catalogue, id)
    if (!isTRUE(m$scale == "national")) return(NULL)
    pn <- global_panel(P, id, years); pn <- pn[pn$iso3 != "WLD", ]
    if (length(unique(pn$iso3)) < 15) return(NULL)
    a <- global_aggregate(pn)
    cnt <- table(pn$year); yrs <- as.integer(names(cnt)); good <- yrs[cnt >= 0.6 * max(cnt)]
    yl <- max(good); y0 <- min(good)
    latest <- pn |> dplyr::filter(abs(year - yl) <= 2) |> dplyr::group_by(iso3) |> dplyr::slice_min(abs(year - yl), n = 1, with_ties = FALSE) |> dplyr::ungroup()
    dir <- if (is.na(m$dir) || m$dir == 0) 1 else m$dir
    latest$rank <- rank(-dir * latest$value, ties.method = "min")
    latest$pctile <- 100 * (1 - (latest$rank - 1) / nrow(latest))
    tc <- trend_classes(pn, m$dir, years)
    sp <- tryCatch(spatial_stats(latest, m, 6, 499), error = function(e) NULL)
    reg_med <- latest |> dplyr::group_by(region) |> dplyr::summarise(region_median = stats::median(value), .groups = "drop")
    mine <- latest[latest$iso3 %in% iso3s, ] |> dplyr::left_join(reg_med, by = "region") |>
      dplyr::left_join(if (nrow(tc)) tc[, c("iso3", "class")] else tibble::tibble(iso3 = character(), class = character()), by = "iso3")
    list(id = id, meta = m, panel = pn, agg = a, year = yl, base_year = y0, n = nrow(latest),
         world_median = stats::median(latest$value), world_median_base = a$median[a$year == y0][1],
         improving = if (nrow(tc)) 100 * mean(tc$class %in% c("Improving", "Increasing")) else NA,
         deteriorating = if (nrow(tc)) 100 * mean(tc$class %in% c("Deteriorating", "Decreasing")) else NA,
         n_trend = nrow(tc), moran = if (!is.null(sp)) sp$moran[c("I", "p")] else NULL,
         lisa = if (!is.null(sp)) sp$values[, c("iso3", "cluster", "value")] else NULL,
         countries = mine |> dplyr::transmute(Country = name, Year = year, Value = signif(value, 4), Rank = sprintf("%d / %d", rank, nrow(latest)),
                                              Percentile = round(pctile), `Region median` = signif(region_median, 4), `Trend class` = dplyr::coalesce(class, "n/a")))
  })
  Filter(Negate(is.null), out)
}
