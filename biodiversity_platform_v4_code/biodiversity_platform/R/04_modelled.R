# =============================================================================
# 04_modelled.R — deterministic, clearly-labelled modelled series
#
# v18 generated synthetic data with runif() and no seed (different numbers on
# every launch), wrote it to CSV and then re-read it as "real data", and
# applied *global* totals (e.g. 37,000 invasions, 52 bn USD funding) to each
# country ±20 %. Here:
#   * each country gets a stable position inside a plausible national range;
#   * global aggregates exist only for the "World" entity;
#   * every row carries data_type = "modelled";
#   * uncertainty bands are symmetric in the transformed space and clipped to
#     the indicator's physical bounds (no negative CIs for indices).
# =============================================================================

# Country-specific parameters authored in v18 (kept so the original analyses
# remain reproducible). Order: USA CAN MEX BRA ARG GBR FRA DEU ITA ESP RUS CHN
# IND JPN AUS ZAF EGY NGA KEN MAR
V18_ISO3 <- c("USA", "CAN", "MEX", "BRA", "ARG", "GBR", "FRA", "DEU", "ITA", "ESP",
              "RUS", "CHN", "IND", "JPN", "AUS", "ZAF", "EGY", "NGA", "KEN", "MAR")
V18_PARAMS <- list(
  rli = list(base = c(0.84, 0.89, 0.81, 0.76, 0.79, 0.91, 0.90, 0.92, 0.89, 0.88,
                      0.82, 0.74, 0.68, 0.90, 0.93, 0.71, 0.73, 0.65, 0.69, 0.77),
             trend = c(-0.002, -0.001, -0.003, -0.006, -0.004, -0.001, -0.001, 0.000, -0.001, -0.001,
                       -0.003, -0.005, -0.007, -0.001, 0.001, -0.006, -0.005, -0.008, -0.007, -0.004),
             growth = "add", from = 2000),
  lpi = list(base = c(0.95, 0.97, 0.88, 0.82, 0.86, 0.98, 0.96, 0.99, 0.94, 0.93,
                      0.89, 0.78, 0.74, 0.96, 0.98, 0.76, 0.79, 0.68, 0.72, 0.81),
             trend = c(-0.008, -0.006, -0.012, -0.015, -0.010, -0.004, -0.005, -0.003, -0.006, -0.005,
                       -0.010, -0.014, -0.016, -0.005, -0.003, -0.015, -0.013, -0.018, -0.017, -0.012),
             growth = "add", from = 2000),
  pa_total = list(base = c(12.5, 11.2, 14.1, 28.4, 10.6, 29.3, 26.1, 37.4, 21.5, 36.2,
                           12.8, 17.9, 5.8, 20.4, 22.9, 9.7, 14.2, 8.1, 12.7, 18.3),
                  trend = c(0.30, 0.25, 0.35, 0.45, 0.20, 0.15, 0.18, 0.22, 0.17, 0.25,
                            0.20, 0.50, 0.40, 0.18, 0.12, 0.35, 0.28, 0.42, 0.38, 0.30),
                  growth = "add", from = 2000),
  nd_vuln = list(base = c(0.35, 0.32, 0.48, 0.52, 0.45, 0.30, 0.28, 0.27, 0.33, 0.31,
                          0.42, 0.51, 0.58, 0.29, 0.25, 0.56, 0.54, 0.62, 0.59, 0.50),
                 trend = c(0.002, 0.001, 0.003, 0.004, 0.003, 0.001, 0.001, 0.000, 0.002, 0.001,
                           0.003, 0.005, 0.006, 0.001, 0.001, 0.005, 0.004, 0.007, 0.006, 0.004),
                 growth = "add", from = 2010),
  cons_spend = list(base = c(1500, 800, 450, 1200, 350, 2500, 2200, 2800, 1800, 1600,
                             900, 2000, 600, 1900, 1400, 280, 320, 180, 240, 290),
                    trend = c(0.05, 0.04, 0.03, 0.06, 0.03, 0.04, 0.04, 0.05, 0.04, 0.04,
                              0.03, 0.07, 0.08, 0.03, 0.03, 0.06, 0.05, 0.07, 0.06, 0.05),
                    growth = "mult", from = 2000),
  epi = list(base = c(78.5, 82.3, 65.4, 69.8, 72.1, 85.2, 83.9, 87.4, 79.6, 80.8,
                      71.2, 58.3, 54.7, 84.1, 86.9, 52.8, 55.9, 48.2, 51.4, 58.7),
             trend = c(0.3, 0.2, 0.4, 0.5, 0.3, 0.2, 0.2, 0.1, 0.3, 0.2,
                       0.3, 0.6, 0.7, 0.2, 0.1, 0.6, 0.5, 0.7, 0.6, 0.5) / 2,
             growth = "add", from = 2010),
  restoration = list(base = c(5.2, 3.8, 2.1, 12.5, 1.8, 1.5, 2.2, 1.8, 1.2, 1.9,
                              8.5, 15.2, 8.9, 2.3, 4.1, 3.5, 1.9, 2.8, 3.2, 1.6),
                     trend = c(0.35, 0.28, 0.22, 0.85, 0.15, 0.12, 0.18, 0.15, 0.10, 0.16,
                               0.65, 1.20, 0.75, 0.20, 0.32, 0.30, 0.18, 0.25, 0.28, 0.14),
                     growth = "add", from = 2010)
)

LANDLOCKED <- c("AFG", "AND", "ARM", "AUT", "AZE", "BDI", "BFA", "BLR", "BOL", "BTN", "BWA",
                "CAF", "CHE", "CZE", "ETH", "HUN", "KAZ", "KGZ", "LAO", "LIE", "LSO", "LUX",
                "MDA", "MKD", "MLI", "MNG", "MWI", "NER", "NPL", "PRY", "RWA", "SMR", "SRB",
                "SSD", "SVK", "SWZ", "TCD", "TJK", "TKM", "UGA", "UZB", "VAT", "XKX", "ZMB", "ZWE")
BOREAL <- c("RUS", "CAN", "USA", "NOR", "SWE", "FIN", "MNG", "CHN", "ISL", "EST", "LVA")
ARCTIC <- c("RUS", "CAN", "USA", "NOR", "SWE", "FIN", "ISL", "GRL", "DNK")

country_lat <- function(iso3) {
  w <- WORLD_SF
  if (is.null(w)) return(rep(30, length(iso3)))
  out <- w$lat[match(iso3, w$iso3)]
  ifelse(is.na(out), 30, out)
}

eligible <- function(restrict, iso3) {
  if (is.na(restrict)) return(rep(TRUE, length(iso3)))
  lat <- abs(country_lat(iso3))
  coastal <- !iso3 %in% LANDLOCKED
  switch(restrict,
         tropical = lat < 23.5,
         temperate = lat >= 23.5,
         coastal = coastal,
         tropical_coastal = lat < 26 & coastal,
         boreal = iso3 %in% BOREAL,
         arctic = iso3 %in% ARCTIC,
         rep(TRUE, length(iso3)))
}

# Logit helpers for bounded variables
to_unit <- function(x, lo, hi) (x - lo) / (hi - lo)

bounded_band <- function(v, sd_rel, min_b, max_b) {
  # Symmetric band in log/logit space so bounds are respected
  half <- 1.96 * sd_rel
  if (is.finite(min_b) && is.finite(max_b) && max_b > min_b) {
    p <- clamp(to_unit(v, min_b, max_b), 1e-4, 1 - 1e-4)
    lg <- stats::qlogis(p)
    lo <- min_b + stats::plogis(lg - half * 2) * (max_b - min_b)
    hi <- min_b + stats::plogis(lg + half * 2) * (max_b - min_b)
  } else if (is.finite(min_b) && min_b >= 0 && all(v > 0, na.rm = TRUE)) {
    lo <- v * exp(-half); hi <- v * exp(half)
  } else {
    s <- pmax(abs(v), 1e-6) * half
    lo <- v - s; hi <- v + s
  }
  list(lo = clamp(lo, min_b, max_b), hi = clamp(hi, min_b, max_b))
}

# Generate modelled series for one indicator across countries -----------------
model_indicator <- function(meta, iso3s, years) {
  if (meta$scale == "global") iso3s <- "WLD" else iso3s <- setdiff(iso3s, "WLD")
  if (!length(iso3s)) return(NULL)
  iso3s <- iso3s[eligible(meta$restrict, iso3s)]
  if (!length(iso3s)) return(NULL)
  yrs <- years[years >= meta$year_from]
  if (meta$step > 1) yrs <- yrs[(yrs - meta$year_from) %% meta$step == 0]
  if (!length(yrs)) return(NULL)

  v18 <- V18_PARAMS[[meta$id]]
  rows <- lapply(iso3s, function(iso) {
    set.seed(hash_seed(CONFIG$modelled_seed, meta$id, iso))
    u1 <- stats::runif(1); u2 <- stats::runif(1)
    growth <- meta$growth
    k <- match(iso, V18_ISO3)
    if (!is.null(v18) && !is.na(k)) {
      base <- v18$base[k]; tr <- v18$trend[k]; growth <- v18$growth; y0 <- v18$from
    } else {
      lo <- meta$lo; hi <- meta$hi
      base <- if (lo > 0 && hi / lo > 20) exp(log(lo) + u1 * (log(hi) - log(lo))) else lo + u1 * (hi - lo)
      tr <- meta$trend * (0.4 + 1.2 * u2)
      y0 <- meta$year_from
    }
    t <- yrs - y0
    # AR(1) noise — realistic autocorrelated deviations, reproducible
    n <- length(yrs); eps <- numeric(n); e <- stats::rnorm(n)
    for (i in seq_len(n)) eps[i] <- (if (i > 1) 0.6 * eps[i - 1] else 0) + 0.8 * e[i]
    if (growth == "add") {
      span <- max(abs(meta$hi - meta$lo), abs(base) * 0.05, 1e-6)
      v <- base + tr * t + eps * 0.012 * span
    } else {
      v <- base * (1 + tr)^t * exp(eps * 0.012)
    }
    v <- clamp(v, meta$min_b, meta$max_b)
    band <- bounded_band(v, 0.03, meta$min_b, meta$max_b)
    tibble::tibble(iso3 = iso, indicator_id = meta$id, year = as.integer(yrs), value = v,
                   lower = band$lo, upper = band$hi)
  })
  dplyr::bind_rows(rows)
}

generate_modelled <- function(catalogue, iso3s, years = year_seq(), only_without_api = FALSE) {
  cat <- catalogue[!catalogue$custom & !(catalogue$model %in% FALSE), ]
  if (only_without_api) cat <- cat[!cat$has_api, ]
  out <- lapply(seq_len(nrow(cat)), function(i) model_indicator(as.list(cat[i, ]), iso3s, years))
  out <- dplyr::bind_rows(out)
  if (!nrow(out)) return(empty_obs())
  out$data_type <- "modelled"
  out$source <- catalogue$source[match(out$indicator_id, catalogue$id)]
  out$dataset <- "platform-modelled"
  out$subunit <- NA_character_
  out$retrieved <- NA_character_
  out
}

empty_obs <- function() {
  tibble::tibble(iso3 = character(), subunit = character(), indicator_id = character(),
                 year = integer(), value = double(), lower = double(), upper = double(),
                 data_type = character(), source = character(), dataset = character(),
                 retrieved = character())
}

OBS_COLS <- names(empty_obs())

conform_obs <- function(df) {
  for (nm in setdiff(OBS_COLS, names(df))) df[[nm]] <- NA
  df <- df[, OBS_COLS]
  df$year <- as.integer(df$year)
  df$value <- as.numeric(df$value)
  df$lower <- as.numeric(df$lower)
  df$upper <- as.numeric(df$upper)
  df$subunit <- as.character(df$subunit)
  df$retrieved <- as.character(df$retrieved)
  tibble::as_tibble(df)
}
