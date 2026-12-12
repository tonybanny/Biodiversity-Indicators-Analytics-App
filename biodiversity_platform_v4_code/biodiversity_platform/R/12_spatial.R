# =============================================================================
# 12_spatial.R — map data, classification, bivariate maps, data-driven hotspots
#
# v18 offered 5 fixed layers, re-read Natural Earth on every input change,
# re-rendered the whole map each time, and drew 8 hard-coded "hotspot"
# coordinates (Congo Basin is not a CI hotspot; the "Coral Triangle" sat at
# 0°N 120°E). Now any indicator is mappable, geometry is cached, maps are
# updated through leafletProxy, and hotspots are computed from data with the
# Getis-Ord Gi* statistic.
# =============================================================================

# Latest value at or before `year` within `tolerance` years (flags carried)
values_at_year <- function(view, id, year, iso3s = NULL, tolerance = 3, include_modelled = TRUE) {
  d <- get_obs(view, id, iso3s, c(year - tolerance, year), include_modelled)
  if (!nrow(d)) return(tibble::tibble(iso3 = character(), value = double(), year = integer(), data_type = character()))
  d |> dplyr::group_by(iso3) |> dplyr::filter(year == max(year)) |> dplyr::slice(1) |> dplyr::ungroup() |>
    dplyr::select(iso3, value, year, data_type)
}

classify_breaks <- function(x, method = c("quantile", "equal", "pretty", "sd"), n = 5) {
  method <- match.arg(method)
  x <- x[is.finite(x)]
  if (length(unique(x)) < 2) return(unique(c(min(x) - 1e-9, max(x) + 1e-9)))
  b <- switch(method,
    quantile = stats::quantile(x, seq(0, 1, length.out = n + 1), names = FALSE),
    equal = seq(min(x), max(x), length.out = n + 1),
    pretty = pretty(x, n),
    sd = { m <- mean(x); s <- stats::sd(x); sort(unique(c(min(x), m + s * c(-1.5, -0.5, 0.5, 1.5), max(x)))) })
  b <- unique(b)
  b[1] <- min(b[1], min(x)); b[length(b)] <- max(b[length(b)], max(x))
  if (length(b) < 2) b <- range(x)
  b
}

map_palette <- function(values, dir = 1, palette = "viridis", method = "quantile", n = 5) {
  rev <- isTRUE(dir < 0)
  if (method == "continuous") {
    leaflet::colorNumeric(palette, domain = values, reverse = rev, na.color = "#d9d9d9")
  } else {
    leaflet::colorBin(palette, domain = values, bins = classify_breaks(values, method, n), reverse = rev,
                      na.color = "#d9d9d9", pretty = FALSE)
  }
}

# Bivariate choropleth (3 x 3) ---------------------------------------------------
BIVAR_PAL <- c("1-1" = "#e8e8e8", "2-1" = "#ace4e4", "3-1" = "#5ac8c8",
               "1-2" = "#dfb0d6", "2-2" = "#a5add3", "3-2" = "#5698b9",
               "1-3" = "#be64ac", "2-3" = "#8c62aa", "3-3" = "#3b4994")

bivariate_classes <- function(x, y) {
  tx <- cut(rank(x, na.last = "keep") / sum(is.finite(x)), c(0, 1/3, 2/3, 1), labels = FALSE, include.lowest = TRUE)
  ty <- cut(rank(y, na.last = "keep") / sum(is.finite(y)), c(0, 1/3, 2/3, 1), labels = FALSE, include.lowest = TRUE)
  ifelse(is.na(tx) | is.na(ty), NA, paste0(tx, "-", ty))
}

bivariate_legend_html <- function(xlab, ylab) {
  cells <- paste0(vapply(3:1, function(j) paste0(vapply(1:3, function(i)
    sprintf('<div style="width:22px;height:22px;background:%s"></div>', BIVAR_PAL[[paste0(i, "-", j)]]), character(1)), collapse = ""),
    character(1)), collapse = "")
  sprintf('<div class="bivar-legend" role="img" aria-label="Bivariate legend: %s horizontally, %s vertically"><div style="display:flex;gap:6px;align-items:center"><div style="writing-mode:vertical-rl;transform:rotate(180deg);font-size:11px">%s &rarr;</div><div style="display:grid;grid-template-columns:repeat(3,22px)">%s</div></div><div style="font-size:11px;margin-left:16px">%s &rarr;</div></div>',
          htmltools::htmlEscape(xlab), htmltools::htmlEscape(ylab), htmltools::htmlEscape(ylab), cells, htmltools::htmlEscape(xlab))
}

# Data-driven hotspots ----------------------------------------------------------
haversine_km <- function(lon1, lat1, lon2, lat2) {
  r <- pi / 180; dlat <- (lat2 - lat1) * r; dlon <- (lon2 - lon1) * r
  a <- sin(dlat / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin(dlon / 2)^2
  6371 * 2 * atan2(sqrt(a), sqrt(1 - a))
}

getis_ord_gi_star <- function(x, lon, lat, k = 5) {
  n <- length(x)
  if (n < 6) return(rep(NA_real_, n))
  D <- outer(seq_len(n), seq_len(n), function(i, j) haversine_km(lon[i], lat[i], lon[j], lat[j]))
  W <- t(apply(D, 1, function(d) { w <- numeric(n); w[order(d)[seq_len(min(k + 1, n))]] <- 1; w }))  # includes self (Gi*)
  xbar <- mean(x); s <- sqrt(mean(x^2) - xbar^2)
  if (!is.finite(s) || s == 0) return(rep(0, n))
  Wi <- rowSums(W); S1 <- rowSums(W^2)
  (as.numeric(W %*% x) - xbar * Wi) / (s * sqrt((n * S1 - Wi^2) / (n - 1)))
}

hotspot_analysis <- function(view, catalogue, year, iso3s, state_ids = NULL, pressure_ids = NULL,
                             include_modelled = TRUE, k = 5) {
  if (is.null(state_ids)) state_ids <- intersect(catalogue$id[catalogue$dpsir == "State" & catalogue$dir != 0 & catalogue$scale == "national"], names(view$by_ind))
  if (is.null(pressure_ids)) pressure_ids <- intersect(catalogue$id[catalogue$dpsir == "Pressure" & catalogue$dir != 0 & catalogue$scale == "national"], names(view$by_ind))
  score <- function(ids, higher_is) {
    m <- lapply(ids, function(id) {
      v <- values_at_year(view, id, year, iso3s, 3, include_modelled)
      if (nrow(v) < 5) return(NULL)
      dir <- catalogue$dir[catalogue$id == id]
      r <- rank(v$value) / nrow(v)
      tibble::tibble(iso3 = v$iso3, s = if (higher_is == "good") ifelse(dir > 0, r, 1 - r) else ifelse(dir < 0, r, 1 - r))
    })
    m <- dplyr::bind_rows(m)
    if (!nrow(m)) return(NULL)
    m |> dplyr::group_by(iso3) |> dplyr::summarise(score = mean(s), n_ind = dplyr::n(), .groups = "drop")
  }
  st <- score(state_ids, "good"); pr <- score(pressure_ids, "pressure")
  if (is.null(st) || is.null(pr)) return(NULL)
  d <- dplyr::inner_join(st, pr, by = "iso3", suffix = c("_state", "_pressure"))
  d$risk <- (d$score_pressure + (1 - d$score_state)) / 2
  w <- WORLD_SF
  if (is.null(w)) return(d)
  d <- d[d$iso3 %in% w$iso3, ]
  d$lon <- w$lon[match(d$iso3, w$iso3)]; d$lat <- w$lat[match(d$iso3, w$iso3)]
  d$gi_z <- getis_ord_gi_star(d$risk, d$lon, d$lat, k)
  d$class <- cut(d$gi_z, c(-Inf, -2.58, -1.96, -1.65, 1.65, 1.96, 2.58, Inf),
                 labels = c("Coldspot 99%", "Coldspot 95%", "Coldspot 90%", "Not significant",
                            "Hotspot 90%", "Hotspot 95%", "Hotspot 99%"))
  d$name <- iso3_to_name(d$iso3)
  d
}

HOTSPOT_COLS <- c("Coldspot 99%" = "#2166ac", "Coldspot 95%" = "#67a9cf", "Coldspot 90%" = "#d1e5f0",
                  "Not significant" = "#f7f7f7", "Hotspot 90%" = "#fddbc7", "Hotspot 95%" = "#ef8a62",
                  "Hotspot 99%" = "#b2182b")

# Conservation International biodiversity hotspots (reference overlay only;
# approximate label positions — the 36 recognised hotspots, selected subset)
CI_HOTSPOTS_REF <- tibble::tribble(
  ~name, ~lat, ~lon,
  "Tropical Andes", -10, -75, "Atlantic Forest", -20, -45, "Cerrado", -14, -48,
  "Mesoamerica", 14, -88, "Madagascar & Indian Ocean Islands", -19, 46.5,
  "Sundaland", 0, 110, "Wallacea", -2, 122, "Philippines", 12, 122,
  "Indo-Burma", 18, 100, "Western Ghats & Sri Lanka", 11, 77,
  "Himalaya", 28, 85, "Mountains of Southwest China", 28, 101,
  "Cape Floristic Region", -33.5, 19.5, "Succulent Karoo", -30, 18,
  "Eastern Afromontane", -3, 36, "Guinean Forests of West Africa", 7, -5,
  "Mediterranean Basin", 38, 15, "California Floristic Province", 37, -120,
  "Southwest Australia", -32, 117, "New Zealand", -41, 173,
  "Caribbean Islands", 18, -75, "Tumbes-Choco-Magdalena", 2, -78,
  "Japan", 36, 138, "Polynesia-Micronesia", -17, -150
)
