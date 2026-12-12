# =============================================================================
# 07_validation.R — data-quality checks for any observation table
# (uploaded files, API pulls, custom indicators)
# =============================================================================

robust_z <- function(x) {
  m <- stats::median(x, na.rm = TRUE)
  s <- stats::mad(x, na.rm = TRUE)
  if (!is.finite(s) || s == 0) s <- stats::sd(x, na.rm = TRUE)
  if (!is.finite(s) || s == 0) return(rep(0, length(x)))
  (x - m) / s
}

detect_outliers <- function(x, method = c("robust_z", "iqr"), threshold = NULL) {
  method <- match.arg(method)
  if (sum(is.finite(x)) < 4) return(rep(FALSE, length(x)))
  if (method == "iqr") {
    q <- stats::quantile(x, c(.25, .75), na.rm = TRUE); k <- threshold %||% 1.5
    x < q[1] - k * diff(q) | x > q[2] + k * diff(q)
  } else abs(robust_z(x)) > (threshold %||% 3.5)
}

# Series-level gap description
series_gaps <- function(years) {
  y <- sort(unique(years))
  if (length(y) < 2) return(list(n_gaps = 0L, max_gap = 0L, missing = integer()))
  full <- seq(min(y), max(y))
  miss <- setdiff(full, y)
  max_gap <- if (length(miss)) max(tapply(miss, cumsum(c(1, diff(miss) != 1)), length)) else 0L
  list(n_gaps = length(miss), max_gap = as.integer(max_gap), missing = miss)
}

#' Validate a standardised observation table
#' @param df tibble with iso3, indicator_id, year, value (+ optional lower, upper, unit_in)
#' @return list(summary, issues, score)
validate_observations <- function(df, catalogue, raw_country = NULL) {
  checks <- list(); issues <- list()
  add <- function(check, status, detail) checks[[length(checks) + 1]] <<- tibble::tibble(check = check, status = status, detail = detail)
  flag <- function(rows, issue) {
    if (!length(rows)) return()
    issues[[length(issues) + 1]] <<- tibble::tibble(row = rows, iso3 = df$iso3[rows], indicator_id = df$indicator_id[rows],
                                                    year = df$year[rows], value = df$value[rows], issue = issue)
  }
  n <- nrow(df)
  if (!n) {
    add("Rows", "fail", "No rows to validate")
    return(list(summary = dplyr::bind_rows(checks), issues = tibble::tibble(), score = 0))
  }
  add("Rows", "pass", sprintf("%s rows, %d series", format(n, big.mark = ","),
                              nrow(dplyr::distinct(df, iso3, subunit, indicator_id))))

  # Country matching
  bad_c <- which(is.na(df$iso3))
  if (length(bad_c)) {
    u <- unique(raw_country[bad_c] %||% character())
    sugg <- vapply(u, function(x) {
      m <- agrep(x, COUNTRY_REGISTRY$name, max.distance = 0.25, value = TRUE, ignore.case = TRUE)
      if (length(m)) paste0(x, " → ", m[1], "?") else x
    }, character(1))
    add("Country names", "fail", paste0(length(bad_c), " rows unmatched: ", paste(utils::head(sugg, 8), collapse = "; ")))
    flag(bad_c, "Unrecognised country")
  } else add("Country names", "pass", "All countries matched to ISO3 codes")

  # Year
  bad_y <- which(is.na(df$year) | df$year < 1900 | df$year > as.integer(format(Sys.Date(), "%Y")) + 1)
  if (length(bad_y)) { add("Years", "fail", paste(length(bad_y), "rows with missing/implausible year")); flag(bad_y, "Implausible year") }
  else add("Years", "pass", sprintf("%d–%d", min(df$year), max(df$year)))
  out_scope <- sum(df$year < CONFIG$year_min | df$year > CONFIG$year_max, na.rm = TRUE)
  if (out_scope) add("Platform period", "warn", sprintf("%d rows outside %d–%d (kept, but outside default views)", out_scope, CONFIG$year_min, CONFIG$year_max))

  # Values
  bad_v <- which(!is.finite(df$value))
  if (length(bad_v)) { add("Missing values", "warn", paste(length(bad_v), "rows with missing / non-numeric value (dropped on import)")); flag(bad_v, "Missing value") }
  else add("Missing values", "pass", "No missing values")

  # Duplicates
  key <- paste(df$iso3, df$subunit, df$indicator_id, df$year)
  dup <- which(duplicated(key) | duplicated(key, fromLast = TRUE))
  if (length(dup)) { add("Duplicates", "warn", paste(length(dup), "rows share country-indicator-year (mean will be used)")); flag(dup, "Duplicate key") }
  else add("Duplicates", "pass", "No duplicate country-indicator-year keys")

  # Bounds & units against catalogue
  meta <- catalogue[match(df$indicator_id, catalogue$id), ]
  known <- !is.na(meta$id)
  if (any(known)) {
    oob <- which(known & is.finite(df$value) & (df$value < meta$min_b | df$value > meta$max_b))
    if (length(oob)) { add("Physical bounds", "fail", paste(length(oob), "values outside the indicator's valid range")); flag(oob, "Outside valid range") }
    else add("Physical bounds", "pass", "All values within valid ranges")
    # Fraction vs percent heuristic
    sc <- df[known, ] |> dplyr::mutate(maxb = meta$max_b[known]) |>
      dplyr::group_by(indicator_id) |> dplyr::summarise(mx = max(value, na.rm = TRUE), maxb = dplyr::first(maxb), .groups = "drop")
    pct_as_frac <- sc$indicator_id[sc$maxb == 100 & sc$mx <= 1]
    if (length(pct_as_frac)) add("Unit scale", "warn", paste0("Values look like fractions for % indicators (×100?): ", paste(pct_as_frac, collapse = ", ")))
    if ("unit_in" %in% names(df)) {
      mism <- unique(df$indicator_id[known & !is.na(df$unit_in) & tolower(trimws(df$unit_in)) != tolower(meta$unit)])
      if (length(mism)) add("Units", "warn", paste0("Declared unit differs from catalogue for: ", paste(utils::head(mism, 6), collapse = ", ")))
      else add("Units", "pass", "Declared units match the catalogue")
    }
  }
  if (any(!known)) add("New indicators", "info", paste0(length(unique(df$indicator_id[!known])), " indicator(s) not in catalogue — will be registered as custom"))

  # Confidence intervals
  if (all(c("lower", "upper") %in% names(df))) {
    badci <- which(is.finite(df$lower) & is.finite(df$upper) & (df$lower > df$value | df$upper < df$value))
    if (length(badci)) { add("Uncertainty bounds", "fail", paste(length(badci), "rows where lower > value or upper < value")); flag(badci, "Inconsistent CI") }
  }

  # Temporal gaps & outliers per series
  ser <- df[is.finite(df$value) & !is.na(df$year), ] |> dplyr::mutate(.row = which(is.finite(df$value) & !is.na(df$year)))
  if (nrow(ser)) {
    gaps <- ser |> dplyr::group_by(iso3, subunit, indicator_id) |>
      dplyr::summarise(n = dplyr::n(), max_gap = series_gaps(year)$max_gap, n_missing = series_gaps(year)$n_gaps, .groups = "drop")
    g <- gaps[gaps$max_gap > 0, ]
    if (nrow(g)) add("Temporal gaps", if (max(g$max_gap) > 3) "warn" else "info",
                     sprintf("%d series have gaps (longest %d years). Gap-filling is optional and configurable.", nrow(g), max(g$max_gap)))
    else add("Temporal gaps", "pass", "All series are continuous")
    short <- sum(gaps$n < 5)
    if (short) add("Series length", "info", paste(short, "series have fewer than 5 observations (trend tests limited)"))
    ol <- ser |> dplyr::group_by(iso3, subunit, indicator_id) |>
      dplyr::mutate(z = if (dplyr::n() >= 5) robust_z(value) else 0,
                    jump = if (dplyr::n() >= 5) c(0, robust_z(diff(value))) else 0) |>
      dplyr::ungroup()
    out_rows <- ol$.row[abs(ol$z) > 3.5 | abs(ol$jump) > 5]
    if (length(out_rows)) { add("Outliers", "warn", paste(length(out_rows), "potential outliers or abrupt jumps (robust z)")); flag(out_rows, "Potential outlier / jump") }
    else add("Outliers", "pass", "No outliers detected")
  }

  summary <- dplyr::bind_rows(checks)
  pen <- c(pass = 0, info = 0, warn = 8, fail = 25)
  score <- max(0, 100 - sum(pen[summary$status], na.rm = TRUE))
  list(summary = summary, issues = dplyr::bind_rows(issues), score = score)
}

# Gap filling (configurable; filled points are flagged, never silently mixed)
gap_fill <- function(d, method = c("none", "linear", "spline", "locf"), max_gap = 3) {
  method <- match.arg(method)
  if (method == "none" || nrow(d) < 3) return(d)
  d <- d[order(d$year), ]
  full <- seq(min(d$year), max(d$year))
  miss <- setdiff(full, d$year)
  if (!length(miss)) return(d)
  grp <- cumsum(c(1, diff(miss) != 1)); runs <- split(miss, grp)
  fill_years <- unlist(runs[lengths(runs) <= max_gap])
  if (!length(fill_years)) return(d)
  vals <- switch(method,
    linear = stats::approx(d$year, d$value, xout = fill_years)$y,
    spline = stats::spline(d$year, d$value, xout = fill_years, method = "natural")$y,
    locf   = d$value[findInterval(fill_years, d$year)])
  add <- d[rep(1, length(fill_years)), ]
  add$year <- as.integer(fill_years); add$value <- vals
  add$lower <- NA_real_; add$upper <- NA_real_
  add$data_type <- "imputed"; add$dataset <- paste0("gap-fill:", method)
  dplyr::arrange(dplyr::bind_rows(d, add), year)
}
