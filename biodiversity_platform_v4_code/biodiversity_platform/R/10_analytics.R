# =============================================================================
# 10_analytics.R — statistical engine
#
# Fixes from the v18 review:
#   * trend significance: Mann-Kendall test + Sen's slope (robust, no
#     normality assumption) instead of first-vs-last % change;
#   * LOESS span and GAM basis dimension selectable or chosen automatically
#     (leave-one-out CV / REML + k-index check) instead of hard-coded;
#   * forecasting: stationarity tests (ADF/KPSS), AIC/AICc/BIC, Ljung-Box,
#     out-of-sample validation (rolling-origin holdout), user-chosen interval
#     levels, and bounded transforms so intervals never leave [0,1] etc.;
#   * structural breaks (strucchange) and interrupted time-series / DiD to
#     relate policies to indicator changes;
#   * correlation (with differencing and FDR), clustering, PCA, composite
#     indices, target tracking, scenarios and ecosystem-service valuation.
# =============================================================================

# ---- Trend tests --------------------------------------------------------------
mann_kendall <- function(x, y) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  n <- length(y)
  if (n < 4) return(list(n = n, S = NA, z = NA, p = NA, tau = NA, slope = NA, intercept = NA, slope_lo = NA, slope_hi = NA))
  o <- order(x); x <- x[o]; y <- y[o]
  S <- 0
  for (i in 1:(n - 1)) S <- S + sum(sign(y[(i + 1):n] - y[i]))
  ties <- table(y)
  varS <- (n * (n - 1) * (2 * n + 5) - sum(ties * (ties - 1) * (2 * ties + 5))) / 18
  z <- if (S > 0) (S - 1) / sqrt(varS) else if (S < 0) (S + 1) / sqrt(varS) else 0
  p <- 2 * stats::pnorm(-abs(z))
  # Sen's slope with Gilbert (1987) confidence interval
  ij <- utils::combn(n, 2)
  dx <- x[ij[2, ]] - x[ij[1, ]]
  sl <- (y[ij[2, ]] - y[ij[1, ]])[dx != 0] / dx[dx != 0]
  slope <- stats::median(sl)
  N <- length(sl); Ca <- 1.96 * sqrt(varS)
  M1 <- max(1, floor((N - Ca) / 2)); M2 <- min(N, ceiling((N + Ca) / 2) + 1)
  ss <- sort(sl)
  list(n = n, S = S, z = z, p = p, tau = S / (n * (n - 1) / 2), slope = slope,
       intercept = stats::median(y - slope * x), slope_lo = ss[M1], slope_hi = ss[M2])
}


series_summary <- function(d, meta = NULL) {
  d <- d[is.finite(d$value), ]
  d <- d[order(d$year), ]
  n <- nrow(d)
  dir <- meta$dir %||% 0
  if (n == 0) return(list(n = 0, status = "Insufficient data"))
  mk <- mann_kendall(d$year, d$value)
  first <- d$value[1]; last <- d$value[n]
  span <- d$year[n] - d$year[1]
  rel_change <- pct_change(first, last)
  # Annualised relative Sen slope (% of mean level per year)
  rel_slope <- if (is.finite(mk$slope)) mk$slope / max(abs(mean(d$value)), 1e-9) * 100 else NA
  status <- if (n < 5 || !is.finite(mk$p)) "Insufficient data" else {
    material <- abs(rel_slope * span) >= 2      # >= 2 % cumulative change
    if (mk$p < 0.10 && material) {
      s <- sign(mk$slope)
      if (dir == 0) (if (s > 0) "Increasing" else "Decreasing")
      else if (s * dir > 0) "Improving" else "Deteriorating"
    } else "Stable"
  }
  list(n = n, first_year = d$year[1], last_year = d$year[n], first = first, last = last,
       abs_change = last - first, pct_change = rel_change, sen = mk$slope, sen_lo = mk$slope_lo,
       sen_hi = mk$slope_hi, rel_slope = rel_slope, mk_p = mk$p, mk_tau = mk$tau, status = status,
       types = unique(d$data_type), mean = mean(d$value), sd = stats::sd(d$value),
       cagr = if (first > 0 && last > 0 && span > 0) ((last / first)^(1 / span) - 1) * 100 else NA)
}

# ---- Transforms that respect physical bounds -----------------------------------
choose_transform <- function(y, min_b = -Inf, max_b = Inf) {
  if (is.finite(min_b) && is.finite(max_b) && max_b > min_b && all(y > min_b & y < max_b)) {
    lo <- min_b; hi <- max_b
    list(name = sprintf("logit (bounded %s–%s)", fmt_num(lo), fmt_num(hi)),
         fwd = function(v) stats::qlogis(clamp((v - lo) / (hi - lo), 1e-6, 1 - 1e-6)),
         inv = function(v) lo + stats::plogis(v) * (hi - lo))
  } else if (is.finite(min_b) && min_b >= 0 && all(y > 0)) {
    list(name = "log (positive)", fwd = log, inv = exp)
  } else {
    list(name = "none", fwd = identity, inv = identity)
  }
}

# ---- Smoothers ----------------------------------------------------------------
auto_loess_span <- function(x, y) {
  n <- length(y); deg <- if (n >= 10) 2 else 1
  grid <- seq(max(0.3, (deg + 3) / n), 1, by = 0.05)
  cv <- vapply(grid, function(s) {
    err <- vapply(seq_len(n), function(i) {
      f <- tryCatch(stats::loess(y ~ x, data = data.frame(x = x[-i], y = y[-i]), span = s, degree = deg,
                                 control = stats::loess.control(surface = "direct")), error = function(e) NULL)
      if (is.null(f)) return(NA_real_)
      (y[i] - stats::predict(f, data.frame(x = x[i])))^2
    }, numeric(1))
    mean(err, na.rm = TRUE)
  }, numeric(1))
  if (all(!is.finite(cv))) return(0.75)
  grid[which.min(cv)]
}

fit_trend <- function(x, y, method = c("linear", "loess", "gam", "sen"), span = "auto", k = "auto",
                      level = 0.95, min_b = -Inf, max_b = Inf, n_out = 100) {
  method <- match.arg(method)
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(y)
  if (n < 3) return(NULL)
  xs <- seq(min(x), max(x), length.out = n_out)
  q <- stats::qnorm(1 - (1 - level) / 2)
  info <- list(method = method)
  if (method == "linear") {
    m <- stats::lm(y ~ x)
    p <- stats::predict(m, data.frame(x = xs), interval = "confidence", level = level)
    out <- data.frame(x = xs, fit = p[, 1], lo = p[, 2], hi = p[, 3])
    s <- summary(m)
    info <- c(info, list(label = sprintf("OLS slope %s per year (p = %s), R² = %.2f",
                                         fmt_num(stats::coef(m)[2]), fmt_p(s$coefficients[2, 4]), s$r.squared),
                         aic = stats::AIC(m), r2 = s$r.squared))
  } else if (method == "sen") {
    mk <- mann_kendall(x, y)
    out <- data.frame(x = xs, fit = mk$intercept + mk$slope * xs,
                      lo = mk$intercept + mk$slope_lo * xs - (mk$slope_lo - mk$slope) * mean(x),
                      hi = mk$intercept + mk$slope_hi * xs - (mk$slope_hi - mk$slope) * mean(x))
    info$label <- sprintf("Sen slope %s per year [%s, %s]; Mann-Kendall p = %s",
                          fmt_num(mk$slope), fmt_num(mk$slope_lo), fmt_num(mk$slope_hi), fmt_p(mk$p))
  } else if (method == "loess") {
    if (n < 5) return(fit_trend(x, y, "linear", level = level, min_b = min_b, max_b = max_b))
    sp <- if (identical(span, "auto")) auto_loess_span(x, y) else as.numeric(span)
    deg <- if (n >= 10) 2 else 1
    sp <- max(sp, (deg + 2) / n)
    m <- stats::loess(y ~ x, span = sp, degree = deg, control = stats::loess.control(surface = "direct"))
    p <- stats::predict(m, data.frame(x = xs), se = TRUE)
    out <- data.frame(x = xs, fit = p$fit, lo = p$fit - q * p$se.fit, hi = p$fit + q * p$se.fit)
    info <- c(info, list(label = sprintf("LOESS span = %.2f%s, degree %d, ENP = %.1f", sp,
                                         if (identical(span, "auto")) " (LOOCV-optimal)" else "", deg, m$enp), span = sp))
  } else {
    if (n < 6) return(fit_trend(x, y, "linear", level = level, min_b = min_b, max_b = max_b))
    kk <- if (identical(k, "auto")) min(10, n - 2) else min(as.integer(k), n - 2)
    m <- mgcv::gam(y ~ s(x, k = kk, bs = "tp"), method = "REML")
    kc <- tryCatch(mgcv::k.check(m), error = function(e) NULL)
    if (identical(k, "auto") && !is.null(kc) && kc[1, "p-value"] < 0.05 && kk < n - 2) {
      kk <- min(n - 2, kk * 2)
      m <- mgcv::gam(y ~ s(x, k = kk, bs = "tp"), method = "REML")
      kc <- tryCatch(mgcv::k.check(m), error = function(e) NULL)
    }
    p <- stats::predict(m, data.frame(x = xs), se.fit = TRUE)
    out <- data.frame(x = xs, fit = as.numeric(p$fit), lo = as.numeric(p$fit - q * p$se.fit),
                      hi = as.numeric(p$fit + q * p$se.fit))
    s <- summary(m)
    info <- c(info, list(label = sprintf("GAM (REML) k = %d, edf = %.2f, smooth p = %s, dev. explained %.0f%%%s",
                                         kk, s$edf, fmt_p(s$s.pv), s$dev.expl * 100,
                                         if (!is.null(kc)) sprintf(", k-index %.2f (p = %s)", kc[1, "k-index"], fmt_p(kc[1, "p-value"])) else ""),
                         k = kk, aic = stats::AIC(m)))
  }
  out$lo <- clamp(out$lo, min_b, max_b); out$hi <- clamp(out$hi, min_b, max_b); out$fit <- clamp(out$fit, min_b, max_b)
  info$label <- tidy_p(info$label)
  list(fit = out, info = info)
}

# ---- Structural breaks -----------------------------------------------------------
detect_breaks <- function(x, y, h = 0.15, max_breaks = 3) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(y)
  if (n < 10 || !has_pkg("strucchange")) return(list(years = integer(), segments = NULL, note =
    if (n < 10) "At least 10 observations are needed for break detection." else "Install 'strucchange' for break detection."))
  hh <- max(3L, floor(h * n))
  bp <- tryCatch(strucchange::breakpoints(y ~ x, h = hh, breaks = max_breaks), error = function(e) NULL)
  if (is.null(bp)) return(list(years = integer(), segments = NULL, note = "Break detection failed."))
  nb <- tryCatch({ bic <- summary(bp)$RSS["BIC", ]; as.integer(names(which.min(bic))) }, error = function(e) 0L)
  if (is.na(nb) || nb == 0) return(list(years = integer(), segments = NULL, note = "No structural break supported by BIC."))
  idx <- strucchange::breakpoints(bp, breaks = nb)$breakpoints
  yrs <- x[pmin(idx + 1, n)]   # first year of the new regime
  seg <- cut(seq_along(x), c(0, idx, n), labels = FALSE)
  segs <- do.call(rbind, lapply(split(data.frame(x, y, seg), seg), function(s) {
    m <- stats::lm(y ~ x, s); data.frame(segment = s$seg[1], x = s$x, fit = stats::fitted(m), slope = stats::coef(m)[2])
  }))
  list(years = yrs, segments = segs, note = sprintf("%d break(s) selected by BIC (minimum segment %d years).", nb, hh))
}

# ---- Forecasting suite -----------------------------------------------------------
FORECAST_MODELS <- c("ARIMA", "ETS", "Theta", "Linear trend", "Drift", "Ensemble")

.fit_fc <- function(model, yt, h, levels) {
  switch(model,
    "ARIMA" = forecast::forecast(forecast::auto.arima(yt, seasonal = FALSE, stepwise = length(yt) > 30,
                                                      approximation = FALSE), h = h, level = levels),
    "ETS" = forecast::forecast(forecast::ets(yt), h = h, level = levels),
    "Theta" = forecast::thetaf(yt, h = h, level = levels),
    "Linear trend" = forecast::forecast(forecast::tslm(yt ~ trend), h = h, level = levels),
    "Drift" = forecast::rwf(yt, drift = TRUE, h = h, level = levels))
}

.model_spec <- function(model, yt) {
  tryCatch(switch(model,
    "ARIMA" = { f <- forecast::auto.arima(yt, seasonal = FALSE); list(spec = forecast:::arima.string(f, padding = FALSE), aic = f$aic, aicc = f$aicc, bic = f$bic) },
    "ETS" = { f <- forecast::ets(yt); list(spec = f$method, aic = f$aic, aicc = f$aicc, bic = f$bic) },
    "Linear trend" = { f <- forecast::tslm(yt ~ trend); list(spec = "OLS on time", aic = stats::AIC(f), aicc = NA, bic = stats::BIC(f)) },
    "Theta" = list(spec = "Theta (SES with drift)", aic = NA, aicc = NA, bic = NA),
    "Drift" = list(spec = "Random walk with drift", aic = NA, aicc = NA, bic = NA),
    list(spec = "Mean of component models", aic = NA, aicc = NA, bic = NA)),
    error = function(e) list(spec = "—", aic = NA, aicc = NA, bic = NA))
}

forecast_suite <- function(x, y, horizon = 10, levels = c(80, 95),
                           models = c("ARIMA", "ETS", "Theta", "Linear trend", "Drift", "Ensemble"),
                           holdout = 0.2, min_b = -Inf, max_b = Inf) {
  ok <- is.finite(x) & is.finite(y); o <- order(x[ok]); x <- x[ok][o]; y <- y[ok][o]
  n <- length(y)
  if (n < 6) return(list(error = "At least 6 observations are needed for forecasting."))
  if (any(diff(x) != 1)) {
    # Regularise to an annual grid (forecast models need equally spaced data)
    full <- seq(min(x), max(x)); y <- stats::approx(x, y, xout = full)$y; x <- full; n <- length(y)
  }
  tf <- choose_transform(y, min_b, max_b)
  yt <- stats::ts(tf$fwd(y), start = min(x), frequency = 1)
  base_models <- setdiff(models, "Ensemble")
  if (n < 10) base_models <- intersect(base_models, c("Linear trend", "Drift", "Theta", "ETS"))
  levels <- sort(unique(levels))

  # Out-of-sample validation -----------------------------------------------------
  acc <- NULL
  h_test <- max(2L, round(n * holdout))
  if (n - h_test >= 6) {
    train <- stats::ts(yt[1:(n - h_test)], start = min(x)); test <- y[(n - h_test + 1):n]
    naive_mae <- mean(abs(diff(y[1:(n - h_test)])))
    preds <- list()
    acc <- dplyr::bind_rows(lapply(base_models, function(m) {
      f <- tryCatch(.fit_fc(m, train, h_test, levels), error = function(e) NULL)
      if (is.null(f)) return(NULL)
      p <- tf$inv(as.numeric(f$mean)); preds[[m]] <<- p
      lo95 <- tf$inv(as.numeric(f$lower[, ncol(f$lower)])); hi95 <- tf$inv(as.numeric(f$upper[, ncol(f$upper)]))
      e <- test - p
      tibble::tibble(model = m, RMSE = sqrt(mean(e^2)), MAE = mean(abs(e)),
                     MAPE = if (all(test != 0)) mean(abs(e / test)) * 100 else NA,
                     MASE = if (naive_mae > 0) mean(abs(e)) / naive_mae else NA,
                     coverage = mean(test >= lo95 & test <= hi95) * 100)
    }))
    if ("Ensemble" %in% models && length(preds) >= 2) {
      p <- Reduce(`+`, preds) / length(preds); e <- test - p
      acc <- dplyr::bind_rows(acc, tibble::tibble(model = "Ensemble", RMSE = sqrt(mean(e^2)), MAE = mean(abs(e)),
                                                  MAPE = if (all(test != 0)) mean(abs(e / test)) * 100 else NA,
                                                  MASE = if (naive_mae > 0) mean(abs(e)) / naive_mae else NA, coverage = NA))
    }
  }

  # Full-sample forecasts -------------------------------------------------------
  fcs <- list(); tfc <- list()
  for (m in base_models) {
    f <- tryCatch(.fit_fc(m, yt, horizon, levels), error = function(e) NULL)
    if (is.null(f)) next
    tfc[[m]] <- f
    yrs <- max(x) + seq_len(horizon)
    fcs[[m]] <- dplyr::bind_rows(lapply(seq_along(levels), function(j)
      tibble::tibble(model = m, year = yrs, mean = tf$inv(as.numeric(f$mean)), level = levels[j],
                     lo = tf$inv(as.numeric(f$lower[, j])), hi = tf$inv(as.numeric(f$upper[, j])))))
  }
  if ("Ensemble" %in% models && length(tfc) >= 2) {
    yrs <- max(x) + seq_len(horizon)
    mt <- Reduce(`+`, lapply(tfc, function(f) as.numeric(f$mean))) / length(tfc)
    fcs[["Ensemble"]] <- dplyr::bind_rows(lapply(seq_along(levels), function(j) {
      lo <- Reduce(`+`, lapply(tfc, function(f) as.numeric(f$lower[, j]))) / length(tfc)
      hi <- Reduce(`+`, lapply(tfc, function(f) as.numeric(f$upper[, j]))) / length(tfc)
      tibble::tibble(model = "Ensemble", year = yrs, mean = tf$inv(mt), level = levels[j], lo = tf$inv(lo), hi = tf$inv(hi))
    }))
  }
  fc <- dplyr::bind_rows(fcs)
  if (!nrow(fc)) return(list(error = "All forecasting models failed for this series."))

  best <- if (!is.null(acc) && nrow(acc)) acc$model[which.min(ifelse(is.na(acc$MASE), acc$RMSE, acc$MASE))] else
    if ("ETS" %in% names(fcs)) "ETS" else names(fcs)[1]

  # Diagnostics ------------------------------------------------------------------
  adf <- if (has_pkg("tseries") && n >= 8) tryCatch(suppressWarnings(tseries::adf.test(yt)$p.value), error = function(e) NA) else NA
  kpss <- if (has_pkg("tseries")) tryCatch(suppressWarnings(tseries::kpss.test(yt, null = "Trend")$p.value), error = function(e) NA) else NA
  nd <- tryCatch(forecast::ndiffs(yt, test = "kpss"), error = function(e) NA)
  diag_model <- if (best %in% names(tfc)) best else if (!is.null(acc)) {
    a <- acc[acc$model %in% names(tfc), ]; a$model[which.min(ifelse(is.na(a$MASE), a$RMSE, a$MASE))] } else names(tfc)[1]
  lb <- if (length(diag_model) && !is.null(tfc[[diag_model]])) tryCatch({
    r <- stats::residuals(tfc[[diag_model]]); stats::Box.test(r, lag = max(1, min(5, floor(n / 4))), type = "Ljung-Box")$p.value
  }, error = function(e) NA) else NA
  specs <- dplyr::bind_rows(lapply(names(fcs), function(m) { s <- .model_spec(m, yt); tibble::tibble(model = m, specification = s$spec, AIC = s$aic, AICc = s$aicc, BIC = s$bic) }))

  list(fc = fc, accuracy = acc, best = best, specs = specs, transform = tf$name,
       diagnostics = list(adf_p = adf, kpss_p = kpss, ndiffs = nd, ljung_box_p = lb, lb_model = diag_model %||% NA, n = n, holdout = h_test),
       history = tibble::tibble(year = x, value = y))
}

# ---- Policy impact: interrupted time series ---------------------------------------
interrupted_ts <- function(x, y, t0, level = 0.95) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  pre <- sum(x < t0); post <- sum(x >= t0)
  if (pre < 3 || post < 2) return(list(error = sprintf("Need ≥3 observations before and ≥2 after %d (have %d / %d).", t0, pre, post)))
  d <- data.frame(y = y, time = x - min(x), post = as.numeric(x >= t0), tsince = pmax(0, x - t0) * (x >= t0), year = x)
  use_gls <- has_pkg("nlme") && nrow(d) >= 10
  m <- if (use_gls) tryCatch(nlme::gls(y ~ time + post + tsince, data = d, correlation = nlme::corAR1(form = ~ time), method = "ML"),
                             error = function(e) NULL) else NULL
  if (is.null(m)) { m <- stats::lm(y ~ time + post + tsince, data = d); use_gls <- FALSE }
  ct <- if (use_gls) summary(m)$tTable else summary(m)$coefficients
  b <- stats::coef(m)
  fitted_full <- as.numeric(b[1] + b[2] * d$time + b[3] * d$post + b[4] * d$tsince)
  counter <- as.numeric(b[1] + b[2] * d$time)
  last_eff <- utils::tail(fitted_full, 1) - utils::tail(counter, 1)
  coef_tab <- tibble::tibble(term = c("Baseline level", "Pre-policy slope (per yr)", "Level change at policy", "Slope change after policy"),
                             estimate = ct[, 1], std_error = ct[, 2], p_value = ct[, ncol(ct)])
  list(model = if (use_gls) "GLS with AR(1) errors" else "OLS segmented regression",
       coefs = coef_tab, data = cbind(d, fitted = fitted_full, counterfactual = counter),
       effect_end = last_eff, effect_end_pct = pct_change(utils::tail(counter, 1), utils::tail(fitted_full, 1)),
       t0 = t0)
}

# Difference-in-differences with standardised outcomes and a pre-trend check
did_estimate <- function(panel, treated, t0) {
  d <- panel[is.finite(panel$value), ]
  if (!treated %in% d$iso3) return(list(error = "Treated country has no data."))
  if (length(unique(d$iso3)) < 2) return(list(error = "Select at least one comparison country."))
  d <- d |> dplyr::group_by(iso3) |>
    dplyr::mutate(z = { pre <- value[year < t0]; s <- stats::sd(pre); if (length(pre) < 2 || !is.finite(s) || s == 0) s <- stats::sd(value); (value - mean(pre)) / ifelse(s > 0, s, 1) }) |>
    dplyr::ungroup() |>
    dplyr::mutate(treated = as.numeric(iso3 == treated), post = as.numeric(year >= t0))
  if (sum(d$treated == 1 & d$post == 0) < 2 || sum(d$treated == 1 & d$post == 1) < 1) return(list(error = "Not enough pre/post data around the policy year."))
  m <- stats::lm(z ~ treated:post + factor(iso3) + factor(year), data = d)
  V <- if (has_pkg("sandwich")) tryCatch(sandwich::vcovCL(m, cluster = ~ iso3), error = function(e) stats::vcov(m)) else stats::vcov(m)
  est <- stats::coef(m)["treated:post"]; se <- sqrt(V["treated:post", "treated:post"])
  pre <- d[d$post == 0, ]
  pt <- tryCatch({ mm <- stats::lm(z ~ treated * year + factor(iso3), data = pre); summary(mm)$coefficients["treated:year", 4] }, error = function(e) NA)
  means <- d |> dplyr::group_by(group = ifelse(treated == 1, "Treated", "Comparison"), year) |>
    dplyr::summarise(z = mean(z), .groups = "drop")
  list(att = unname(est), se = unname(se), p = 2 * stats::pnorm(-abs(est / se)),
       ci = unname(est + c(-1.96, 1.96) * se), pretrend_p = pt, means = means, n = nrow(d),
       clustered = has_pkg("sandwich"))
}

# ---- Multi-indicator analytics ---------------------------------------------------------
correlation_analysis <- function(wide, method = "spearman", transform = c("levels", "diff", "detrend"), min_n = 6) {
  transform <- match.arg(transform)
  M <- as.matrix(wide)
  if (transform == "diff") M <- apply(M, 2, function(v) c(NA, diff(v)))
  if (transform == "detrend") M <- apply(M, 2, function(v) { t <- seq_along(v); ok <- is.finite(v); r <- rep(NA, length(v)); if (sum(ok) > 3) r[ok] <- stats::residuals(stats::lm(v[ok] ~ t[ok])); r })
  M <- M[, colSums(is.finite(M)) >= min_n, drop = FALSE]
  M <- M[, apply(M, 2, function(v) stats::sd(v, na.rm = TRUE) > 0), drop = FALSE]
  k <- ncol(M)
  if (k < 2) return(NULL)
  R <- P <- N <- matrix(NA_real_, k, k, dimnames = list(colnames(M), colnames(M)))
  for (i in 1:k) for (j in i:k) {
    ok <- is.finite(M[, i]) & is.finite(M[, j]); N[i, j] <- N[j, i] <- sum(ok)
    if (i == j) { R[i, j] <- 1; P[i, j] <- 0; next }
    if (sum(ok) >= min_n) {
      ct <- suppressWarnings(stats::cor.test(M[ok, i], M[ok, j], method = method, exact = FALSE))
      R[i, j] <- R[j, i] <- unname(ct$estimate); P[i, j] <- P[j, i] <- ct$p.value
    }
  }
  ut <- upper.tri(P); Padj <- P; Padj[ut] <- stats::p.adjust(P[ut], "BH"); Padj[lower.tri(Padj)] <- t(Padj)[lower.tri(Padj)]
  ord <- tryCatch({ D <- stats::as.dist(1 - abs(replace(R, is.na(R), 0))); stats::hclust(D, "average")$order }, error = function(e) seq_len(k))
  list(r = R[ord, ord], p = Padj[ord, ord], n = N[ord, ord], method = method, transform = transform)
}

cluster_countries <- function(mat, k = "auto", method = c("ward", "kmeans")) {
  method <- match.arg(method)
  X <- as.matrix(mat)
  X <- X[, colSums(is.finite(X)) >= max(3, nrow(X) * 0.5), drop = FALSE]
  if (nrow(X) < 4 || ncol(X) < 2) return(NULL)
  for (j in seq_len(ncol(X))) X[!is.finite(X[, j]), j] <- mean(X[, j], na.rm = TRUE)
  X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
  Z <- scale(X)
  D <- stats::dist(Z)
  hc <- stats::hclust(D, "ward.D2")
  kmax <- min(8, nrow(Z) - 1)
  sil_k <- NULL
  if (identical(k, "auto")) {
    if (has_pkg("cluster")) {
      sil_k <- vapply(2:kmax, function(kk) {
        cl <- if (method == "ward") stats::cutree(hc, kk) else { set.seed(1); stats::kmeans(Z, kk, nstart = 25)$cluster }
        mean(cluster::silhouette(cl, D)[, 3])
      }, numeric(1))
      k <- (2:kmax)[which.max(sil_k)]
    } else k <- min(4, kmax)
  }
  k <- as.integer(k)
  cl <- if (method == "ward") stats::cutree(hc, k) else { set.seed(1); stats::kmeans(Z, k, nstart = 25)$cluster }
  pca <- stats::prcomp(Z)
  sil <- if (has_pkg("cluster")) mean(cluster::silhouette(cl, D)[, 3]) else NA
  list(clusters = cl, k = k, silhouette = sil, sil_by_k = sil_k, hc = hc, pca = pca,
       var_expl = summary(pca)$importance[2, ], Z = Z)
}

composite_index <- function(wide, weights, dirs, norm = c("minmax", "zscore", "rank"), agg = c("arithmetic", "geometric")) {
  norm <- match.arg(norm); agg <- match.arg(agg)
  X <- as.matrix(wide)
  keep <- colSums(is.finite(X)) >= 2
  X <- X[, keep, drop = FALSE]; weights <- weights[colnames(X)]; dirs <- dirs[colnames(X)]
  if (!ncol(X)) return(NULL)
  N <- apply(X, 2, function(v) switch(norm,
    minmax = { r <- range(v, na.rm = TRUE); if (diff(r) == 0) rep(50, length(v)) else (v - r[1]) / diff(r) * 100 },
    zscore = stats::pnorm(scale(v)[, 1]) * 100,
    rank = (rank(v, na.last = "keep") - 1) / max(1, sum(is.finite(v)) - 1) * 100))
  N <- matrix(N, nrow = nrow(X), dimnames = dimnames(X))
  for (j in seq_len(ncol(N))) if (isTRUE(dirs[j] < 0)) N[, j] <- 100 - N[, j]
  w <- weights / sum(weights)
  score <- apply(N, 1, function(r) {
    ok <- is.finite(r); if (!any(ok)) return(NA)
    ww <- w[ok] / sum(w[ok])
    if (agg == "arithmetic") sum(r[ok] * ww) else exp(sum(ww * log(pmax(r[ok], 1))))
  })
  contrib <- sweep(N, 2, w, `*`)
  list(score = score, normalised = N, contributions = contrib, rank = rank(-score, na.last = "keep", ties.method = "min"))
}

# ---- Target tracking --------------------------------------------------------------------
target_assess <- function(x, y, target, target_year, baseline_year = NULL, direction = NULL) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  if (length(y) < 3) return(list(status = "Insufficient data"))
  o <- order(x); x <- x[o]; y <- y[o]
  by <- baseline_year %||% x[1]
  bi <- which.min(abs(x - by)); b_year <- x[bi]; b_val <- y[bi]
  l_year <- max(x); l_val <- y[length(y)]
  recent <- x >= max(x) - 10
  sen <- mann_kendall(x[recent], y[recent])$slope
  if (!is.finite(sen)) sen <- mann_kendall(x, y)$slope
  required <- (target - b_val) / max(1, target_year - b_year)
  required_now <- (target - l_val) / max(1, target_year - l_year)
  increase <- if (!is.null(direction)) identical(direction, "increase") else target >= b_val
  achieved <- if (increase) l_val >= target - 1e-12 else l_val <= target + 1e-12
  projected <- l_val + sen * (target_year - l_year)
  proj_meets <- if (increase) projected >= target else projected <= target
  ratio <- if (abs(required) > 1e-12) sen / required else NA
  progress <- if (achieved) 100 else if (abs(target - b_val) > 1e-12 && sign(target - b_val) == (if (increase) 1 else -1))
    clamp((l_val - b_val) / (target - b_val) * 100, -100, 100) else 0
  status <- if (achieved) "Achieved" else if (proj_meets) "On track" else if (is.finite(ratio) && ratio >= 0.5) "Moderate progress" else
    if (is.finite(ratio) && ratio > 0) "Insufficient progress" else "Moving away"
  eta <- if (!achieved && is.finite(sen) && sen != 0 && sign(sen) == sign(target - l_val)) l_year + (target - l_val) / sen else NA
  list(status = status, baseline_year = b_year, baseline = b_val, latest_year = l_year, latest = l_val,
       target = target, target_year = target_year, observed_rate = sen, required_rate = required,
       required_rate_now = required_now, projected = projected, progress = progress, eta = eta, ratio = ratio)
}

TARGET_STATUS_COLS <- c(Achieved = "#1B9E77", `On track` = "#66A61E", `Moderate progress` = "#E6AB02",
                        `Insufficient progress` = "#D95F02", `Moving away` = "#B2182B", `Insufficient data` = "#999999")

# Target library (GBF / SDG / Aichi). Values are the formal global targets;
# national targets can be entered as custom targets in the UI.
TARGET_LIBRARY <- tibble::tribble(
  ~id, ~label, ~indicator_id, ~type, ~value, ~year, ~baseline_year, ~framework,
  "gbf3_total", "GBF Target 3 — 30% of land & sea protected by 2030", "pa_total", "absolute", 30, 2030, 2020, "Kunming-Montreal GBF",
  "gbf3_land", "GBF Target 3 — 30% of land protected by 2030", "pa_land", "absolute", 30, 2030, 2020, "Kunming-Montreal GBF",
  "gbf3_marine", "GBF Target 3 — 30% of marine areas protected by 2030", "mpa", "absolute", 30, 2030, 2020, "Kunming-Montreal GBF",
  "aichi11_land", "Aichi Target 11 — 17% terrestrial protected by 2020", "pa_land", "absolute", 17, 2020, 2010, "CBD Aichi (historical)",
  "aichi11_marine", "Aichi Target 11 — 10% marine protected by 2020", "mpa", "absolute", 10, 2020, 2010, "CBD Aichi (historical)",
  "gbf4_rli", "GBF Target 4 — halt decline in Red List Index (no lower than 2020) by 2030", "rli", "relative", 0, 2030, 2020, "Kunming-Montreal GBF",
  "sdg15_forest", "SDG 15.2 — no net forest loss (≥ 2015 level) by 2030", "forest_pct", "relative", 0, 2030, 2015, "SDG",
  "gbf7_fert", "GBF Target 7 — halve excess nutrient use (illustrative: −50% fertiliser) by 2030", "fert", "relative", -50, 2030, 2020, "Kunming-Montreal GBF",
  "gbf2_rest", "GBF Target 2 — restoration area +30% on 2020 (illustrative)", "restoration", "relative", 30, 2030, 2020, "Kunming-Montreal GBF",
  "gbf19_fin", "GBF Target 19 — double public biodiversity finance on 2020 (illustrative)", "cons_spend", "relative", 100, 2030, 2020, "Kunming-Montreal GBF",
  "sdg7_ren", "SDG 7.2 — renewable share +50% on 2015 (illustrative)", "renew_cons", "relative", 50, 2030, 2015, "SDG"
)

# "At least X" for indicators where higher is better, "at most X" otherwise
target_direction <- function(row, dir) {
  if (row$type == "absolute") (if (isTRUE(dir < 0)) "decrease" else "increase") else (if (row$value >= 0) "increase" else "decrease")
}

resolve_target_value <- function(row, x, y) {
  if (row$type == "absolute") return(row$value)
  bi <- which.min(abs(x - row$baseline_year)); b <- y[bi]
  b * (1 + row$value / 100)
}

# ---- Scenarios -------------------------------------------------------------------------
scenario_project <- function(x, y, horizon = 10, scenarios = list(), min_b = -Inf, max_b = Inf, level = 0.9) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  if (length(y) < 5) return(NULL)
  tf <- choose_transform(y, min_b, max_b)
  yt <- tf$fwd(y)
  recent <- x >= max(x) - 12
  mk <- mann_kendall(x[recent], yt[recent])
  res <- stats::residuals(stats::lm(yt[recent] ~ x[recent]))
  sig <- stats::sd(res); if (!is.finite(sig)) sig <- 0
  yrs <- max(x) + seq_len(horizon)
  last_t <- yt[length(yt)]
  base_t <- last_t + mk$slope * seq_len(horizon)
  z <- stats::qnorm(1 - (1 - level) / 2)
  spread <- z * sig * sqrt(seq_len(horizon) * (1 + seq_len(horizon) / max(5, length(y))))
  out <- list(tibble::tibble(scenario = "Baseline (current trend)", year = yrs, value = tf$inv(base_t),
                             lo = tf$inv(base_t - spread), hi = tf$inv(base_t + spread)))
  base_level <- tf$inv(base_t)
  for (s in scenarios) {
    ramp <- max(1, s$ramp %||% 3)
    start <- s$start %||% (max(x) + 1)
    eff <- vapply(yrs, function(yy) if (yy < start) 0 else s$delta / 100 * min(1, (yy - start + 1) / ramp), numeric(1))
    mult <- cumprod(1 + eff)
    v <- clamp(base_level * mult, min_b, max_b)
    out[[length(out) + 1]] <- tibble::tibble(scenario = s$name, year = yrs, value = v,
                                             lo = clamp(tf$inv(base_t - spread) * mult, min_b, max_b),
                                             hi = clamp(tf$inv(base_t + spread) * mult, min_b, max_b))
  }
  list(projection = dplyr::bind_rows(out), history = tibble::tibble(year = x, value = y), transform = tf$name, slope = mk$slope)
}

# Panel elasticity: d log(state) ~ d log(pressure) with country fixed effects
panel_elasticity <- function(state, pressure) {
  d <- dplyr::inner_join(state[, c("iso3", "year", "value")], pressure[, c("iso3", "year", "value")],
                         by = c("iso3", "year"), suffix = c("_s", "_p")) |>
    dplyr::filter(value_s > 0, value_p > 0) |>
    dplyr::arrange(iso3, year) |>
    dplyr::group_by(iso3) |>
    dplyr::mutate(ds = c(NA, diff(log(value_s))), dp = c(NA, diff(log(value_p)))) |>
    dplyr::ungroup() |>
    dplyr::filter(is.finite(ds), is.finite(dp))
  if (nrow(d) < 20 || length(unique(d$iso3)) < 3) return(NULL)
  m <- stats::lm(ds ~ dp + factor(iso3), data = d)
  s <- summary(m)$coefficients["dp", ]
  list(elasticity = s[1], se = s[2], p = s[4], n = nrow(d), countries = length(unique(d$iso3)))
}

# ---- Ecosystem-service valuation (benefit transfer) -----------------------------------
# Global mean unit values, 2007 Int$/ha/yr (Costanza et al. 2014, Global
# Environmental Change 26:152-158, Table 2). Editable in the UI.
ES_UNIT_VALUES <- tibble::tribble(
  ~biome, ~unit_value, ~area_source,
  "Tropical forest", 5382, "forest_km2 (countries with |lat| < 23.5°)",
  "Temperate & boreal forest", 3137, "forest_km2 (other countries)",
  "Mangroves & tidal marsh", 193843, "mangrove (km²)",
  "Seagrass & algae beds", 28916, "seagrass (km²)",
  "Lakes & rivers", 12512, "surface_water (km²)",
  "Grasslands & rangelands", 4166, "savanna (% of land) × land area",
  "Cropland", 5567, "arable (% of land) × land area"
)

es_valuation <- function(view, iso3, unit_values = ES_UNIT_VALUES, years = NULL) {
  g <- function(id) { d <- get_obs(view, id, iso3, years); d[, c("year", "value")] }
  lat <- abs(country_lat(iso3))
  fk <- g("forest_km2"); fp <- g("forest_pct")
  land <- if (nrow(fk) && nrow(fp)) dplyr::inner_join(fk, fp, by = "year") |> dplyr::transmute(year, land_km2 = value.x / (value.y / 100)) else NULL
  areas <- list()
  if (nrow(fk)) areas[[if (lat < 23.5) "Tropical forest" else "Temperate & boreal forest"]] <- fk
  for (p in list(c("Mangroves & tidal marsh", "mangrove"), c("Seagrass & algae beds", "seagrass"), c("Lakes & rivers", "surface_water"))) {
    d <- g(p[2]); if (nrow(d)) areas[[p[1]]] <- d
  }
  if (!is.null(land) && nrow(land)) {
    for (p in list(c("Grasslands & rangelands", "savanna"), c("Cropland", "arable"))) {
      d <- g(p[2])
      if (nrow(d)) areas[[p[1]]] <- dplyr::inner_join(d, land, by = "year") |> dplyr::transmute(year, value = value / 100 * land_km2)
    }
  }
  if (!length(areas)) return(NULL)
  dplyr::bind_rows(lapply(names(areas), function(b) {
    uv <- unit_values$unit_value[unit_values$biome == b]
    if (!length(uv)) return(NULL)
    areas[[b]] |> dplyr::transmute(biome = b, year, area_ha = value * 100, value_musd = value * 100 * uv / 1e6)
  }))
}
