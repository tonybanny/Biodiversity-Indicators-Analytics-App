# =============================================================================
# 01_utils.R — small, dependency-light helpers used everywhere
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

has_pkg <- function(pkg) requireNamespace(pkg, quietly = TRUE)

msg <- function(...) message(sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), paste0(...)))

# Run an expression, return `default` (and log) on error instead of crashing
safely <- function(expr, default = NULL, label = NULL) {
  tryCatch(expr, error = function(e) {
    if (!is.null(label)) msg("WARN ", label, ": ", conditionMessage(e))
    default
  })
}

clamp <- function(x, lo = -Inf, hi = Inf) pmin(pmax(x, lo), hi)

# Deterministic integer seed from any string (stable across sessions/platforms)
hash_seed <- function(...) {
  s <- paste(..., sep = "|")
  v <- utf8ToInt(s)
  as.integer((sum(v * seq_along(v) * 31L) + length(v) * 7919L) %% .Machine$integer.max)
}

# Deterministic uniform number in [0,1) from strings — used to give every
# country a stable (not random-per-run) position inside a plausible range.
hash_unif <- function(...) {
  set.seed(hash_seed(...))
  stats::runif(1)
}

# Percent change that never divides by ~0 and is meaningful for negative bases
pct_change <- function(first, last) {
  if (length(first) == 0 || length(last) == 0) return(NA_real_)
  if (is.na(first) || is.na(last) || abs(first) < 1e-12) return(NA_real_)
  (last - first) / abs(first) * 100
}

# Human-friendly number formatting (1.2k, 3.4M, 0.812)
fmt_num <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.na(v)) return("—")
    a <- abs(v)
    if (a >= 1e9) return(paste0(formatC(v / 1e9, format = "f", digits = 1), "B"))
    if (a >= 1e6) return(paste0(formatC(v / 1e6, format = "f", digits = 1), "M"))
    if (a >= 1e4) return(paste0(formatC(v / 1e3, format = "f", digits = 1), "k"))
    if (a >= 100) return(formatC(v, format = "f", digits = 0, big.mark = ","))
    if (a >= 1)   return(formatC(v, format = "f", digits = min(digits, 2)))
    formatC(v, format = "g", digits = max(2, digits + 1))
  }, character(1))
}

fmt_pct <- function(x, digits = 1, sign = TRUE) {
  ifelse(is.na(x), "—",
         paste0(if (sign) ifelse(x > 0, "+", "") else "", formatC(x, format = "f", digits = digits), "%"))
}

fmt_p <- function(p) {
  ifelse(is.na(p), "—", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
}
# Tidy "p = <0.001" into "p < 0.001" in any assembled sentence
tidy_p <- function(x) gsub("p = <", "p < ", x, fixed = TRUE)

slugify <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT"))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

# Accessible palettes ----------------------------------------------------------
# Okabe–Ito: distinguishable for the common forms of colour-vision deficiency
OKABE_ITO <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7",
               "#56B4E9", "#F0E442", "#000000", "#999999")
# Extended qualitative palette (Okabe-Ito first, then Paul Tol muted)
QUAL_PAL <- c(OKABE_ITO[c(1:6, 8)], "#332288", "#88CCEE", "#44AA99", "#117733",
              "#999933", "#DDCC77", "#CC6677", "#882255", "#AA4499", "#6699CC", "#AA4466")
DASHES   <- c("solid", "dash", "dot", "dashdot", "longdash", "longdashdot")
SYMBOLS  <- c("circle", "square", "diamond", "triangle-up", "x", "star", "cross", "triangle-down", "hexagon")

pal_qual <- function(n) rep_len(QUAL_PAL, n)

# Brand colours (also used in CSS)
BRAND <- list(
  forest = "#0B6E4F", leaf = "#2FA36B", sea = "#0072B2", sand = "#E9C46A",
  coral = "#D55E00", ink = "#14213D", mist = "#F4F7F5", plum = "#6C4AB6"
)

STATUS_COLS <- c(Improving = "#1B9E77", Stable = "#7570B3", Deteriorating = "#D95F02",
                 Increasing = "#4477AA", Decreasing = "#AA7744", `Insufficient data` = "#999999")
STATUS_ICONS <- c(Improving = "▲", Stable = "◆", Deteriorating = "▼",
                  Increasing = "\u2197", Decreasing = "\u2198", `Insufficient data` = "○")

DATA_TYPE_LABELS <- c(observed = "Observed", modelled = "Modelled (illustrative)",
                      user = "User-supplied", imputed = "Gap-filled")

# HTML helpers -----------------------------------------------------------------
sr_only <- function(...) htmltools::tags$span(class = "visually-hidden", ...)

info_tip <- function(text, placement = "right") {
  bslib::tooltip(
    htmltools::tags$span(shiny::icon("circle-info"), class = "info-tip", tabindex = "0",
                         `aria-label` = text, role = "img"),
    text, placement = placement
  )
}

badge <- function(text, kind = "secondary", title = NULL) {
  htmltools::tags$span(class = paste0("badge text-bg-", kind, " me-1"), title = title, text)
}

data_type_badge <- function(types) {
  types <- unique(stats::na.omit(types))
  if (!length(types)) return(NULL)
  kinds <- c(observed = "success", modelled = "warning", user = "info", imputed = "secondary")
  htmltools::tagList(lapply(types, function(t)
    badge(DATA_TYPE_LABELS[[t]] %||% t, kinds[[t]] %||% "secondary",
          title = switch(t,
            modelled = "Illustrative series generated by the platform because no open API exists. Not for citation.",
            observed = "Retrieved from the cited primary source.",
            user     = "Uploaded by a platform user.",
            imputed  = "Value interpolated across a short gap.", NULL))))
}

empty_plot <- function(message = "No data available for this selection") {
  plotly::plotly_empty(type = "scatter", mode = "markers") |>
    plotly::layout(
      annotations = list(list(text = message, showarrow = FALSE, x = 0.5, y = 0.5,
                              xref = "paper", yref = "paper", font = list(size = 15, color = "#6c757d"))),
      xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE)
}

# Tiny inline SVG sparkline (no JS, renders instantly in tiles and tables)
sparkline_svg <- function(y, width = 120, height = 32, col = "#0B6E4F") {
  y <- y[is.finite(y)]
  if (length(y) < 2) return(htmltools::HTML(""))
  r <- range(y); if (diff(r) == 0) r <- r + c(-1, 1)
  xs <- seq(2, width - 2, length.out = length(y))
  ys <- height - 3 - (y - r[1]) / diff(r) * (height - 6)
  pts <- paste(sprintf("%.1f,%.1f", xs, ys), collapse = " ")
  htmltools::HTML(sprintf(
    '<svg class="sparkline" width="%d" height="%d" viewBox="0 0 %d %d" role="img" aria-label="Trend sparkline"><polyline fill="none" stroke="%s" stroke-width="2" stroke-linejoin="round" stroke-linecap="round" points="%s"/><circle cx="%.1f" cy="%.1f" r="2.8" fill="%s"/></svg>',
    width, height, width, height, col, pts, xs[length(xs)], ys[length(ys)], col))
}

# Year helpers
year_seq <- function() seq.int(CONFIG$year_min, CONFIG$year_max)
