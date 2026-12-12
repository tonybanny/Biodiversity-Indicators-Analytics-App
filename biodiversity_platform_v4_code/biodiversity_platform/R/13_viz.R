# =============================================================================
# 13_viz.R — interactive chart library (plotly)
#
# Design rules (accessibility & consistency):
#   * Okabe-Ito / Tol palettes + redundant encodings (dash type, marker shape)
#     so no chart relies on colour alone;
#   * data provenance is visible in every series (observed = filled marker,
#     modelled = open diamond + dashed line, user = square, gap-filled = hollow);
#   * every chart carries title, units, source line and an export button
#     (PNG / SVG / JPEG / WEBP, user-selectable resolution);
#   * light/dark themes follow the app's dark-mode switch.
# =============================================================================

theme_cols <- function(dark = FALSE) {
  if (dark) list(font = "#E6EDF3", grid = "rgba(255,255,255,0.09)", axis = "rgba(255,255,255,0.35)", muted = "#9AA7B3", bg = "#1b2028")
  else list(font = "#1F2933", grid = "rgba(20,33,61,0.08)", axis = "rgba(20,33,61,0.35)", muted = "#5f6b7a", bg = "#ffffff")
}

pl_theme <- function(p, dark = FALSE, title = NULL, subtitle = NULL, xlab = NULL, ylab = NULL,
                     source = NULL, legend = "h", hovermode = "x unified", log_y = FALSE, annotations = list()) {
  tc <- theme_cols(dark)
  ttl <- if (!is.null(title)) list(text = paste0("<b>", htmltools::htmlEscape(title), "</b>",
                                                 if (!is.null(subtitle)) paste0("<br><span style='font-size:12px;color:", tc$muted, "'>", htmltools::htmlEscape(subtitle), "</span>") else ""),
                                   x = 0.01, xanchor = "left", font = list(size = 16)) else NULL
  ann <- if (!is.null(source)) list(list(text = paste0("Source: ", htmltools::htmlEscape(source)), x = 0, y = -0.16, xref = "paper", yref = "paper",
                                         xanchor = "left", yanchor = "top", showarrow = FALSE, font = list(size = 10, color = tc$muted))) else list()
  args <- list(
    title = ttl,
    font = list(family = "Inter, 'Segoe UI', system-ui, sans-serif", color = tc$font, size = 12),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    xaxis = list(title = xlab, gridcolor = tc$grid, zerolinecolor = tc$axis, linecolor = tc$axis, automargin = TRUE),
    yaxis = list(title = ylab, gridcolor = tc$grid, zerolinecolor = tc$axis, linecolor = tc$axis, automargin = TRUE,
                 type = if (log_y) "log" else "-"),
    legend = if (legend == "none") list() else if (legend == "h") list(orientation = "h", x = 0, y = -0.22, font = list(size = 11))
             else list(orientation = "v", x = 1.02, xanchor = "left", y = 1, font = list(size = 11)),
    showlegend = legend != "none",
    hovermode = hovermode,
    hoverlabel = list(bgcolor = tc$bg, font = list(color = tc$font)),
    margin = list(t = if (!is.null(title)) 70 else 20, b = if (!is.null(source)) 95 else 50, l = 60, r = 25)
  )
  all_ann <- c(ann, annotations)
  if (length(all_ann)) args$annotations <- all_ann
  do.call(plotly::layout, c(list(p), args))
}

pl_config <- function(p, filename = "chart", format = "png", scale = 3) {
  p |> plotly::config(displaylogo = FALSE, responsive = TRUE,
                      toImageButtonOptions = list(format = format, filename = slugify(filename), scale = scale, width = 1200, height = 700),
                      modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

hex_alpha <- function(hex, alpha) {
  rgb <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", rgb[1], rgb[2], rgb[3], alpha)
}

MARKER_BY_TYPE <- list(
  observed = list(symbol = "circle", size = 8, dash = "solid"),
  user = list(symbol = "square", size = 8, dash = "solid"),
  modelled = list(symbol = "diamond-open", size = 8, dash = "dash"),
  imputed = list(symbol = "circle-open", size = 9, dash = "dot")
)

# ---- Single-series trend --------------------------------------------------------
chart_trend <- function(d, fit = NULL, meta, country = "", opts = list()) {
  dark <- isTRUE(opts$dark); col <- opts$color %||% BRAND$sea
  if (!nrow(d)) return(empty_plot())
  d <- d[order(d$year), ]
  p <- plotly::plot_ly()
  if (isTRUE(opts$show_reported) && any(is.finite(d$lower))) {
    dd <- d[is.finite(d$lower) & is.finite(d$upper), ]
    p <- p |> plotly::add_ribbons(data = dd, x = ~year, ymin = ~lower, ymax = ~upper, name = "Reported uncertainty",
                                  fillcolor = hex_alpha(col, 0.12), line = list(color = "transparent"), hoverinfo = "skip")
  }
  if (!is.null(fit) && isTRUE(opts$show_ci)) {
    p <- p |> plotly::add_ribbons(data = fit$fit, x = ~x, ymin = ~lo, ymax = ~hi, name = sprintf("%d%% confidence band", round((opts$level %||% 0.95) * 100)),
                                  fillcolor = hex_alpha(BRAND$coral, 0.13), line = list(color = "transparent"), hoverinfo = "skip")
  }
  p <- p |> plotly::add_lines(data = d, x = ~year, y = ~value, name = "Series", line = list(color = col, width = 2.4,
                              dash = if (all(d$data_type == "modelled")) "dash" else "solid"), hoverinfo = "skip", showlegend = FALSE)
  for (t in unique(d$data_type)) {
    s <- d[d$data_type == t, ]; mk <- MARKER_BY_TYPE[[t]] %||% MARKER_BY_TYPE$observed
    p <- p |> plotly::add_markers(data = s, x = ~year, y = ~value, name = DATA_TYPE_LABELS[[t]] %||% t,
                                  marker = list(symbol = mk$symbol, size = mk$size, color = col, line = list(color = col, width = 1.5)),
                                  text = ~paste0("<b>", year, "</b>: ", fmt_num(value, 3), " ", meta$unit, "<br>", DATA_TYPE_LABELS[t]),
                                  hovertemplate = "%{text}<extra></extra>")
  }
  if (!is.null(fit)) {
    p <- p |> plotly::add_lines(data = fit$fit, x = ~x, y = ~fit, name = paste("Trend:", fit$info$method),
                                line = list(color = BRAND$coral, width = 2.2, dash = "dash"),
                                hovertemplate = paste0("Trend %{x:.0f}: %{y:.3s}<extra></extra>"))
  }
  shapes <- list(); ann <- list()
  if (length(opts$breaks$years)) {
    for (b in opts$breaks$years) shapes[[length(shapes) + 1]] <- list(type = "line", x0 = b - 0.5, x1 = b - 0.5, y0 = 0, y1 = 1, yref = "paper",
                                                                      line = list(color = BRAND$plum, dash = "dot", width = 2))
    seg <- opts$breaks$segments
    if (!is.null(seg)) for (sg in unique(seg$segment)) {
      ss <- seg[seg$segment == sg, ]
      p <- p |> plotly::add_lines(data = ss, x = ~x, y = ~fit, name = if (sg == 1) "Regime fits (breakpoints)" else NULL,
                                  showlegend = sg == 1, legendgroup = "seg", line = list(color = BRAND$plum, width = 3), hoverinfo = "skip")
    }
  }
  pol <- opts$policies
  if (!is.null(pol) && nrow(pol)) {
    yr <- range(d$value, na.rm = TRUE)
    p <- p |> plotly::add_markers(x = pol$year, y = rep(yr[2] + diff(yr) * 0.06, nrow(pol)), name = "Policy events",
                                  marker = list(symbol = "triangle-down", size = 12, color = BRAND$forest),
                                  text = paste0("<b>", pol$year, " — ", htmltools::htmlEscape(pol$title), "</b><br>", pol$type),
                                  hovertemplate = "%{text}<extra></extra>")
    for (yy in unique(pol$year)) shapes[[length(shapes) + 1]] <- list(type = "line", x0 = yy, x1 = yy, y0 = 0, y1 = 1, yref = "paper",
                                                                      line = list(color = hex_alpha(BRAND$forest, 0.35), width = 1))
  }
  an <- opts$annotations
  if (!is.null(an) && nrow(an)) {
    for (i in seq_len(nrow(an))) {
      yv <- d$value[match(an$year[i], d$year)]
      if (is.na(yv)) yv <- stats::median(d$value)
      ann[[length(ann) + 1]] <- list(x = an$year[i], y = yv, text = htmltools::htmlEscape(an$text[i]), showarrow = TRUE, arrowhead = 2,
                                     ax = 0, ay = -40, bgcolor = hex_alpha(BRAND$sand, 0.9), bordercolor = BRAND$ink, font = list(size = 11, color = "#111"))
    }
  }
  p <- pl_theme(p, dark, title = paste(meta$name, if (nzchar(country)) paste("—", country) else ""),
                subtitle = fit$info$label %||% NULL, xlab = "Year", ylab = meta$unit, source = meta$source,
                log_y = isTRUE(opts$log_y), annotations = ann)
  p |> plotly::layout(shapes = shapes) |> pl_config(paste(meta$name, country))
}

# ---- Forecast fan chart ------------------------------------------------------------
chart_forecast <- function(fs, meta, model, show_others = TRUE, dark = FALSE, country = "") {
  if (!is.null(fs$error)) return(empty_plot(fs$error))
  h <- fs$history; fc <- fs$fc
  p <- plotly::plot_ly()
  m <- fc[fc$model == model, ]
  levs <- sort(unique(m$level), decreasing = TRUE)
  alphas <- seq(0.12, 0.32, length.out = length(levs))
  for (i in seq_along(levs)) {
    s <- m[m$level == levs[i], ]
    p <- p |> plotly::add_ribbons(data = s, x = ~year, ymin = ~lo, ymax = ~hi, name = paste0(levs[i], "% interval"),
                                  fillcolor = hex_alpha(BRAND$sea, alphas[i]), line = list(color = "transparent"),
                                  text = ~paste0(levs[i], "%: ", fmt_num(lo, 3), " – ", fmt_num(hi, 3)), hoverinfo = "text")
  }
  p <- p |> plotly::add_lines(data = h, x = ~year, y = ~value, name = "Observed", line = list(color = BRAND$ink, width = 2.4)) |>
    plotly::add_markers(data = h, x = ~year, y = ~value, marker = list(color = BRAND$ink, size = 6), showlegend = FALSE, hoverinfo = "skip")
  s <- m[m$level == levs[1], ]
  p <- p |> plotly::add_lines(data = s, x = ~year, y = ~mean, name = paste(model, "(selected)"), line = list(color = BRAND$sea, width = 3))
  if (show_others) {
    others <- setdiff(unique(fc$model), model)
    for (j in seq_along(others)) {
      o <- fc[fc$model == others[j] & fc$level == levs[1], ]
      p <- p |> plotly::add_lines(data = o, x = ~year, y = ~mean, name = others[j],
                                  line = list(color = pal_qual(8)[j + 1], width = 1.4, dash = DASHES[(j %% 5) + 2]), visible = "legendonly")
    }
  }
  p |> pl_theme(dark, title = paste("Forecast:", meta$name, if (nzchar(country)) paste("—", country) else ""),
                subtitle = paste0("Model: ", model, " · transform: ", fs$transform, " · shaded = prediction intervals"),
                xlab = "Year", ylab = meta$unit, source = meta$source) |>
    plotly::layout(shapes = list(list(type = "rect", x0 = max(h$year) + 0.5, x1 = max(fc$year) + 0.5, y0 = 0, y1 = 1, yref = "paper",
                                      fillcolor = hex_alpha(BRAND$sand, 0.08), line = list(width = 0)))) |>
    pl_config(paste("forecast", meta$name, country))
}

# ---- "Biodiversity stripes" -----------------------------------------------------------
chart_stripes <- function(d, meta, dark = FALSE, country = "") {
  d <- d[order(d$year) & is.finite(d$value), ]
  if (nrow(d) < 3) return(empty_plot("Need at least 3 years for stripes"))
  dir <- if (meta$dir == 0) 1 else meta$dir
  z <- (d$value - mean(d$value)) / max(stats::sd(d$value), 1e-12) * dir
  lim <- max(abs(z))
  plotly::plot_ly(x = d$year, y = rep("", nrow(d)), z = matrix(z, nrow = 1), type = "heatmap",
                  colorscale = list(c(0, "#67001f"), c(0.25, "#d6604d"), c(0.5, "#f7f7f7"), c(0.75, "#4393c3"), c(1, "#053061")),
                  zmin = -lim, zmax = lim, showscale = FALSE,
                  text = matrix(paste0(d$year, ": ", fmt_num(d$value, 3), " ", meta$unit), nrow = 1), hoverinfo = "text") |>
    pl_theme(dark, title = paste("Biodiversity stripes —", meta$name, if (nzchar(country)) paste("·", country) else ""),
             subtitle = if (meta$dir == 0) "Blue = above period mean, red = below" else "Blue = better than period mean, red = worse (direction-aware)",
             source = meta$source, legend = "none", hovermode = "closest") |>
    plotly::layout(xaxis = list(showgrid = FALSE), yaxis = list(showticklabels = FALSE, showgrid = FALSE)) |>
    pl_config(paste("stripes", meta$name, country))
}

# ---- Multi-country comparison ---------------------------------------------------------
chart_compare <- function(df, meta, ylab, dark = FALSE, highlight = NULL, title = NULL, subtitle = NULL) {
  if (!nrow(df)) return(empty_plot())
  cs <- unique(df$name)
  p <- plotly::plot_ly()
  for (i in seq_along(cs)) {
    s <- df[df$name == cs[i], ]; s <- s[order(s$year), ]
    hi <- !length(highlight) || s$iso3[1] %in% highlight || cs[i] %in% highlight
    col <- if (hi) pal_qual(length(cs))[i] else "rgba(150,150,150,0.45)"
    p <- p |> plotly::add_trace(data = s, x = ~year, y = ~y, type = "scatter", mode = "lines+markers", name = cs[i],
                                line = list(color = col, width = if (hi) 2.6 else 1.2, dash = DASHES[((i - 1) %% length(DASHES)) + 1]),
                                marker = list(color = col, size = 6, symbol = SYMBOLS[((i - 1) %% length(SYMBOLS)) + 1]),
                                text = ~paste0(name, " ", year, ": ", fmt_num(y, 3), ifelse(data_type == "modelled", " (modelled)", "")),
                                hovertemplate = "%{text}<extra></extra>")
  }
  p |> pl_theme(dark, title = title %||% meta$name, subtitle = subtitle, xlab = "Year", ylab = ylab, source = meta$source, legend = "v",
                hovermode = "closest") |>
    pl_config(paste("compare", meta$name))
}

chart_slope <- function(df, y1, y2, meta, dark = FALSE) {
  a <- df[df$year == y1, c("name", "y")]; b <- df[df$year == y2, c("name", "y")]
  m <- dplyr::inner_join(a, b, by = "name", suffix = c("1", "2"))
  if (!nrow(m)) return(empty_plot("No countries have values in both years"))
  m$up <- m$y2 > m$y1
  good <- if (meta$dir >= 0) m$up else !m$up
  p <- plotly::plot_ly()
  for (i in seq_len(nrow(m))) {
    col <- if (meta$dir == 0) BRAND$sea else if (good[i]) "#1B9E77" else "#D95F02"
    p <- p |> plotly::add_trace(x = c(y1, y2), y = c(m$y1[i], m$y2[i]), type = "scatter", mode = "lines+markers+text",
                                line = list(color = col, width = 2, dash = if (good[i]) "solid" else "dash"),
                                marker = list(size = 9, color = col, symbol = if (good[i]) "circle" else "triangle-down"),
                                text = c(m$name[i], ""), textposition = "middle left", name = m$name[i], showlegend = FALSE,
                                hovertemplate = paste0(m$name[i], ": %{y:.3s}<extra>%{x}</extra>"))
  }
  p |> pl_theme(dark, title = paste("Change", y1, "→", y2, ":", meta$name),
                subtitle = if (meta$dir == 0) NULL else "Solid green = improvement, dashed orange = deterioration",
                ylab = meta$unit, source = meta$source, legend = "none", hovermode = "closest") |>
    plotly::layout(xaxis = list(tickvals = c(y1, y2), range = c(y1 - (y2 - y1) * 0.45, y2 + (y2 - y1) * 0.1))) |>
    pl_config(paste("slope", meta$name))
}

chart_bump <- function(df, meta, dark = FALSE) {
  if (!nrow(df)) return(empty_plot())
  r <- df |> dplyr::group_by(year) |> dplyr::mutate(rank = rank(-(y * ifelse(meta$dir < 0, -1, 1)), ties.method = "first")) |> dplyr::ungroup()
  cs <- unique(r$name)
  p <- plotly::plot_ly()
  for (i in seq_along(cs)) {
    s <- r[r$name == cs[i], ]; s <- s[order(s$year), ]
    p <- p |> plotly::add_trace(data = s, x = ~year, y = ~rank, type = "scatter", mode = "lines+markers", name = cs[i],
                                line = list(color = pal_qual(length(cs))[i], width = 3, shape = "spline"),
                                marker = list(size = 9, color = pal_qual(length(cs))[i]),
                                text = ~paste0(name, " — rank ", rank, " (", fmt_num(y, 3), ")"), hovertemplate = "%{text}<extra>%{x}</extra>")
  }
  p |> pl_theme(dark, title = paste("Ranking over time:", meta$name), subtitle = "Rank 1 = best performer (direction-aware)",
                xlab = "Year", ylab = "Rank", source = meta$source, legend = "v", hovermode = "closest") |>
    plotly::layout(yaxis = list(autorange = "reversed", dtick = 1)) |> pl_config(paste("ranking", meta$name))
}

# Gapminder-style animated bubble chart
chart_bubble <- function(w, xmeta, ymeta, size_lab = NULL, log_x = FALSE, log_y = FALSE, dark = FALSE) {
  if (!nrow(w)) return(empty_plot("No overlapping data for these two indicators"))
  w$size <- if ("size" %in% names(w) && any(is.finite(w$size))) w$size else 1
  w$size[!is.finite(w$size)] <- stats::median(w$size, na.rm = TRUE)
  regions <- sort(unique(w$region))
  cols <- stats::setNames(pal_qual(length(regions)), regions)
  plotly::plot_ly(w, x = ~x, y = ~y, size = ~size, color = ~region, colors = cols, frame = ~year, text = ~name,
                  ids = ~name, type = "scatter", mode = "markers", sizes = c(10, 60),
                  marker = list(opacity = 0.75, line = list(width = 1, color = "#ffffff")),
                  hovertemplate = paste0("<b>%{text}</b><br>", htmltools::htmlEscape(xmeta$name), ": %{x:.3s}<br>",
                                         htmltools::htmlEscape(ymeta$name), ": %{y:.3s}<extra></extra>")) |>
    pl_theme(dark, title = paste(ymeta$name, "vs", xmeta$name), subtitle = paste("Bubble size:", size_lab %||% "constant", "· press ▶ to animate"),
             xlab = paste0(xmeta$name, " (", xmeta$unit, ")"), ylab = paste0(ymeta$name, " (", ymeta$unit, ")"),
             source = paste(unique(c(xmeta$source, ymeta$source)), collapse = "; "), legend = "v", hovermode = "closest") |>
    plotly::layout(xaxis = list(type = if (log_x) "log" else "linear"), yaxis = list(type = if (log_y) "log" else "linear")) |>
    plotly::animation_opts(frame = 700, transition = 500, redraw = FALSE) |>
    plotly::animation_slider(currentvalue = list(prefix = "Year: ", font = list(color = theme_cols(dark)$font))) |>
    pl_config("bubble chart")
}

# ---- Profiles / scorecards ----------------------------------------------------------------
chart_radar <- function(prof, dark = FALSE, title = "Biodiversity profile") {
  if (!nrow(prof)) return(empty_plot())
  p <- plotly::plot_ly(type = "scatterpolar", mode = "lines+markers")
  cs <- unique(prof$name)
  for (i in seq_along(cs)) {
    s <- prof[prof$name == cs[i], ]
    p <- p |> plotly::add_trace(r = c(s$score, s$score[1]), theta = c(s$axis, s$axis[1]), name = cs[i], fill = "toself",
                                fillcolor = hex_alpha(pal_qual(length(cs))[i], 0.15),
                                line = list(color = pal_qual(length(cs))[i], width = 2.5, dash = DASHES[((i - 1) %% 6) + 1]),
                                marker = list(symbol = SYMBOLS[((i - 1) %% 9) + 1], size = 7),
                                hovertemplate = "%{theta}: %{r:.0f}/100<extra>%{fullData.name}</extra>")
  }
  tc <- theme_cols(dark)
  p |> plotly::layout(polar = list(bgcolor = "rgba(0,0,0,0)", radialaxis = list(range = c(0, 100), gridcolor = tc$grid, tickfont = list(size = 10)),
                                   angularaxis = list(gridcolor = tc$grid, tickfont = list(size = 11))),
                      font = list(color = tc$font, family = "Inter, system-ui, sans-serif"), paper_bgcolor = "rgba(0,0,0,0)",
                      title = list(text = paste0("<b>", title, "</b><br><span style='font-size:12px;color:", tc$muted,
                                                 "'>Percentile among monitored countries, direction-aligned (100 = best)</span>"), x = 0.01),
                      legend = list(orientation = "h", y = -0.1), margin = list(t = 80)) |>
    pl_config(title)
}

chart_scorecard <- function(df, dark = FALSE, title = "Indicator scorecard") {
  if (!nrow(df)) return(empty_plot())
  df <- df |> dplyr::group_by(label) |>
    dplyr::mutate(z = { s <- stats::sd(value); if (!is.finite(s) || s == 0) 0 * value else (value - mean(value)) / s * ifelse(dir[1] == 0, 1, dir[1]) }) |>
    dplyr::ungroup()
  wide <- tidyr::pivot_wider(df[, c("label", "year", "z")], names_from = year, values_from = z)
  raw <- tidyr::pivot_wider(df[, c("label", "year", "value")], names_from = year, values_from = value)
  yrs <- as.integer(names(wide)[-1]); o <- order(yrs)
  Z <- as.matrix(wide[, -1])[, o, drop = FALSE]; R <- as.matrix(raw[, -1])[, o, drop = FALSE]
  txt <- matrix(paste0(rep(wide$label, ncol(Z)), "<br>", rep(sort(yrs), each = nrow(Z)), ": ", fmt_num(as.vector(R), 3)), nrow = nrow(Z))
  plotly::plot_ly(x = sort(yrs), y = wide$label, z = Z, type = "heatmap", text = txt, hoverinfo = "text", zmid = 0,
                  colorscale = list(c(0, "#b2182b"), c(0.5, "#f7f7f7"), c(1, "#2166ac")),
                  colorbar = list(title = "z (aligned)", len = 0.6)) |>
    pl_theme(dark, title = title, subtitle = "Standardised within indicator; blue = better than the indicator's own average, red = worse",
             legend = "none", hovermode = "closest") |>
    plotly::layout(yaxis = list(automargin = TRUE, tickfont = list(size = 10)), xaxis = list(dtick = 2)) |>
    pl_config(title)
}

chart_corr <- function(cr, labels, dark = FALSE) {
  if (is.null(cr)) return(empty_plot("Need at least two indicators with ≥6 overlapping observations"))
  lab <- labels[rownames(cr$r)]; lab[is.na(lab)] <- rownames(cr$r)[is.na(lab)]
  stars <- ifelse(cr$p < 0.001, "***", ifelse(cr$p < 0.01, "**", ifelse(cr$p < 0.05, "*", "")))
  txt <- matrix(paste0(sprintf("%.2f", cr$r), stars), nrow = nrow(cr$r))
  hov <- matrix(paste0(rep(lab, ncol(cr$r)), " × ", rep(lab, each = nrow(cr$r)), "<br>r = ", sprintf("%.2f", cr$r),
                       ", FDR p = ", fmt_p(cr$p), ", n = ", cr$n), nrow = nrow(cr$r))
  plotly::plot_ly(x = lab, y = lab, z = cr$r, type = "heatmap", zmin = -1, zmax = 1, text = hov, hoverinfo = "text",
                  colorscale = list(c(0, "#b2182b"), c(0.5, "#f7f7f7"), c(1, "#2166ac")), colorbar = list(title = "r")) |>
    pl_theme(dark, title = paste0(tools::toTitleCase(cr$method), " correlations (", cr$transform, ")"),
             subtitle = "Clustered by similarity · * p<0.05, ** p<0.01, *** p<0.001 (Benjamini-Hochberg). Correlation ≠ causation.",
             legend = "none", hovermode = "closest") |>
    plotly::add_annotations(x = rep(lab, each = length(lab)), y = rep(lab, length(lab)), text = as.vector(t(txt)),
                            showarrow = FALSE, font = list(size = if (length(lab) > 12) 8 else 10)) |>
    plotly::layout(xaxis = list(tickangle = -40, tickfont = list(size = 10)), yaxis = list(tickfont = list(size = 10), autorange = "reversed")) |>
    pl_config("correlation matrix")
}

chart_network <- function(cr, labels, threshold = 0.6, dark = FALSE) {
  if (is.null(cr)) return(empty_plot())
  k <- nrow(cr$r); th <- seq(0, 2 * pi, length.out = k + 1)[-(k + 1)]
  pos <- data.frame(id = rownames(cr$r), x = cos(th), y = sin(th))
  pos$label <- labels[pos$id]; pos$label[is.na(pos$label)] <- pos$id[is.na(pos$label)]
  p <- plotly::plot_ly()
  deg <- rep(0, k)
  for (i in 1:(k - 1)) for (j in (i + 1):k) {
    r <- cr$r[i, j]
    if (is.finite(r) && abs(r) >= threshold && cr$p[i, j] < 0.05) {
      deg[c(i, j)] <- deg[c(i, j)] + 1
      p <- p |> plotly::add_trace(x = pos$x[c(i, j)], y = pos$y[c(i, j)], type = "scatter", mode = "lines", showlegend = FALSE,
                                  line = list(color = if (r > 0) hex_alpha("#2166ac", 0.35 + 0.5 * abs(r)) else hex_alpha("#b2182b", 0.35 + 0.5 * abs(r)),
                                              width = 1 + 5 * (abs(r) - threshold) / (1 - threshold), dash = if (r > 0) "solid" else "dash"),
                                  hoverinfo = "text", text = sprintf("%s ↔ %s: r = %.2f", pos$label[i], pos$label[j], r))
    }
  }
  p |> plotly::add_trace(x = pos$x, y = pos$y, type = "scatter", mode = "markers+text", text = pos$label, textposition = "top center",
                         marker = list(size = 12 + deg * 3, color = BRAND$forest, line = list(color = "#fff", width = 2)),
                         hovertext = paste0(pos$label, " — ", deg, " strong links"), hoverinfo = "text", showlegend = FALSE,
                         textfont = list(size = 10)) |>
    pl_theme(dark, title = "Indicator network", subtitle = sprintf("Edges: |r| ≥ %.2f and FDR p < 0.05 · solid blue = positive, dashed red = negative", threshold),
             legend = "none", hovermode = "closest") |>
    plotly::layout(xaxis = list(visible = FALSE, range = c(-1.5, 1.5)), yaxis = list(visible = FALSE, range = c(-1.4, 1.4), scaleanchor = "x")) |>
    pl_config("indicator network")
}

chart_pca <- function(cl, names, labels, dark = FALSE) {
  if (is.null(cl)) return(empty_plot("Need ≥4 countries and ≥2 indicators"))
  sc <- as.data.frame(cl$pca$x[, 1:2]); sc$name <- names; sc$cluster <- paste("Cluster", cl$clusters)
  ld <- as.data.frame(cl$pca$rotation[, 1:2]); ld$id <- rownames(ld)
  ld$label <- labels[ld$id]; ld$label[is.na(ld$label)] <- ld$id[is.na(ld$label)]
  ld <- ld[order(-(ld$PC1^2 + ld$PC2^2)), ][1:min(8, nrow(ld)), ]
  mult <- max(abs(sc$PC1), abs(sc$PC2)) / max(abs(ld$PC1), abs(ld$PC2)) * 0.8
  cls <- sort(unique(sc$cluster))
  p <- plotly::plot_ly()
  for (i in seq_along(cls)) {
    s <- sc[sc$cluster == cls[i], ]
    p <- p |> plotly::add_trace(data = s, x = ~PC1, y = ~PC2, type = "scatter", mode = "markers+text", text = ~name, name = cls[i],
                                textposition = "top center", textfont = list(size = 10),
                                marker = list(size = 13, color = pal_qual(length(cls))[i], symbol = SYMBOLS[i], line = list(color = "#fff", width = 1.5)))
  }
  ann <- lapply(seq_len(nrow(ld)), function(i) list(x = ld$PC1[i] * mult, y = ld$PC2[i] * mult, ax = 0, ay = 0, xref = "x", yref = "y",
                                                    axref = "x", ayref = "y", text = ld$label[i], showarrow = TRUE, arrowhead = 2,
                                                    arrowcolor = theme_cols(dark)$muted, font = list(size = 10, color = theme_cols(dark)$muted)))
  ve <- round(cl$var_expl[1:2] * 100)
  p |> pl_theme(dark, title = sprintf("Country clusters (k = %d%s)", cl$k, if (is.finite(cl$silhouette)) sprintf(", silhouette %.2f", cl$silhouette) else ""),
                subtitle = "PCA biplot of standardised indicators; arrows = strongest loadings",
                xlab = sprintf("PC1 (%d%%)", ve[1]), ylab = sprintf("PC2 (%d%%)", ve[2]), legend = "v", hovermode = "closest",
                annotations = ann) |>
    pl_config("country clusters")
}

chart_composite <- function(ci, names, labels, dark = FALSE) {
  if (is.null(ci)) return(empty_plot())
  ord <- order(ci$score)
  C <- ci$contributions[ord, , drop = FALSE]
  p <- plotly::plot_ly()
  for (j in seq_len(ncol(C))) {
    lab <- labels[colnames(C)[j]] %||% colnames(C)[j]
    p <- p |> plotly::add_trace(x = C[, j], y = names[ord], type = "bar", orientation = "h", name = lab,
                                marker = list(color = pal_qual(ncol(C))[j]),
                                hovertemplate = paste0(lab, ": %{x:.1f} pts<extra>%{y}</extra>"))
  }
  p |> pl_theme(dark, title = "Composite index", subtitle = "Stacked = weighted contribution of each normalised indicator (0-100)",
                xlab = "Score", legend = "v", hovermode = "closest") |>
    plotly::layout(barmode = "stack", yaxis = list(categoryorder = "array", categoryarray = names[ord])) |>
    pl_config("composite index")
}

# ---- Catalogue graphics ------------------------------------------------------------------
gbf_group <- function(code) {
  if (is.na(code) || !nzchar(code)) return("No GBF mapping")
  c1 <- strsplit(code, ";")[[1]]
  t <- suppressWarnings(as.integer(sub("^T", "", c1[grepl("^T", c1)])))
  if (length(t) && !all(is.na(t))) {
    t <- min(t, na.rm = TRUE)
    return(if (t <= 8) "GBF T1-8: Reducing threats" else if (t <= 13) "GBF T9-13: Meeting people's needs" else "GBF T14-23: Tools & solutions")
  }
  paste0("GBF Goal ", c1[1])
}

chart_sankey <- function(cat, dark = FALSE) {
  cat$gbfg <- vapply(cat$gbf, gbf_group, character(1))
  l1 <- dplyr::count(cat, a = macro, b = dpsir); l2 <- dplyr::count(cat, a = dpsir, b = gbfg)
  nodes <- unique(c(l1$a, l1$b, l2$b))
  idx <- function(v) match(v, nodes) - 1
  ncol <- c(pal_qual(length(unique(cat$macro))), rep(BRAND$forest, 5), rep(BRAND$plum, length(unique(cat$gbfg))))
  plotly::plot_ly(type = "sankey", orientation = "h", arrangement = "snap",
                  node = list(label = nodes, pad = 14, thickness = 16, color = ncol[seq_along(nodes)],
                              line = list(color = "#fff", width = 0.5)),
                  link = list(source = c(idx(l1$a), idx(l2$a)), target = c(idx(l1$b), idx(l2$b)), value = c(l1$n, l2$n),
                              color = hex_alpha("#7f8c8d", 0.25))) |>
    pl_theme(dark, title = "How the indicator catalogue maps across frameworks",
             subtitle = "Macro-category → DPSIR role → Kunming-Montreal GBF target group (number of indicators)", legend = "none") |>
    pl_config("catalogue sankey")
}

chart_sunburst <- function(cat, dark = FALSE) {
  a <- dplyr::count(cat, macro); b <- dplyr::count(cat, macro, theme)
  ids <- c(a$macro, paste(b$macro, b$theme, sep = "/"), paste(cat$macro, cat$theme, cat$id, sep = "/"))
  labels <- c(a$macro, b$theme, cat$name)
  parents <- c(rep("", nrow(a)), b$macro, paste(cat$macro, cat$theme, sep = "/"))
  values <- c(a$n, b$n, rep(1, nrow(cat)))
  hov <- c(paste(a$n, "indicators"), paste(b$n, "indicators"),
           paste0(cat$unit, "<br>", feed_label(cat), "<br>DPSIR: ", cat$dpsir))
  plotly::plot_ly(type = "sunburst", ids = ids, labels = labels, parents = parents, values = values, branchvalues = "total", maxdepth = 2,
                  hovertext = hov, hoverinfo = "label+text", insidetextorientation = "radial",
                  marker = list(colors = c(pal_qual(nrow(a)), rep(NA, nrow(b) + nrow(cat))))) |>
    plotly::layout(paper_bgcolor = "rgba(0,0,0,0)", margin = list(t = 10, l = 0, r = 0, b = 0),
                   font = list(color = theme_cols(dark)$font, family = "Inter, system-ui")) |>
    pl_config("indicator catalogue")
}

# ---- Targets, scenarios, causal tools -------------------------------------------------
chart_target_path <- function(x, y, ta, meta, dark = FALSE, country = "") {
  if (is.null(ta$target)) return(empty_plot("Insufficient data for target assessment"))
  p <- plotly::plot_ly() |>
    plotly::add_trace(x = x, y = y, type = "scatter", mode = "lines+markers", name = "Observed",
                      line = list(color = BRAND$ink, width = 2.4), marker = list(color = BRAND$ink, size = 6)) |>
    plotly::add_trace(x = c(ta$baseline_year, ta$target_year), y = c(ta$baseline, ta$target), type = "scatter", mode = "lines",
                      name = "Required path", line = list(color = BRAND$forest, width = 2, dash = "dot")) |>
    plotly::add_trace(x = c(ta$latest_year, ta$target_year), y = c(ta$latest, ta$projected), type = "scatter", mode = "lines",
                      name = "Projection (current Sen slope)", line = list(color = TARGET_STATUS_COLS[[ta$status]], width = 3, dash = "dash")) |>
    plotly::add_markers(x = ta$target_year, y = ta$target, name = "Target", marker = list(symbol = "star", size = 18, color = BRAND$sand,
                                                                                          line = list(color = BRAND$ink, width = 1)))
  p |> pl_theme(dark, title = paste("Target tracking:", meta$name, if (nzchar(country)) paste("—", country) else ""),
                subtitle = paste0("Status: ", ta$status, " · progress ", round(ta$progress), "% · required ",
                                  fmt_num(ta$required_rate, 3), "/yr vs observed ", fmt_num(ta$observed_rate, 3), "/yr"),
                xlab = "Year", ylab = meta$unit, source = meta$source, hovermode = "closest") |>
    pl_config(paste("target", meta$name, country))
}

chart_target_bullets <- function(tab, dark = FALSE) {
  if (!nrow(tab)) return(empty_plot("No target assessments"))
  tab <- tab[order(tab$progress), ]
  plotly::plot_ly(tab, y = ~label, x = ~pmax(progress, -20), type = "bar", orientation = "h",
                  marker = list(color = TARGET_STATUS_COLS[tab$status], line = list(color = "#fff", width = 1)),
                  text = ~paste0(status, " · ", round(progress), "%"), textposition = "outside",
                  hovertemplate = "%{y}<br>%{text}<extra></extra>") |>
    pl_theme(dark, title = "Progress towards targets", subtitle = "Share of the baseline-to-target distance covered so far (100% = achieved)",
             xlab = "Progress (%)", ylab = "", legend = "none", hovermode = "closest") |>
    plotly::layout(shapes = list(list(type = "line", x0 = 100, x1 = 100, y0 = 0, y1 = 1, yref = "paper", line = list(color = BRAND$ink, dash = "dot"))),
                   xaxis = list(range = c(-25, 130)), yaxis = list(automargin = TRUE)) |>
    pl_config("target progress")
}

chart_scenarios <- function(sc, meta, dark = FALSE, country = "") {
  if (is.null(sc)) return(empty_plot("Need at least 5 observations"))
  pr <- sc$projection; ss <- unique(pr$scenario)
  p <- plotly::plot_ly() |>
    plotly::add_trace(data = sc$history, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", name = "Observed",
                      line = list(color = BRAND$ink, width = 2.5), marker = list(color = BRAND$ink, size = 5))
  cols <- c(BRAND$coral, BRAND$sand, BRAND$leaf, BRAND$sea, BRAND$plum)
  for (i in seq_along(ss)) {
    s <- pr[pr$scenario == ss[i], ]
    p <- p |> plotly::add_ribbons(data = s, x = ~year, ymin = ~lo, ymax = ~hi, fillcolor = hex_alpha(cols[i], 0.12),
                                  line = list(color = "transparent"), showlegend = FALSE, hoverinfo = "skip", legendgroup = ss[i]) |>
      plotly::add_lines(data = s, x = ~year, y = ~value, name = ss[i], legendgroup = ss[i],
                        line = list(color = cols[i], width = 3, dash = DASHES[i]))
  }
  p |> pl_theme(dark, title = paste("Scenarios:", meta$name, if (nzchar(country)) paste("—", country) else ""),
                subtitle = paste("Baseline = current Sen-slope trend (", sc$transform, " scale); bands = 90% uncertainty"),
                xlab = "Year", ylab = meta$unit, source = meta$source) |>
    pl_config(paste("scenarios", meta$name, country))
}

chart_its <- function(its, meta, dark = FALSE, policy = "") {
  if (!is.null(its$error)) return(empty_plot(its$error))
  d <- its$data; post <- d$year >= its$t0
  plotly::plot_ly() |>
    plotly::add_markers(x = d$year, y = d$y, name = "Observed", marker = list(color = BRAND$ink, size = 8)) |>
    plotly::add_lines(x = d$year[!post], y = d$fitted[!post], name = "Pre-policy fit", line = list(color = BRAND$sea, width = 3)) |>
    plotly::add_lines(x = d$year[post], y = d$fitted[post], name = "Post-policy fit", line = list(color = BRAND$forest, width = 3)) |>
    plotly::add_lines(x = d$year[post], y = d$counterfactual[post], name = "Counterfactual (no policy)", line = list(color = BRAND$coral, width = 2.5, dash = "dash")) |>
    pl_theme(dark, title = paste("Interrupted time series:", meta$name), subtitle = paste0(policy, " (", its$t0, ") · ", its$model),
             xlab = "Year", ylab = meta$unit, source = meta$source) |>
    plotly::layout(shapes = list(list(type = "rect", x0 = its$t0 - 0.5, x1 = max(d$year) + 0.5, y0 = 0, y1 = 1, yref = "paper",
                                      fillcolor = hex_alpha(BRAND$forest, 0.06), line = list(width = 0)))) |>
    pl_config(paste("ITS", meta$name))
}

chart_did <- function(did, t0, dark = FALSE) {
  if (!is.null(did$error)) return(empty_plot(did$error))
  m <- did$means
  plotly::plot_ly(m, x = ~year, y = ~z, color = ~group, colors = c(Comparison = "#999999", Treated = BRAND$coral),
                  type = "scatter", mode = "lines+markers", linetype = ~group, linetypes = c(Comparison = "dash", Treated = "solid")) |>
    pl_theme(dark, title = "Difference-in-differences (standardised outcome)",
             subtitle = sprintf("ATT = %.2f SD [%.2f, %.2f], p = %s · pre-trend test p = %s", did$att, did$ci[1], did$ci[2], fmt_p(did$p), fmt_p(did$pretrend_p)),
             xlab = "Year", ylab = "z-score (pre-period standardised)") |>
    plotly::layout(shapes = list(list(type = "line", x0 = t0 - 0.5, x1 = t0 - 0.5, y0 = 0, y1 = 1, yref = "paper", line = list(dash = "dot", color = BRAND$ink)))) |>
    pl_config("difference in differences")
}

chart_timeline <- function(pol, series = NULL, meta = NULL, dark = FALSE) {
  if (!nrow(pol)) return(empty_plot("No policy events match the filters"))
  types <- POLICY_TYPES[POLICY_TYPES %in% pol$type]; types <- c(types, setdiff(unique(pol$type), types))
  pol$lane <- match(pol$type, types)
  pol$jit <- stats::ave(pol$lane, pol$year, pol$lane, FUN = function(v) seq_along(v) * 0.18 - 0.18)
  p <- plotly::plot_ly()
  for (i in seq_along(types)) {
    s <- pol[pol$type == types[i], ]
    p <- p |> plotly::add_markers(x = s$year, y = s$lane + s$jit, name = types[i],
                                  marker = list(size = 14, color = pal_qual(length(types))[i], symbol = SYMBOLS[((i - 1) %% 9) + 1],
                                                line = list(color = "#fff", width = 1.5)),
                                  text = paste0("<b>", s$year, " — ", htmltools::htmlEscape(s$title), "</b><br>", s$scope, " · ", s$type,
                                                "<br>", htmltools::htmlEscape(stringr::str_wrap(s$description, 60))),
                                  hovertemplate = "%{text}<extra></extra>")
  }
  if (!is.null(series) && nrow(series)) {
    p <- p |> plotly::add_lines(data = series, x = ~year, y = ~value, name = meta$name, yaxis = "y2",
                                line = list(color = hex_alpha(BRAND$ink, 0.7), width = 2.5))
  }
  p |> pl_theme(dark, title = "Policy & intervention timeline", subtitle = if (!is.null(series)) paste("Overlay:", meta$name) else NULL,
                xlab = "Year", legend = "h", hovermode = "closest") |>
    plotly::layout(yaxis = list(tickvals = seq_along(types), ticktext = types, title = "", range = c(0.4, length(types) + 0.9)),
                   yaxis2 = list(overlaying = "y", side = "right", title = meta$unit %||% "", showgrid = FALSE)) |>
    pl_config("policy timeline")
}

chart_valuation <- function(v, dark = FALSE, country = "") {
  if (is.null(v) || !nrow(v)) return(empty_plot("No land-cover areas available to value"))
  bs <- unique(v$biome)
  p <- plotly::plot_ly()
  for (i in seq_along(bs)) {
    s <- v[v$biome == bs[i], ]; s <- s[order(s$year), ]
    p <- p |> plotly::add_trace(data = s, x = ~year, y = ~value_musd, type = "scatter", mode = "lines", stackgroup = "one", name = bs[i],
                                line = list(width = 0.5, color = pal_qual(length(bs))[i]),
                                fillcolor = hex_alpha(pal_qual(length(bs))[i], 0.7),
                                hovertemplate = paste0(bs[i], ": %{y:,.0f} M Int$<extra>%{x}</extra>"))
  }
  p |> pl_theme(dark, title = paste("Ecosystem-service value (benefit transfer)", if (nzchar(country)) paste("—", country) else ""),
                subtitle = "Area × global mean unit values (Costanza et al. 2014, 2007 Int$/ha/yr) — order-of-magnitude estimate",
                xlab = "Year", ylab = "Million Int$ per year", source = "Costanza et al. 2014; areas from platform indicators") |>
    pl_config(paste("ecosystem service value", country))
}

# ---- Chart studio (user-defined) ------------------------------------------------------------
chart_studio <- function(d, spec, dark = FALSE) {
  if (!nrow(d)) return(empty_plot())
  type <- spec$type
  pal <- switch(spec$palette %||% "okabe", okabe = QUAL_PAL, viridis = viridisLite::viridis(12), magma = viridisLite::magma(12),
                set2 = c("#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854", "#ffd92f", "#e5c494", "#b3b3b3"), QUAL_PAL)
  col <- if (!is.null(spec$color) && spec$color %in% names(d)) d[[spec$color]] else NULL
  p <- switch(type,
    scatter = plotly::plot_ly(d, x = ~x, y = ~y, color = col, colors = pal, text = ~label, type = "scatter", mode = "markers",
                              marker = list(size = 10, opacity = 0.8), frame = if (isTRUE(spec$animate)) ~year else NULL),
    line = plotly::plot_ly(d, x = ~x, y = ~y, color = col, colors = pal, type = "scatter", mode = "lines+markers", text = ~label),
    bar = plotly::plot_ly(d, x = ~x, y = ~y, color = col, colors = pal, type = "bar", text = ~label),
    area = plotly::plot_ly(d, x = ~x, y = ~y, color = col, colors = pal, type = "scatter", mode = "lines", stackgroup = "one"),
    box = plotly::plot_ly(d, x = ~(if (!is.null(col)) col else x), y = ~y, color = col, colors = pal, type = "box", boxpoints = "all", jitter = 0.4),
    violin = plotly::plot_ly(d, x = ~(if (!is.null(col)) col else x), y = ~y, color = col, colors = pal, type = "violin", box = list(visible = TRUE), points = "all"),
    histogram = plotly::plot_ly(d, x = ~y, color = col, colors = pal, type = "histogram", opacity = 0.75),
    heatmap = plotly::plot_ly(d, x = ~x, y = ~label, z = ~y, type = "heatmap", colors = pal),
    plotly::plot_ly(d, x = ~x, y = ~y, type = "scatter", mode = "markers"))
  if (isTRUE(spec$trendline) && type == "scatter") {
    ok <- is.finite(d$x) & is.finite(d$y)
    if (sum(ok) > 3) {
      m <- stats::lm(y ~ x, d[ok, ]); xs <- seq(min(d$x[ok]), max(d$x[ok]), length.out = 50)
      p <- p |> plotly::add_lines(x = xs, y = stats::predict(m, data.frame(x = xs)), name = sprintf("OLS fit (R² = %.2f)", summary(m)$r.squared),
                                  line = list(color = BRAND$ink, dash = "dash"), inherit = FALSE)
    }
  }
  note <- if (nzchar(spec$note %||% "")) list(list(text = htmltools::htmlEscape(spec$note), x = 1, y = 1.06, xref = "paper", yref = "paper",
                                                    showarrow = FALSE, xanchor = "right", font = list(size = 11, color = theme_cols(dark)$muted))) else list()
  p <- p |> pl_theme(dark, title = spec$title %||% "", subtitle = spec$subtitle, xlab = spec$xlab, ylab = spec$ylab,
                     source = spec$source, legend = "v", hovermode = "closest", log_y = isTRUE(spec$log_y), annotations = note)
  if (isTRUE(spec$log_x)) p <- p |> plotly::layout(xaxis = list(type = "log"))
  pl_config(p, spec$title %||% "custom chart", format = spec$format %||% "png", scale = spec$scale %||% 3)
}

# Plain-language text alternative for screen readers
chart_alt_text <- function(meta, s, country = "") {
  if (is.null(s) || s$n == 0) return(sprintf("No data for %s %s.", meta$name, country))
  sprintf("%s%s: %d observations from %d to %d. Value changed from %s to %s %s (%s). Trend status: %s (Mann-Kendall p = %s).",
          meta$name, if (nzchar(country)) paste(" in", country) else "", s$n, s$first_year, s$last_year,
          fmt_num(s$first, 3), fmt_num(s$last, 3), meta$unit, fmt_pct(s$pct_change), s$status, fmt_p(s$mk_p))
}
