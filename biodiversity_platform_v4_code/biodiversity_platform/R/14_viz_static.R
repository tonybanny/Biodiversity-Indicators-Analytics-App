# =============================================================================
# 14_viz_static.R — publication-quality static charts (reports & figure packs)
# Same visual grammar as the interactive charts, rendered with ggplot2.
# =============================================================================

theme_report <- function(base = 10) {
  ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base + 3, colour = BRAND$ink),
      plot.subtitle = ggplot2::element_text(colour = "#5f6b7a", size = base),
      plot.caption = ggplot2::element_text(colour = "#5f6b7a", size = base - 2, hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e9ee"),
      legend.position = "bottom", legend.title = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      plot.title.position = "plot"
    )
}

type_shapes <- c(observed = 16, user = 15, modelled = 5, imputed = 1)

gg_trend <- function(d, meta, country = "", fit = NULL) {
  d <- d[order(d$year), ]
  g <- ggplot2::ggplot(d, ggplot2::aes(year, value))
  if (!is.null(fit)) g <- g + ggplot2::geom_ribbon(data = fit$fit, ggplot2::aes(x = x, ymin = lo, ymax = hi), inherit.aes = FALSE,
                                                   fill = BRAND$coral, alpha = 0.15) +
    ggplot2::geom_line(data = fit$fit, ggplot2::aes(x = x, y = fit), inherit.aes = FALSE, colour = BRAND$coral, linetype = "dashed", linewidth = 0.9)
  g + ggplot2::geom_line(colour = BRAND$sea, linewidth = 1, linetype = if (all(d$data_type == "modelled")) "dashed" else "solid") +
    ggplot2::geom_point(ggplot2::aes(shape = data_type), colour = BRAND$sea, size = 2.2) +
    ggplot2::scale_shape_manual(values = type_shapes, labels = DATA_TYPE_LABELS) +
    ggplot2::labs(title = paste(meta$name, if (nzchar(country)) paste("—", country) else ""),
                  subtitle = fit$info$label %||% NULL, x = NULL, y = meta$unit, caption = paste("Source:", meta$source)) +
    theme_report()
}

gg_compare <- function(df, meta, ylab) {
  ggplot2::ggplot(df, ggplot2::aes(year, y, colour = name, linetype = name, shape = name)) +
    ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 1.6) +
    ggplot2::scale_colour_manual(values = pal_qual(length(unique(df$name)))) +
    ggplot2::scale_shape_manual(values = rep(c(16, 15, 17, 18, 4, 8, 3, 1, 0), 3)[seq_along(unique(df$name))]) +
    ggplot2::labs(title = meta$name, x = NULL, y = ylab, caption = paste("Source:", meta$source)) + theme_report()
}

gg_scorecard <- function(tab) {
  tab$status <- factor(tab$status, levels = names(STATUS_COLS))
  ggplot2::ggplot(tab, ggplot2::aes(x = 1, y = stats::reorder(label, as.numeric(status)), fill = status)) +
    ggplot2::geom_tile(colour = "white", width = 0.9) +
    ggplot2::geom_text(ggplot2::aes(label = paste(STATUS_ICONS[as.character(status)], as.character(status))), size = 3) +
    ggplot2::scale_fill_manual(values = STATUS_COLS, drop = FALSE) +
    ggplot2::labs(title = "Indicator status scorecard", subtitle = "Mann-Kendall trend (p < 0.10, ≥ 2% cumulative change), direction-aware",
                  x = NULL, y = NULL) +
    theme_report() + ggplot2::theme(axis.text.x = ggplot2::element_blank(), legend.position = "none", panel.grid = ggplot2::element_blank())
}

gg_forecast <- function(fs, meta, model, country = "") {
  if (!is.null(fs$error)) return(NULL)
  m <- fs$fc[fs$fc$model == model, ]
  g <- ggplot2::ggplot()
  for (lv in sort(unique(m$level), decreasing = TRUE)) {
    s <- m[m$level == lv, ]
    g <- g + ggplot2::geom_ribbon(data = s, ggplot2::aes(year, ymin = lo, ymax = hi), fill = BRAND$sea, alpha = if (lv >= 95) 0.15 else 0.3)
  }
  g + ggplot2::geom_line(data = fs$history, ggplot2::aes(year, value), colour = BRAND$ink, linewidth = 1) +
    ggplot2::geom_line(data = m[m$level == max(m$level), ], ggplot2::aes(year, mean), colour = BRAND$sea, linewidth = 1.1) +
    ggplot2::labs(title = paste("Projection:", meta$name, if (nzchar(country)) paste("—", country) else ""),
                  subtitle = paste("Model:", model, "· shaded: prediction intervals"), x = NULL, y = meta$unit,
                  caption = "Projections are model-based scenarios, not predictions.") + theme_report()
}

gg_map <- function(world, vals, meta, year, highlight = NULL) {
  if (is.null(world)) return(NULL)
  w <- dplyr::left_join(world, vals, by = "iso3")
  g <- ggplot2::ggplot(w) + ggplot2::coord_sf(crs = "+proj=robin", expand = FALSE) +
    ggplot2::geom_sf(ggplot2::aes(fill = value), colour = "white", linewidth = 0.1) +
    ggplot2::scale_fill_viridis_c(option = if (isTRUE(meta$dir < 0)) "magma" else "viridis", direction = if (isTRUE(meta$dir < 0)) -1 else 1,
                                  na.value = "#e6e6e6", name = meta$unit) +
    ggplot2::labs(title = paste(meta$name, year), caption = paste("Source:", meta$source)) +
    theme_report() + ggplot2::theme(legend.position = "right", legend.title = ggplot2::element_text(size = 8), axis.text = ggplot2::element_blank())
  if (!is.null(highlight)) g <- g + ggplot2::geom_sf(data = world[world$iso3 %in% highlight, ], fill = NA, colour = BRAND$coral, linewidth = 0.6)
  g
}

gg_timeline <- function(pol, d = NULL, meta = NULL) {
  if (!nrow(pol)) return(NULL)
  pol <- pol[order(pol$year, pol$type), ]
  pol$row <- rev(seq_len(nrow(pol)))          # one row per event: labels never overlap
  ggplot2::ggplot(pol, ggplot2::aes(year, row, colour = type, shape = type)) +
    ggplot2::geom_segment(ggplot2::aes(x = min(year) - 1, xend = year, yend = row), colour = "#e3e8ee", linewidth = 0.4) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(year, "  ", stringr::str_trunc(title, 60))), hjust = 0, nudge_x = 0.4, size = 2.5, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = pal_qual(length(unique(pol$type)))) +
    ggplot2::scale_shape_manual(values = rep(c(16, 15, 17, 18, 8, 4, 3, 1), 2)[seq_along(unique(pol$type))]) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.9))) +
    ggplot2::labs(title = "Policy & intervention timeline", x = NULL, y = NULL) +
    theme_report() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
}

gg_targets <- function(tab) {
  if (!nrow(tab)) return(NULL)
  ggplot2::ggplot(tab, ggplot2::aes(x = pmax(progress, -20), y = stats::reorder(label, progress), fill = status)) +
    ggplot2::geom_col(width = 0.6) + ggplot2::geom_vline(xintercept = 100, linetype = "dotted") +
    ggplot2::geom_text(ggplot2::aes(label = status), hjust = -0.05, size = 2.8) +
    ggplot2::scale_fill_manual(values = TARGET_STATUS_COLS) + ggplot2::xlim(-25, 160) +
    ggplot2::labs(title = "Progress towards targets", x = "Progress (% of baseline-to-target distance)", y = NULL) +
    theme_report() + ggplot2::theme(legend.position = "none")
}

save_gg <- function(g, file, width = 8, height = 4.8, dpi = 300) {
  if (is.null(g)) return(invisible(NULL))
  ggplot2::ggsave(file, g, width = width, height = height, dpi = dpi, bg = "white")
  invisible(file)
}

# World aggregate (median & IQR across all countries) with the report countries overlaid
gg_global <- function(agg, panel, meta, iso3s = NULL) {
  g <- ggplot2::ggplot(agg, ggplot2::aes(year)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q10, ymax = q90), fill = BRAND$leaf, alpha = 0.10) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q25, ymax = q75), fill = BRAND$leaf, alpha = 0.25) +
    ggplot2::geom_line(ggplot2::aes(y = median), colour = BRAND$forest, linewidth = 1.2)
  hl <- panel[panel$iso3 %in% iso3s, ]
  if (nrow(hl)) g <- g + ggplot2::geom_line(data = hl, ggplot2::aes(year, value, colour = name), linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = pal_qual(length(unique(hl$name))))
  g + ggplot2::labs(title = meta$name, subtitle = sprintf("World median (line), inter-quartile range and 10th-90th percentile (bands) across %d countries",
                                                         length(unique(panel$iso3[panel$iso3 != "WLD"]))),
                    x = NULL, y = meta$unit, caption = paste("Source:", meta$lib_publisher %||% meta$source)) + theme_report()
}

gg_lisa <- function(world, sv, meta, year) {
  w <- dplyr::left_join(world, sv[, c("iso3", "cluster")], by = "iso3")
  w$cluster <- factor(dplyr::coalesce(w$cluster, "No data"), c(names(LISA_COLS), "No data"))
  ggplot2::ggplot(w) + ggplot2::geom_sf(ggplot2::aes(fill = cluster), colour = "white", linewidth = 0.08) +
    ggplot2::scale_fill_manual(values = c(LISA_COLS, "No data" = "#ffffff"), drop = FALSE) +
    ggplot2::coord_sf(crs = "+proj=robin", datum = NA) +
    ggplot2::labs(title = paste("Spatial clusters:", meta$name), subtitle = sprintf("Local Moran's I (k = 6 nearest neighbours, 499 permutations, p < 0.05), %d", year)) +
    theme_report() + ggplot2::theme(legend.position = "bottom")
}
