# =============================================================================
# 42_mod_global.R — Global trends & spatial analytics
#
# Uses every country in the data library (≈250), not just the session's
# countries. Tabs: world dashboard of global series; global trends of any
# indicator (aggregates, regions, distributions, share of countries
# improving); spatial analytics (level/change maps, Moran's I, LISA clusters,
# Gi* hot/cold spots, latitude gradient, concentration); data & methods.
# =============================================================================

mod_global_ui <- function(id) {
  ns <- NS(id)
  tagList(
    section_intro("Global trends & spatial analytics",
                  "World-level trends and spatial patterns computed from real data for all countries in the data library (≈250), combined with your uploads.",
                  "globe"),
    navset_card_tab(id = ns("tabs"),
      nav_panel("World dashboard", value = "dash", icon = icon("gauge-high"),
        p(class = "small text-muted", "Global series published by the custodians (World aggregates). Sparklines show every observation in the library; the badge gives the Mann–Kendall trend."),
        uiOutput(ns("dash_cards"))),
      nav_panel("Global trends", value = "trends", icon = icon("chart-area"),
        layout_sidebar(
          sidebar = sidebar(width = 300, open = "desktop",
            pick(ns("ind"), "Indicator", NULL),
            sliderInput(ns("yrs"), "Years", CONFIG$year_min, CONFIG$year_max, c(2000, CONFIG$year_max), 1, sep = "", ticks = FALSE),
            radioButtons(ns("stat"), "World aggregate", c("Median & inter-quartile range" = "median", "Unweighted mean" = "mean",
                                                         "Population-weighted mean" = "pop", "Land-area-weighted mean" = "land_area")),
            checkboxInput(ns("balanced"), "Balanced panel (countries with ≥80% of years)", FALSE),
            selectInput(ns("grouping"), "Regional grouping", c("Analysis regions (10)" = "region", "Continents" = "continent", "World Bank regions" = "wb_region")),
            p(class = "small text-muted", icon("circle-info"), " A balanced panel removes the bias created when countries enter or leave the sample over time.")),
          uiOutput(ns("trend_kpis")),
          plot_card(spin(plotly::plotlyOutput(ns("p_world"), height = "430px")), "World aggregate with country coverage"),
          layout_columns(col_widths = c(6, 6),
            plot_card(spin(plotly::plotlyOutput(ns("p_regions"), height = "400px")), "Regional trends"),
            plot_card(spin(plotly::plotlyOutput(ns("p_dist"), height = "400px")), "Distribution across countries over time")),
          layout_columns(col_widths = c(6, 6),
            plot_card(spin(plotly::plotlyOutput(ns("p_share"), height = "380px")), "Share of countries improving vs deteriorating (Mann–Kendall, p < 0.05)"),
            card(card_header("Largest changes over the period"), card_body(DT::DTOutput(ns("movers"))))))),
      nav_panel("Spatial analytics", value = "spatial", icon = icon("map-location-dot"),
        layout_sidebar(
          sidebar = sidebar(width = 300, open = "desktop",
            pick(ns("sp_ind"), "Indicator", NULL),
            radioButtons(ns("sp_mode"), "Map", c("Level in a year" = "level", "Change between two years" = "change",
                                                 "LISA clusters (local Moran's I)" = "lisa", "Hot / cold spots (Gi*)" = "gi")),
            sliderInput(ns("sp_year"), "Year", CONFIG$year_min, CONFIG$year_max, CONFIG$year_max - 2, 1, sep = "", ticks = FALSE),
            conditionalPanel(sprintf("input['%s'] == 'change'", ns("sp_mode")),
              sliderInput(ns("sp_base"), "Baseline year", CONFIG$year_min, CONFIG$year_max, 2005, 1, sep = "", ticks = FALSE),
              radioButtons(ns("sp_chg"), "Change as", c("Absolute" = "abs", "Percent" = "pct", "Per year" = "annual"), inline = TRUE)),
            sliderInput(ns("sp_k"), "Neighbours (k-nearest)", 3, 12, 6, 1),
            sliderInput(ns("sp_tol"), "Use nearest observation within ± years", 0, 10, 3, 1),
            p(class = "small text-muted", "Spatial weights: k nearest countries by great-circle distance between centroids, row-standardised; inference by 999 random permutations.")),
          uiOutput(ns("sp_kpis")),
          card(full_screen = TRUE, class = "map-card", card_body(padding = 0, spin(leafletOutput(ns("sp_map"), height = "560px")))),
          layout_columns(col_widths = c(4, 4, 4),
            plot_card(spin(plotly::plotlyOutput(ns("p_moran"), height = "340px")), "Moran scatterplot"),
            plot_card(spin(plotly::plotlyOutput(ns("p_perm"), height = "340px")), "Permutation test of Moran's I"),
            plot_card(spin(plotly::plotlyOutput(ns("p_lat"), height = "340px")), "Latitudinal gradient")),
          card(card_header("Country results"), card_body(DT::DTOutput(ns("sp_table")))))),
      nav_panel("Data & methods", value = "methods", icon = icon("book-open"),
        layout_columns(col_widths = c(7, 5),
          card(card_header("Panel data used in the current analysis"),
               card_body(downloadButton(ns("dl_panel"), "Download panel (.csv)", class = "btn-sm btn-outline-primary mb-2"),
                         DT::DTOutput(ns("panel_tab")))),
          card(card_header("Methods"), card_body(class = "small", GLOBAL_METHODS_HTML))))
    )
  )
}

GLOBAL_METHODS_HTML <- htmltools::HTML(paste0(
  "<p><b>Data.</b> Real observations only: the internal data library (World Bank WDI, UN SDG Global Database, IUCN, FAO, OHI, EPI, ND-GAIN, Germanwatch CRI, Human Footprint and others) for all countries, overlaid with live API refreshes and your uploads for the countries loaded in the session (user &gt; live API &gt; library). Synthetic values are never used.</p>",
  "<p><b>World aggregates.</b> For each year: number of reporting countries, median and inter-quartile range, unweighted mean, and population- or land-area-weighted means (weights from WDI, nearest year within ±5). When custodians publish an official World value it is shown separately and takes precedence for interpretation. A <i>balanced panel</i> keeps only countries reporting in ≥80% of years, so changes are not driven by countries entering or leaving the sample.</p>",
  "<p><b>Country trends.</b> Mann–Kendall test with Sen's slope for each country with ≥4 observations in the window; a significant slope (p &lt; 0.05) in the desirable direction counts as <i>improving</i>. For indicators without a normative direction, classes are increasing / decreasing.</p>",
  "<p><b>Spatial autocorrelation.</b> Global Moran's I with k-nearest-neighbour weights (great-circle distances between country centroids, row-standardised); significance by 999 random permutations. Local Moran's I (LISA, Anselin 1995) with 499 conditional permutations classifies High-High and Low-Low clusters and High-Low / Low-High outliers at p &lt; 0.05 (unadjusted; treat as exploratory). Getis–Ord Gi* (with self) identifies hot and cold spots at 90/95/99% confidence.</p>",
  "<p><b>Latitudinal gradient.</b> Spearman correlation between the value and absolute centroid latitude, with a LOESS curve. <b>Concentration.</b> Gini coefficient and share held by the top 10% of countries (meaningful for extensive quantities such as areas or counts).</p>",
  "<p><b>Caveats.</b> Countries are unequal spatial units; centroid distances ignore shape and size; small-island states have few true neighbours. Treat clusters as descriptive evidence, not causal inference.</p>"))

mod_global_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    dark <- reactive(isTRUE(state$dark))

    # ---- pickers ---------------------------------------------------------------------------
    observe({
      p <- P()
      ids <- global_indicator_ids(p)
      nat <- intersect(ids, p$catalogue$id[p$catalogue$scale == "national"])
      ch <- indicator_choices(p$catalogue, "theme", nat)
      sel <- intersect(c(isolate(state$indicator), "forest_pct", "rli", "pa_land"), nat)[1]
      updateSelectizeInput(session, "ind", choices = ch, selected = sel)
      updateSelectizeInput(session, "sp_ind", choices = ch, selected = intersect(c("human_fp", "forest_pct", sel), nat)[1])
    }) |> bindEvent(state$data_version)

    # ---- World dashboard ------------------------------------------------------------------
    output$dash_cards <- renderUI({
      p <- P(); s <- global_indicator_summary(p)
      if (!nrow(s)) return(div(class = "alert alert-warning", "No global series in the data library."))
      lib <- load_library_all()
      cards <- lapply(seq_len(nrow(s)), function(i) {
        r <- s[i, ]
        d <- lib[lib$indicator_id == r$id & lib$iso3 == "WLD", ]; d <- d[order(d$year), ]
        status <- if (r$n == 1) "Insufficient data" else if (is.na(r$p) || r$n < 4) (if (r$n > 1 && sign(r$change) != 0) { if (r$dir == 0) (if (r$change > 0) "Increasing" else "Decreasing") else if (sign(r$change) == sign(r$dir)) "Improving" else "Deteriorating" } else "Insufficient data") else if (r$p >= 0.05) "Stable" else
          if (r$dir == 0) (if (r$slope > 0) "Increasing" else "Decreasing") else if (sign(r$slope) == sign(r$dir)) "Improving" else "Deteriorating"
        spark <- plotly::plot_ly(d, x = ~year, y = ~value, type = "scatter", mode = if (nrow(d) > 2) "lines" else "markers",
                                 line = list(color = BRAND$forest, width = 2), marker = list(color = BRAND$forest, size = 6),
                                 hovertemplate = paste0("%{x}: %{y:,.3~f} ", htmltools::htmlEscape(r$unit), "<extra></extra>"),
                                 height = 110) |>
          plotly::layout(margin = list(l = 0, r = 0, t = 0, b = 0), xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                         paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", showlegend = FALSE) |>
          plotly::config(displayModeBar = FALSE)
        card(class = "global-card",
             card_body(
               div(class = "d-flex justify-content-between align-items-start gap-2",
                   div(class = "fw-semibold small", r$name), status_badge(status)),
               div(class = "global-value", fmt_num(r$last, 4), tags$span(class = "small text-muted ms-1", r$unit)),
               div(class = "small text-muted", if (r$n > 1) sprintf("%d · change since %d: %s", r$last_year, r$first_year, fmt_num(r$change, 3))
                                                 else sprintf("%d · single published estimate", r$last_year)),
               spark,
               div(class = "small text-muted text-truncate", title = r$source, icon("database"), " ", r$source)))
      })
      layout_column_wrap(width = "260px", heights_equal = "row", !!!cards)
    })

    # ---- Global trends ---------------------------------------------------------------------
    meta <- reactive({ req(input$ind); ind_meta(P()$catalogue, input$ind) })
    panel <- reactive({ req(input$ind); global_panel(P(), input$ind, input$yrs) })
    agg <- reactive({
      pn <- panel(); req(nrow(pn) > 0)
      global_aggregate(pn, if (input$stat %in% c("pop", "land_area")) input$stat else "none", isTRUE(input$balanced))
    })
    trends <- reactive({ pn <- panel(); req(nrow(pn) > 0); trend_classes(pn, meta()$dir, input$yrs) })

    output$trend_kpis <- renderUI({
      pn <- panel(); a <- agg(); m <- meta()
      req(nrow(a) > 0)
      tc <- trends()
      ncty <- length(unique(pn$iso3[pn$iso3 != "WLD"]))
      first <- a[which.min(a$year), ]; last <- a[which.max(a$year), ]
      col <- if (input$stat == "median") "median" else if (input$stat == "mean") "mean" else "wmean"
      ch <- last[[col]] - first[[col]]
      imp <- if (nrow(tc)) mean(tc$class %in% c("Improving", "Increasing")) * 100 else NA
      det <- if (nrow(tc)) mean(tc$class %in% c("Deteriorating", "Decreasing")) * 100 else NA
      lbl <- if (m$dir == 0) c("increasing", "decreasing") else c("improving", "deteriorating")
      layout_columns(col_widths = c(3, 3, 3, 3), class = "mb-2",
        kpi("Countries with data", ncty, sprintf("%d–%d · %s observations", min(pn$year), max(pn$year), format(nrow(pn), big.mark = ",")), "earth-africa", "primary"),
        kpi(sprintf("World %s, %d", if (col == "median") "median" else "mean", last$year), paste(fmt_num(last[[col]], 3), m$unit),
            sprintf("%s since %d", fmt_num(ch, 3), first$year), "globe", "success"),
        kpi(paste("Countries", lbl[1]), if (is.na(imp)) "—" else sprintf("%.0f%%", imp), sprintf("of %d countries with ≥4 observations", nrow(tc)), "arrow-trend-up", "success"),
        kpi(paste("Countries", lbl[2]), if (is.na(det)) "—" else sprintf("%.0f%%", det), "Mann–Kendall p < 0.05", "arrow-trend-down", "danger"))
    })

    output$p_world <- plotly::renderPlotly({
      a <- agg(); m <- meta(); pn <- panel(); req(nrow(a) > 0)
      tc <- theme_cols(dark())
      col <- if (input$stat == "median") "median" else if (input$stat == "mean") "mean" else "wmean"
      lab <- c(median = "World median", mean = "Unweighted mean", pop = "Population-weighted mean", land_area = "Area-weighted mean")[[input$stat]]
      p <- plotly::plot_ly(a, x = ~year)
      if (col == "median") p <- p |>
        plotly::add_ribbons(ymin = ~q10, ymax = ~q90, name = "10th–90th percentile", fillcolor = hex_alpha(BRAND$leaf, 0.10), line = list(width = 0), hoverinfo = "skip") |>
        plotly::add_ribbons(ymin = ~q25, ymax = ~q75, name = "Inter-quartile range", fillcolor = hex_alpha(BRAND$leaf, 0.25), line = list(width = 0), hoverinfo = "skip")
      p <- p |> plotly::add_lines(y = a[[col]], name = lab, line = list(color = BRAND$forest, width = 3),
                                  hovertemplate = paste0("%{x}: %{y:,.3~f} ", m$unit, "<extra>", lab, "</extra>"))
      w <- pn[pn$iso3 == "WLD", ]
      if (nrow(w)) p <- p |> plotly::add_trace(data = w, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", name = "Official World value",
                                               line = list(color = BRAND$coral, width = 2, dash = "dot"), marker = list(color = BRAND$coral, size = 6))
      p <- p |> plotly::add_bars(data = a, x = ~year, y = ~n, name = "Countries reporting", yaxis = "y2",
                                 marker = list(color = hex_alpha(BRAND$sea, 0.18)), hovertemplate = "%{x}: %{y} countries<extra></extra>")
      p |> pl_theme(dark(), title = m$name, subtitle = sprintf("%s · %s", m$unit, if (isTRUE(input$balanced)) "balanced panel" else "all reporting countries"),
                    xlab = NULL, ylab = m$unit, source = m$lib_publisher %||% m$source) |>
        plotly::layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, title = "Countries", rangemode = "tozero",
                                     color = tc$muted), barmode = "overlay") |>
        pl_config(paste0("global_", m$id))
    })

    output$p_regions <- plotly::renderPlotly({
      pn <- panel(); m <- meta(); req(nrow(pn) > 0)
      r <- regional_aggregate(pn, input$grouping, if (input$stat == "median") "median" else "mean", isTRUE(input$balanced))
      req(nrow(r) > 0)
      r <- r[r$grp != "Other", ]
      pal <- grDevices::hcl.colors(max(3, length(unique(r$grp))), "Dark 3")
      plotly::plot_ly(r, x = ~year, y = ~value, color = ~grp, colors = pal, type = "scatter", mode = "lines+markers",
                      marker = list(size = 4), text = ~paste0(grp, " (n = ", n, ")"),
                      hovertemplate = paste0("%{text}<br>%{x}: %{y:,.3~f} ", m$unit, "<extra></extra>")) |>
        pl_theme(dark(), xlab = "Year", ylab = m$unit, legend = "v", hovermode = "closest") |> pl_config(paste0("regions_", m$id))
    })

    output$p_dist <- plotly::renderPlotly({
      pn <- panel(); m <- meta(); pn <- pn[pn$iso3 != "WLD", ]; req(nrow(pn) > 0)
      yrs <- sort(unique(pn$year)); step <- max(1, ceiling(length(yrs) / 8))
      keep <- yrs[seq(length(yrs), 1, by = -step)]
      d <- pn[pn$year %in% keep, ]
      log_y <- all(d$value > 0) && (stats::quantile(d$value, 0.95) / max(stats::quantile(d$value, 0.05), 1e-9)) > 50
      plotly::plot_ly(d, x = ~factor(year), y = ~value, type = "box", boxpoints = "all", jitter = 0.4, pointpos = 0,
                      marker = list(size = 4, color = hex_alpha(BRAND$sea, 0.45)), line = list(color = BRAND$forest),
                      fillcolor = hex_alpha(BRAND$leaf, 0.2), text = ~name, hovertemplate = "%{text}: %{y:,.3~f}<extra></extra>") |>
        pl_theme(dark(), xlab = "Year", ylab = m$unit, legend = "none", hovermode = "closest", log_y = log_y) |> pl_config(paste0("distribution_", m$id))
    })

    output$p_share <- plotly::renderPlotly({
      tc <- trends(); m <- meta(); req(nrow(tc) > 0)
      g <- tc |> dplyr::filter(!is.na(region), region != "Other") |> dplyr::count(region, class) |>
        dplyr::group_by(region) |> dplyr::mutate(share = 100 * n / sum(n)) |> dplyr::ungroup()
      tot <- tc |> dplyr::count(class) |> dplyr::mutate(region = "WORLD", share = 100 * n / sum(n))
      g <- dplyr::bind_rows(tot, g)
      lv <- c("Improving", "Increasing", "No significant trend", "Deteriorating", "Decreasing", "Insufficient data")
      g$class <- factor(g$class, intersect(lv, unique(g$class)))
      cols <- c(Improving = "#1B9E77", Increasing = "#4477AA", `No significant trend` = "#bdbdbd", Deteriorating = "#D95F02", Decreasing = "#AA7744", `Insufficient data` = "#eeeeee")
      plotly::plot_ly(g, y = ~region, x = ~share, color = ~class, colors = cols[levels(g$class)], type = "bar", orientation = "h",
                      text = ~paste0(class, ": ", n, " countries (", round(share), "%)"), hovertemplate = "%{text}<extra></extra>") |>
        pl_theme(dark(), xlab = "% of countries", legend = "h", hovermode = "closest") |>
        plotly::layout(barmode = "stack", yaxis = list(categoryorder = "array", categoryarray = rev(unique(g$region)), title = "")) |>
        pl_config(paste0("trend_share_", m$id))
    })

    output$movers <- DT::renderDT({
      pn <- panel(); m <- meta(); req(nrow(pn) > 0)
      ch <- change_between(pn, min(input$yrs), max(input$yrs), tolerance = 5)
      req(nrow(ch) > 0)
      ch <- ch[order(-abs(ch$pct_change)), ]
      DT::datatable(ch |> dplyr::transmute(Country = name, From = year_1, To = year_2, `Start` = signif(value_1, 4), `End` = signif(value_2, 4),
                                           Change = signif(change, 3), `% change` = round(pct_change, 1)),
                    rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE, order = list(list(6, "desc"))))
    })

    # ---- Spatial analytics --------------------------------------------------------------------
    sp_meta <- reactive({ req(input$sp_ind); ind_meta(P()$catalogue, input$sp_ind) })
    sp_panel <- reactive({ req(input$sp_ind); global_panel(P(), input$sp_ind) })
    # jump to the best-covered years whenever the indicator changes
    observeEvent(input$sp_ind, {
      pn <- sp_panel(); pn <- pn[pn$iso3 != "WLD", ]; req(nrow(pn) > 0)
      cnt <- table(pn$year); yrs <- as.integer(names(cnt))
      good <- yrs[cnt >= 0.6 * max(cnt)]
      updateSliderInput(session, "sp_year", value = max(good))
      if (length(good) > 1) updateSliderInput(session, "sp_base", value = min(good))
    })
    sp_vals <- reactive({
      pn <- sp_panel(); req(nrow(pn) > 0)
      pn <- pn[pn$iso3 != "WLD", ]
      if (input$sp_mode == "change") {
        ch <- change_between(pn, input$sp_base, input$sp_year, input$sp_tol)
        if (!nrow(ch)) return(tibble::tibble(iso3 = character(), value = double(), year = integer()))
        ch$value <- switch(input$sp_chg, abs = ch$change, pct = ch$pct_change, annual = ch$annual)
        ch$year <- ch$year_2
        ch[is.finite(ch$value), ]
      } else {
        pn |> dplyr::filter(abs(year - input$sp_year) <= input$sp_tol) |> dplyr::group_by(iso3) |>
          dplyr::slice_min(abs(year - input$sp_year), n = 1, with_ties = FALSE) |> dplyr::ungroup()
      }
    })
    sp_stats <- reactive({ v <- sp_vals(); req(nrow(v) >= 10); spatial_stats(v, sp_meta(), input$sp_k) })

    output$sp_kpis <- renderUI({
      v <- sp_vals(); m <- sp_meta()
      if (nrow(v) < 10) return(div(class = "alert alert-warning", icon("triangle-exclamation"),
        sprintf(" Only %d countries have data for this selection — widen the year tolerance or choose another year/indicator.", nrow(v))))
      s <- sp_stats(); mi <- s$moran
      lg <- latitude_gradient(s$values); cc <- concentration(v$value)
      nhh <- sum(s$values$cluster == "High-High"); nll <- sum(s$values$cluster == "Low-Low")
      layout_columns(col_widths = c(3, 3, 3, 3), class = "mb-2",
        kpi("Countries mapped", nrow(v), if (input$sp_mode == "change") sprintf("change %d → %d", input$sp_base, input$sp_year) else sprintf("nearest to %d (±%d)", input$sp_year, input$sp_tol), "map", "primary"),
        kpi("Global Moran's I", sprintf("%.3f", mi$I), sprintf("permutation p = %s · %s", fmt_p(mi$p), if (mi$p < 0.05) (if (mi$I > 0) "spatially clustered" else "dispersed") else "no significant autocorrelation"), "circle-nodes",
            if (mi$p < 0.05) "success" else "secondary"),
        kpi("LISA clusters", sprintf("%d HH · %d LL", nhh, nll), sprintf("%d spatial outliers", sum(s$values$cluster %in% c("High-Low", "Low-High"))), "object-group", "info"),
        kpi("Latitudinal gradient", if (is.null(lg)) "—" else sprintf("ρ = %.2f", lg$rho),
            paste(if (is.null(lg)) "" else sprintf("p = %s", fmt_p(lg$p)), if (is.finite(cc$gini)) sprintf("· Gini %.2f", cc$gini) else ""), "arrows-up-down", "warning"))
    })

    output$sp_map <- renderLeaflet({
      req(!is.null(WORLD_SF))
      leaflet(options = leafletOptions(worldCopyJump = TRUE, minZoom = 1.5, keyboard = TRUE)) |>
        addProviderTiles(providers$CartoDB.Positron, group = "Light") |>
        addProviderTiles(providers$CartoDB.DarkMatter, group = "Dark") |>
        addLayersControl(baseGroups = c("Light", "Dark"), options = layersControlOptions(collapsed = TRUE)) |>
        setView(15, 20, 2)
    })
    sp_ready <- reactiveVal(FALSE)
    observeEvent(input$sp_map_zoom, sp_ready(TRUE), once = TRUE)

    observe({
      req(sp_ready())
      v <- sp_vals(); m <- sp_meta(); w <- WORLD_SF
      prx <- leafletProxy("sp_map") |> clearGroup("ind") |> removeControl("legend")
      req(nrow(v) > 0)
      if (input$sp_mode %in% c("level", "change")) {
        j <- dplyr::left_join(w, v[, c("iso3", "value", "year")], by = "iso3")
        if (input$sp_mode == "change") {
          lim <- max(abs(v$value), na.rm = TRUE)
          pal <- leaflet::colorNumeric("RdBu", domain = c(-lim, lim), reverse = isTRUE(m$dir < 0), na.color = "#e6e6e6")
          ttl <- sprintf("Change %d→%d<br><small>%s</small>", input$sp_base, input$sp_year, c(abs = m$unit, pct = "%", annual = paste(m$unit, "per year"))[[input$sp_chg]])
        } else {
          pal <- map_palette(v$value, if (m$dir == 0) 1 else m$dir, "viridis", "quantile", 5)
          ttl <- paste0(stringr::str_wrap(m$name, 22), "<br><small>", m$unit, "</small>")
        }
        lab <- sprintf("<b>%s</b><br>%s %s<br><span style='color:#666'>%s</span>", j$name, fmt_num(j$value, 3),
                       if (input$sp_mode == "change" && input$sp_chg == "pct") "%" else m$unit, ifelse(is.na(j$year), "no data", paste("year", j$year)))
        prx |> addPolygons(data = j, group = "ind", fillColor = ~pal(value), fillOpacity = ~ifelse(is.na(value), 0.3, 0.85), color = "#fff", weight = 0.5,
                           label = lapply(lab, htmltools::HTML), highlightOptions = highlightOptions(weight = 2, color = BRAND$ink, bringToFront = TRUE)) |>
          addLegend(pal = pal, values = v$value, title = htmltools::HTML(ttl), position = "bottomright", layerId = "legend", opacity = 0.9)
      } else {
        s <- sp_stats(); req(!is.null(s))
        sv <- s$values
        j <- dplyr::left_join(w, sv[, c("iso3", "value", "cluster", "p", "gi_z", "gi_class")], by = "iso3")
        if (input$sp_mode == "lisa") {
          cols <- ifelse(is.na(j$cluster), "#f7f7f7", LISA_COLS[j$cluster])
          lab <- sprintf("<b>%s</b><br>Value: %s %s<br>LISA: %s (p = %s)", j$name, fmt_num(j$value, 3), m$unit, j$cluster, fmt_p(j$p))
          prx |> addPolygons(data = j, group = "ind", fillColor = cols, fillOpacity = 0.85, color = "#999", weight = 0.4,
                             label = lapply(lab, htmltools::HTML), highlightOptions = highlightOptions(weight = 2, color = BRAND$ink, bringToFront = TRUE)) |>
            addLegend(colors = unname(LISA_COLS), labels = names(LISA_COLS), title = "Local Moran's I", position = "bottomright", layerId = "legend", opacity = 0.9)
        } else {
          cols <- ifelse(is.na(j$gi_class), "#f7f7f7", HOTSPOT_COLS[as.character(j$gi_class)])
          lab <- sprintf("<b>%s</b><br>Value: %s %s<br>Gi* z = %s → %s", j$name, fmt_num(j$value, 3), m$unit, fmt_num(j$gi_z, 2), j$gi_class)
          prx |> addPolygons(data = j, group = "ind", fillColor = cols, fillOpacity = 0.85, color = "#999", weight = 0.4,
                             label = lapply(lab, htmltools::HTML), highlightOptions = highlightOptions(weight = 2, color = BRAND$ink, bringToFront = TRUE)) |>
            addLegend(colors = unname(HOTSPOT_COLS), labels = names(HOTSPOT_COLS), title = "Getis–Ord Gi*", position = "bottomright", layerId = "legend", opacity = 0.9)
        }
      }
    })

    output$p_moran <- plotly::renderPlotly({
      s <- sp_stats(); req(!is.null(s)); sv <- s$values
      cols <- LISA_COLS[sv$cluster]; cols[sv$cluster == "Not significant"] <- "#9e9e9e"
      fit <- stats::lm(lag ~ z, sv)
      plotly::plot_ly(sv, x = ~z, y = ~lag, type = "scatter", mode = "markers", text = ~name,
                      marker = list(color = cols, size = 8, line = list(color = "#fff", width = 0.5)),
                      hovertemplate = "%{text}<br>z = %{x:.2f}, spatial lag = %{y:.2f}<extra></extra>") |>
        plotly::add_lines(x = range(sv$z), y = stats::predict(fit, data.frame(z = range(sv$z))), line = list(color = BRAND$ink, width = 2),
                          name = sprintf("slope = I = %.3f", s$moran$I), hoverinfo = "skip", inherit = FALSE) |>
        pl_theme(dark(), xlab = "Standardised value (z)", ylab = "Spatial lag of z", legend = "none", hovermode = "closest",
                 annotations = list(list(x = 0.02, y = 0.98, xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "left",
                                         text = sprintf("I = %.3f", s$moran$I)))) |>
        plotly::layout(shapes = list(list(type = "line", x0 = 0, x1 = 0, yref = "paper", y0 = 0, y1 = 1, line = list(color = "#bbb", dash = "dot")),
                                     list(type = "line", y0 = 0, y1 = 0, xref = "paper", x0 = 0, x1 = 1, line = list(color = "#bbb", dash = "dot")))) |>
        pl_config("moran_scatter")
    })

    output$p_perm <- plotly::renderPlotly({
      s <- sp_stats(); req(!is.null(s)); mi <- s$moran
      plotly::plot_ly(x = mi$sims, type = "histogram", nbinsx = 40, marker = list(color = hex_alpha(BRAND$sea, 0.5)), name = "Permuted I") |>
        pl_theme(dark(), xlab = "Moran's I under spatial randomness", ylab = "Frequency", legend = "none", hovermode = "closest") |>
        plotly::layout(shapes = list(list(type = "line", x0 = mi$I, x1 = mi$I, yref = "paper", y0 = 0, y1 = 1, line = list(color = BRAND$coral, width = 3))),
                       annotations = list(list(x = mi$I, y = 1, yref = "paper", text = sprintf("observed %.3f<br>p = %s", mi$I, fmt_p(mi$p)),
                                               showarrow = FALSE, yanchor = "bottom", font = list(color = BRAND$coral)))) |>
        pl_config("moran_permutation")
    })

    output$p_lat <- plotly::renderPlotly({
      s <- sp_stats(); req(!is.null(s)); m <- sp_meta(); sv <- s$values
      lg <- latitude_gradient(sv); req(!is.null(lg))
      sv$abslat <- abs(sv$lat)
      p <- plotly::plot_ly(sv, x = ~abslat, y = ~value, type = "scatter", mode = "markers", text = ~name,
                           marker = list(color = hex_alpha(BRAND$forest, 0.6), size = 7),
                           hovertemplate = paste0("%{text}<br>|lat| %{x:.0f}°: %{y:,.3~f} ", m$unit, "<extra></extra>"))
      if (!is.null(lg$curve)) p <- p |> plotly::add_lines(data = lg$curve, x = ~abslat, y = ~fit, line = list(color = BRAND$coral, width = 3), inherit = FALSE, hoverinfo = "skip")
      p |> pl_theme(dark(), xlab = "Absolute latitude (°)", ylab = m$unit, legend = "none", hovermode = "closest",
                    annotations = list(list(x = 0.98, y = 0.98, xref = "paper", yref = "paper", xanchor = "right", showarrow = FALSE,
                                            text = sprintf("Spearman ρ = %.2f (p = %s)", lg$rho, fmt_p(lg$p))))) |>
        pl_config("latitude_gradient")
    })

    output$sp_table <- DT::renderDT({
      s <- sp_stats(); req(!is.null(s)); sv <- s$values
      DT::datatable(sv |> dplyr::transmute(Country = name, Year = year, Value = signif(value, 4), `Local I` = round(Ii, 3),
                                           `LISA p` = signif(p, 2), `LISA cluster` = cluster, `Gi* z` = round(gi_z, 2), `Gi* class` = as.character(gi_class)),
                    rownames = FALSE, filter = "top", extensions = "Buttons",
                    options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "excel")))
    })

    # ---- Data & methods -----------------------------------------------------------------------
    output$panel_tab <- DT::renderDT({
      pn <- panel(); req(nrow(pn) > 0)
      DT::datatable(pn |> dplyr::transmute(Country = name, ISO3 = iso3, Region = region, Year = year, Value = signif(value, 5),
                                           Type = data_type, Dataset = dataset_label(dataset)),
                    rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE))
    })
    output$dl_panel <- downloadHandler(function() sprintf("global_panel_%s.csv", input$ind %||% "indicator"), function(file) {
      readr::write_csv(panel(), file, na = "")
    })

    observeEvent(input$ind, state$indicator <- input$ind, ignoreInit = TRUE)
  })
}
