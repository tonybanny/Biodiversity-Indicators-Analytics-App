# =============================================================================
# 33_mod_lab.R — Indicator Lab: multi-indicator analytics & Chart Studio
# (v18 could not compare multiple indicators, had no correlation matrix, no
# clustering and no composite indices.)
# =============================================================================

DEFAULT_LAB_IDS <- c("forest_pct", "pa_total", "rli", "pm25", "fert", "renew_cons", "co2_pc", "agri_land", "gdp_pc", "thr_mam", "water_stress", "urban")

mod_lab_ui <- function(id) {
  ns <- NS(id)
  navset_card_tab(id = ns("tabs"), full_screen = TRUE,
    nav_panel("Profile", icon = icon("bullseye"),
      layout_columns(col_widths = c(3, 4, 3, 2), class = "control-row",
        pick(ns("pf_countries"), "Countries (max 4)", NULL, multiple = TRUE, max_items = 4),
        pick(ns("pf_themes"), "Themes (axes)", THEMES, selected = THEMES[c(1, 3, 4, 5, 6, 7, 10, 11)], multiple = TRUE),
        sliderInput(ns("pf_year"), "Reference year", CONFIG$year_min, CONFIG$year_max, CONFIG$year_max - 1, 1, sep = ""),
        radioButtons(ns("pf_axis"), "Axes", c("Themes" = "theme", "DPSIR" = "dpsir"))),
      layout_columns(col_widths = c(6, 6),
        spin(plotlyOutput(ns("radar"), height = "520px")),
        div(selectInput(ns("sc_theme"), "Scorecard theme", THEMES, THEMES[3]), spin(plotlyOutput(ns("scorecard"), height = "470px"))))),
    nav_panel("Correlations", icon = icon("diagram-project"),
      layout_columns(col_widths = c(3, 3, 2, 2, 2), class = "control-row",
        radioButtons(ns("cr_mode"), "Correlate", c("Over time, within a country" = "time", "Across countries, one year" = "cross")),
        pick(ns("cr_ids"), "Indicators", NULL, multiple = TRUE),
        selectInput(ns("cr_method"), "Method", c("Spearman" = "spearman", "Pearson" = "pearson", "Kendall" = "kendall")),
        conditionalPanel(sprintf("input['%s'] == 'time'", ns("cr_mode")),
          selectInput(ns("cr_tf"), tagList("Transform ", info_tip("Trending series correlate spuriously; first differences or detrending remove shared trends.")),
                      c("First differences" = "diff", "Detrended" = "detrend", "Levels" = "levels"))),
        conditionalPanel(sprintf("input['%s'] == 'cross'", ns("cr_mode")), sliderInput(ns("cr_year"), "Year", CONFIG$year_min, CONFIG$year_max, CONFIG$year_max - 2, 1, sep = ""))),
      layout_columns(col_widths = c(7, 5),
        spin(plotlyOutput(ns("corr"), height = "560px")),
        div(sliderInput(ns("cr_thr"), "Network: minimum |r|", 0.3, 0.95, 0.6, 0.05), spin(plotlyOutput(ns("network"), height = "470px"))))),
    nav_panel("Clusters & PCA", icon = icon("circle-nodes"),
      layout_columns(col_widths = c(4, 2, 2, 2, 2), class = "control-row",
        pick(ns("cl_ids"), "Indicators", NULL, multiple = TRUE),
        sliderInput(ns("cl_year"), "Year", CONFIG$year_min, CONFIG$year_max, CONFIG$year_max - 2, 1, sep = ""),
        selectInput(ns("cl_method"), "Method", c("Hierarchical (Ward)" = "ward", "k-means" = "kmeans")),
        selectInput(ns("cl_k"), "Clusters", c("Auto (silhouette)" = "auto", 2:8)),
        checkboxInput(ns("cl_all"), "All countries", TRUE)),
      layout_columns(col_widths = c(8, 4),
        spin(plotlyOutput(ns("pca"), height = "560px")),
        div(DT::DTOutput(ns("cl_table")), uiOutput(ns("cl_note"))))),
    nav_panel("Composite index", icon = icon("layer-group"),
      layout_columns(col_widths = c(4, 2, 2, 2, 2), class = "control-row",
        pick(ns("ci_ids"), "Indicators", NULL, multiple = TRUE),
        selectInput(ns("ci_norm"), "Normalisation", c("Min-max (0-100)" = "minmax", "z-score → percentile" = "zscore", "Rank" = "rank")),
        selectInput(ns("ci_agg"), "Aggregation", c("Arithmetic (compensatory)" = "arithmetic", "Geometric (less compensatory)" = "geometric")),
        sliderInput(ns("ci_year"), "Year", CONFIG$year_min, CONFIG$year_max, CONFIG$year_max - 2, 1, sep = ""),
        actionButton(ns("ci_equal"), "Reset to equal weights", class = "btn-sm mt-4")),
      uiOutput(ns("ci_weights")),
      layout_columns(col_widths = c(7, 5), spin(plotlyOutput(ns("ci_plot"), height = "620px")), DT::DTOutput(ns("ci_table")))),
    nav_panel("Chart Studio", icon = icon("palette"),
      layout_sidebar(
        sidebar = sidebar(width = 300, title = "Design your chart", open = TRUE,
          selectInput(ns("cs_type"), "Chart type", c("Scatter" = "scatter", "Line" = "line", "Bar" = "bar", "Stacked area" = "area",
                                                     "Box plot" = "box", "Violin" = "violin", "Histogram" = "histogram", "Heatmap" = "heatmap")),
          pick(ns("cs_x"), "X variable", NULL), pick(ns("cs_y"), "Y variable", NULL),
          selectInput(ns("cs_color"), "Colour by", c("Region" = "region", "Country" = "name", "Data type" = "data_type", "None" = "none")),
          pick(ns("cs_countries"), "Countries (empty = all)", NULL, multiple = TRUE),
          sliderInput(ns("cs_years"), "Years", CONFIG$year_min, CONFIG$year_max, c(CONFIG$year_min, CONFIG$year_max), 1, sep = ""),
          selectInput(ns("cs_palette"), "Palette", c("Okabe-Ito (colour-blind safe)" = "okabe", "Viridis" = "viridis", "Magma" = "magma", "Set2" = "set2")),
          textInput(ns("cs_title"), "Title", ""), textInput(ns("cs_sub"), "Subtitle", ""), textInput(ns("cs_note"), "Annotation", ""),
          checkboxInput(ns("cs_logx"), "Log X"), checkboxInput(ns("cs_logy"), "Log Y"),
          checkboxInput(ns("cs_trend"), "OLS trend line (scatter)"), checkboxInput(ns("cs_anim"), "Animate by year (scatter)"),
          selectInput(ns("cs_fmt"), "Export format", c("PNG" = "png", "SVG (vector)" = "svg", "JPEG" = "jpeg", "WebP" = "webp")),
          sliderInput(ns("cs_scale"), "Export resolution (×)", 1, 6, 3, 1)),
        spin(plotlyOutput(ns("studio"), height = "620px")),
        p(class = "small text-muted", "Use the camera icon on the chart to export in the chosen format and resolution. Hover the modebar for zoom, pan and reset.")))
  )
}

mod_lab_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    nat_ids <- reactive({ p <- P(); intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)) })
    labels <- reactive({ cat <- P()$catalogue; stats::setNames(cat$name, cat$id) })

    observe({
      p <- P(); ch <- indicator_choices(p$catalogue, "theme", nat_ids()); cc <- country_choices(p$iso3s, FALSE)
      def <- intersect(DEFAULT_LAB_IDS, nat_ids())
      updateSelectizeInput(session, "pf_countries", choices = cc, selected = c(isolate(state$iso3), "IND"))
      for (i in c("cr_ids", "cl_ids")) updateSelectizeInput(session, i, choices = ch, selected = def)
      updateSelectizeInput(session, "ci_ids", choices = ch, selected = intersect(c("forest_pct", "pa_total", "rli", "pm25", "fert", "renew_cons"), nat_ids()))
      vars <- c(list(Panel = c("Year" = "year")), ch)
      updateSelectizeInput(session, "cs_x", choices = vars, selected = "gdp_pc")
      updateSelectizeInput(session, "cs_y", choices = ch, selected = "pm25")
      updateSelectizeInput(session, "cs_countries", choices = cc)
    }) |> bindEvent(state$data_version)

    latest_matrix <- function(ids, year, iso3s) {
      p <- P()
      v <- dplyr::bind_rows(lapply(ids, function(i) { x <- values_at_year(p$view, i, year, iso3s, 3, state$include_modelled); if (nrow(x)) x$id <- i; x }))
      if (!nrow(v)) return(NULL)
      w <- tidyr::pivot_wider(v[, c("iso3", "id", "value")], names_from = id, values_from = value)
      m <- as.matrix(w[, -1, drop = FALSE]); rownames(m) <- w$iso3; m
    }

    # ---- Profile ----------------------------------------------------------------------
    profile <- reactive({
      p <- P(); req(length(input$pf_countries) > 0)
      cat <- p$catalogue[p$catalogue$id %in% nat_ids() & p$catalogue$dir != 0, ]
      axis_col <- input$pf_axis
      if (axis_col == "theme") cat <- cat[cat$theme %in% input$pf_themes, ]
      M <- latest_matrix(cat$id, input$pf_year, setdiff(p$iso3s, "WLD")); req(!is.null(M))
      pct <- apply(M, 2, function(v) rank(v, na.last = "keep") / sum(is.finite(v)) * 100)
      pct <- matrix(pct, nrow = nrow(M), dimnames = dimnames(M))
      for (j in colnames(pct)) if (cat$dir[cat$id == j] < 0) pct[, j] <- 100 - pct[, j] + 100 / sum(is.finite(M[, j]))
      dplyr::bind_rows(lapply(input$pf_countries, function(iso) {
        if (!iso %in% rownames(pct)) return(NULL)
        v <- pct[iso, ]; ax <- cat[[axis_col]][match(names(v), cat$id)]
        tibble::tibble(name = iso3_to_name(iso), axis = ax, score = v) |> dplyr::filter(is.finite(score)) |>
          dplyr::group_by(name, axis) |> dplyr::summarise(score = mean(score), .groups = "drop")
      }))
    })
    output$radar <- renderPlotly(chart_radar(profile(), isTRUE(state$dark), paste("Biodiversity profile", input$pf_year)))
    output$scorecard <- renderPlotly({
      p <- P(); iso <- input$pf_countries[1] %||% state$iso3
      ids <- intersect(p$catalogue$id[p$catalogue$theme == input$sc_theme], nat_ids())
      d <- get_obs(p$view, ids, iso, year_seq(), state$include_modelled)
      if (!nrow(d)) return(empty_plot("No data for this theme"))
      d$label <- stringr::str_trunc(labels()[d$indicator_id], 42); d$dir <- p$catalogue$dir[match(d$indicator_id, p$catalogue$id)]
      chart_scorecard(d, isTRUE(state$dark), paste(input$sc_theme, "—", iso3_to_name(iso)))
    })

    # ---- Correlations -----------------------------------------------------------------
    corr <- reactive({
      p <- P(); ids <- input$cr_ids; req(length(ids) >= 2)
      if (input$cr_mode == "time") {
        d <- get_obs(p$view, ids, state$iso3, year_seq(), state$include_modelled)
        req(nrow(d) > 0)
        w <- tidyr::pivot_wider(d[, c("year", "indicator_id", "value")], names_from = indicator_id, values_from = value, values_fn = mean)
        w <- w[order(w$year), ]
        correlation_analysis(w[, -1], input$cr_method, input$cr_tf)
      } else {
        M <- latest_matrix(ids, input$cr_year, setdiff(p$iso3s, "WLD")); req(!is.null(M))
        correlation_analysis(as.data.frame(M), input$cr_method, "levels")
      }
    })
    output$corr <- renderPlotly(chart_corr(corr(), labels(), isTRUE(state$dark)))
    output$network <- renderPlotly(chart_network(corr(), labels(), input$cr_thr, isTRUE(state$dark)))

    # ---- Clusters ------------------------------------------------------------------------
    clus <- reactive({
      p <- P(); req(length(input$cl_ids) >= 2)
      isos <- if (isTRUE(input$cl_all)) setdiff(p$iso3s, "WLD") else unique(c(state$iso3, DEFAULT_ISO3))
      M <- latest_matrix(input$cl_ids, input$cl_year, isos); req(!is.null(M))
      M <- M[rowSums(is.finite(M)) >= ncol(M) * 0.6, , drop = FALSE]
      list(cl = cluster_countries(M, input$cl_k, input$cl_method), M = M)
    })
    output$pca <- renderPlotly({ r <- clus(); chart_pca(r$cl, iso3_to_name(rownames(r$M)), labels(), isTRUE(state$dark)) })
    output$cl_table <- DT::renderDT({
      r <- clus(); req(!is.null(r$cl))
      tab <- tibble::tibble(Country = iso3_to_name(rownames(r$M)), Cluster = r$cl$clusters, Region = iso3_to_region(rownames(r$M))) |> dplyr::arrange(Cluster, Country)
      DT::datatable(tab, rownames = FALSE, options = list(pageLength = 12, dom = "tip"))
    })
    output$cl_note <- renderUI({
      r <- clus(); req(!is.null(r$cl))
      p(class = "small text-muted mt-2", sprintf("%d countries × %d indicators, standardised; missing values replaced by column means. ", nrow(r$M), ncol(r$cl$Z)),
        if (!is.null(r$cl$sil_by_k)) sprintf("Silhouette by k: %s.", paste(sprintf("k=%d: %.2f", seq_along(r$cl$sil_by_k) + 1, r$cl$sil_by_k), collapse = ", ")))
    })

    # ---- Composite -----------------------------------------------------------------------
    output$ci_weights <- renderUI({
      ids <- input$ci_ids; req(length(ids) > 0)
      input$ci_equal
      div(class = "weights-grid", lapply(ids, function(i) sliderInput(session$ns(paste0("w_", i)), stringr::str_trunc(labels()[[i]], 34), 0, 10, 5, 1, ticks = FALSE)))
    })
    ci <- reactive({
      p <- P(); ids <- input$ci_ids; req(length(ids) >= 2)
      M <- latest_matrix(ids, input$ci_year, setdiff(p$iso3s, "WLD")); req(!is.null(M))
      w <- vapply(colnames(M), function(i) as.numeric(input[[paste0("w_", i)]] %||% 5), numeric(1))
      if (sum(w) == 0) w[] <- 1
      dirs <- p$catalogue$dir[match(colnames(M), p$catalogue$id)]; names(dirs) <- colnames(M)
      dirs[dirs == 0] <- 1
      r <- composite_index(M, w, dirs, input$ci_norm, input$ci_agg)
      eq <- composite_index(M, stats::setNames(rep(1, ncol(M)), colnames(M)), dirs, input$ci_norm, input$ci_agg)
      list(r = r, eq = eq, M = M)
    })
    output$ci_plot <- renderPlotly({ x <- ci(); chart_composite(x$r, iso3_to_name(rownames(x$M)), labels(), isTRUE(state$dark)) })
    output$ci_table <- DT::renderDT({
      x <- ci(); req(!is.null(x$r))
      tab <- tibble::tibble(Country = iso3_to_name(rownames(x$M)), Score = x$r$score, Rank = x$r$rank, `Rank (equal weights)` = x$eq$rank,
                            `Rank shift` = x$eq$rank - x$r$rank) |> dplyr::arrange(Rank)
      DT::datatable(tab, rownames = FALSE, caption = "Sensitivity: rank shift relative to equal weights", options = list(pageLength = 15, dom = "tip")) |>
        DT::formatRound("Score", 1)
    })

    # ---- Chart studio --------------------------------------------------------------------
    output$studio <- renderPlotly({
      p <- P(); req(input$cs_y, input$cs_x)
      isos <- if (length(input$cs_countries)) input$cs_countries else setdiff(p$iso3s, "WLD")
      yrs <- input$cs_years
      y <- get_obs(p$view, input$cs_y, isos, yrs, state$include_modelled)[, c("iso3", "year", "value", "data_type")]
      req(nrow(y) > 0)
      d <- if (input$cs_x == "year") dplyr::mutate(y, x = year, y = value) else {
        x <- get_obs(p$view, input$cs_x, isos, yrs, state$include_modelled)[, c("iso3", "year", "value")]
        dplyr::inner_join(dplyr::rename(x, x = value), dplyr::rename(y, y = value), by = c("iso3", "year"))
      }
      d$name <- iso3_to_name(d$iso3); d$region <- iso3_to_region(d$iso3); d$label <- paste(d$name, d$year)
      if (input$cs_type == "heatmap") d$label <- d$name
      if (input$cs_type %in% c("line", "area")) d <- d[order(d$x), ]
      ym <- ind_meta(p$catalogue, input$cs_y); xm <- if (input$cs_x == "year") list(name = "Year", unit = "") else ind_meta(p$catalogue, input$cs_x)
      chart_studio(d, list(type = input$cs_type, color = if (input$cs_color == "none") NULL else input$cs_color, palette = input$cs_palette,
                           title = if (nzchar(input$cs_title)) input$cs_title else paste(ym$name, "vs", xm$name),
                           subtitle = if (nzchar(input$cs_sub)) input$cs_sub else NULL, note = input$cs_note,
                           xlab = paste(xm$name, if (nzchar(xm$unit)) paste0("(", xm$unit, ")") else ""), ylab = paste0(ym$name, " (", ym$unit, ")"),
                           source = ym$source, log_x = input$cs_logx, log_y = input$cs_logy, trendline = input$cs_trend,
                           animate = input$cs_anim, format = input$cs_fmt, scale = input$cs_scale), isTRUE(state$dark))
    })
  })
}
