# =============================================================================
# 31_mod_explorer.R — single-indicator deep dive
# Replaces v18's "Trend Analysis" accordion: forecast horizon input that did
# nothing, hard-coded LOESS span, "2 of 15" placeholder KPI, no search across
# 80 indicators, and two observers racing to fill the same reactive value.
# =============================================================================

mod_explorer_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(width = 320, title = "Selection", open = "desktop",
      pick(ns("country"), "Country or entity", NULL),
      selectInput(ns("scheme"), "Group indicators by", SCHEMES),
      selectInput(ns("group"), "Category", NULL),
      pick(ns("indicator"), "Indicator", NULL, placeholder = "Search indicators with real data…"),
      year_slider(ns("years")),
      accordion(open = FALSE,
        accordion_panel("Data handling", icon = icon("sliders"),
          selectInput(ns("gapfill"), tagList("Gap filling ", info_tip("Interpolates short gaps; filled points are drawn hollow and labelled 'Gap-filled'.")),
                      c("None" = "none", "Linear" = "linear", "Natural spline" = "spline", "Carry forward (LOCF)" = "locf")),
          numericInput(ns("maxgap"), "Maximum gap to fill (years)", 3, 1, 10, 1)
        )
      ),
      uiOutput(ns("provenance"))
    ),
    uiOutput(ns("kpis")),
    navset_card_tab(id = ns("tabs"), full_screen = TRUE,
      nav_panel("Trend", icon = icon("chart-line"),
        layout_columns(col_widths = c(3, 3, 3, 3), class = "control-row",
          radioButtons(ns("method"), "Trend model", c("LOESS" = "loess", "GAM" = "gam", "Linear" = "linear", "Sen (robust)" = "sen"), inline = TRUE),
          div(conditionalPanel(sprintf("input['%s'] == 'loess'", ns("method")),
                checkboxInput(ns("span_auto"), "Auto span (LOOCV)", TRUE),
                conditionalPanel(sprintf("!input['%s']", ns("span_auto")), sliderInput(ns("span"), "Span", 0.3, 1, 0.75, 0.05))),
              conditionalPanel(sprintf("input['%s'] == 'gam'", ns("method")),
                checkboxInput(ns("k_auto"), "Auto basis dimension (k-index)", TRUE),
                conditionalPanel(sprintf("!input['%s']", ns("k_auto")), sliderInput(ns("k"), "Basis dimension k", 3, 20, 6, 1)))),
          selectInput(ns("level"), "Confidence level", c("80%" = 0.8, "90%" = 0.9, "95%" = 0.95, "99%" = 0.99), 0.95),
          checkboxGroupInput(ns("layers"), "Layers", c("Confidence band" = "ci", "Structural breaks" = "breaks", "Policy events" = "policies",
                                                       "Reported uncertainty" = "reported", "Notes" = "notes", "Log scale" = "log"),
                             selected = c("ci", "policies", "notes"), inline = TRUE)
        ),
        spin(plotlyOutput(ns("trend_plot"), height = "500px")),
        uiOutput(ns("alt")),
        layout_columns(col_widths = c(8, 4),
          card(class = "insight-card", card_header(icon("lightbulb"), " Interpretation"), card_body(uiOutput(ns("narrative")))),
          card(card_header(icon("note-sticky"), " Add a note to this chart"),
               card_body(numericInput(ns("note_year"), "Year", CONFIG$year_max, CONFIG$year_min, CONFIG$year_max),
                         textInput(ns("note_text"), "Note", placeholder = "e.g. methodology change"),
                         textInput(ns("note_author"), "Your name (optional)"),
                         actionButton(ns("note_add"), "Save note", icon = icon("floppy-disk"), class = "btn-sm btn-outline-primary"))))
      ),
      nav_panel("Forecast", icon = icon("wand-magic-sparkles"),
        layout_columns(col_widths = c(4, 2, 2, 2, 2), class = "control-row",
          checkboxGroupInput(ns("models"), "Models", FORECAST_MODELS, selected = FORECAST_MODELS, inline = TRUE),
          sliderInput(ns("horizon"), "Horizon (years)", 1, 20, 10, 1),
          selectizeInput(ns("levels"), "Interval levels (%)", c(50, 80, 90, 95, 99), selected = c(80, 95), multiple = TRUE),
          sliderInput(ns("holdout"), "Hold-out share", 0.1, 0.4, 0.2, 0.05),
          selectInput(ns("show_model"), "Display model", c("Best (lowest MASE)" = "best", FORECAST_MODELS))
        ),
        spin(plotlyOutput(ns("fc_plot"), height = "480px")),
        layout_columns(col_widths = c(6, 6),
          card(card_header("Out-of-sample accuracy", info_tip("Models are refitted on the first part of the series and scored on the hold-out years. MASE < 1 beats a naive forecast; coverage = share of hold-out values inside the 95% interval.")),
               card_body(DT::DTOutput(ns("fc_acc")))),
          card(card_header("Model specification & diagnostics"), card_body(DT::DTOutput(ns("fc_spec")), uiOutput(ns("fc_diag")))))
      ),
      nav_panel("Stripes", icon = icon("barcode"),
        p(class = "text-muted small mt-2", "Inspired by warming stripes: each bar is a year, coloured by its deviation from the period mean — direction-aware, so blue is always 'better'."),
        spin(plotlyOutput(ns("stripes"), height = "260px"))),
      nav_panel("Diagnostics", icon = icon("stethoscope"), value = "diag",
        layout_columns(col_widths = c(6, 6),
          card(card_header("Structural breaks (Bai-Perron, BIC)"), card_body(uiOutput(ns("break_txt")), spin(plotlyOutput(ns("break_plot"), height = "320px")))),
          card(card_header("Residual autocorrelation (linear fit)"), card_body(spin(plotlyOutput(ns("acf_plot"), height = "320px")),
               p(class = "small text-muted", "Bars outside the dashed band suggest autocorrelated residuals — OLS p-values will be optimistic; prefer Mann-Kendall or GLS.")))
        )),
      nav_panel("Data", icon = icon("table"),
        div(class = "d-flex gap-2 my-2", downloadButton(ns("dl_csv"), "CSV", class = "btn-sm"), downloadButton(ns("dl_xlsx"), "Excel", class = "btn-sm")),
        DT::DTOutput(ns("table"))),
      nav_panel("About this indicator", icon = icon("circle-info"),
        uiOutput(ns("meta_card")),
        layout_columns(col_widths = c(6, 6),
          card(card_header("Related indicators"), card_body(uiOutput(ns("related")))),
          card(card_header("Key literature (OpenAlex)"), card_body(actionButton(ns("lit"), "Find highly-cited papers", icon = icon("book-open"), class = "btn-sm"), uiOutput(ns("lit_out")))))),
      nav_panel("Reproduce", icon = icon("code"),
        p(class = "small text-muted mt-2", "R code reproducing this view — for theses, papers and teaching."),
        verbatimTextOutput(ns("code")), downloadButton(ns("dl_code"), "Download .R script", class = "btn-sm"))
    )
  )
}

mod_explorer_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- selection synchronisation ------------------------------------------------
    observe({
      p <- P()
      updateSelectizeInput(session, "country", choices = country_choices(p$iso3s), selected = isolate(state$iso3), server = FALSE)
    }) |> bindEvent(state$data_version)

    observeEvent(input$scheme, {
      g <- scheme_groups(P()$catalogue, input$scheme)
      updateSelectInput(session, "group", choices = c("All categories" = "", names(g)))
    })

    ind_ids <- reactive({
      p <- P(); req(input$country)
      ids <- available_ids(p$view, input$country, state$include_modelled)
      if (input$country != "WLD") ids <- union(ids, intersect(p$catalogue$id[p$catalogue$scale == "global"], names(p$view$by_ind)))
      if (nzchar(input$group %||% "")) ids <- intersect(ids, scheme_groups(p$catalogue, input$scheme)[[input$group]])
      ids
    })

    observe({
      ch <- indicator_choices(P()$catalogue, input$scheme %||% "theme", ind_ids())
      cur <- isolate(input$indicator); if (!length(cur) || !nzchar(cur)) cur <- isolate(state$indicator)
      sel <- if (cur %in% unlist(ch)) cur else unlist(ch)[1]
      updateSelectizeInput(session, "indicator", choices = ch, selected = sel)
    })

    observeEvent(input$country, if (!identical(input$country, state$iso3)) state$iso3 <- input$country, ignoreInit = TRUE)
    observeEvent(input$indicator, if (nzchar(input$indicator) && !identical(input$indicator, state$indicator)) state$indicator <- input$indicator, ignoreInit = TRUE)
    observeEvent(input$years, state$years <- input$years, ignoreInit = TRUE)
    observeEvent(state$iso3, if (!identical(state$iso3, input$country)) updateSelectizeInput(session, "country", selected = state$iso3))
    observeEvent(state$indicator, if (!identical(state$indicator, input$indicator) && state$indicator %in% names(P()$view$by_ind))
      updateSelectizeInput(session, "indicator", selected = state$indicator))
    observeEvent(state$advanced, if (isTRUE(state$advanced)) nav_show("tabs", "diag") else nav_hide("tabs", "diag"))

    # ---- data ---------------------------------------------------------------------
    meta <- reactive({ req(input$indicator); ind_meta(P()$catalogue, input$indicator) })
    iso <- reactive({ req(input$country); if (isTRUE(meta()$scale == "global")) "WLD" else input$country })
    yrs <- debounce(reactive(input$years), 400)

    series <- reactive({
      req(meta())
      d <- get_obs(P()$view, input$indicator, iso(), yrs(), state$include_modelled)
      if (input$gapfill != "none" && nrow(d) >= 3) d <- gap_fill(d, input$gapfill, input$maxgap)
      d[order(d$year), ]
    })
    summ <- reactive(series_summary(series(), meta()))

    output$provenance <- renderUI({
      d <- series(); req(nrow(d) > 0)
      provenance_ui(d, meta())
    })

    output$kpis <- renderUI({
      s <- summ(); m <- meta()
      if (s$n == 0) return(div(class = "alert alert-info", icon("circle-info"), " No data for this selection. Try another country, widen the years, or enable modelled series in Settings."))
      rank_txt <- local({
        peers <- values_at_year(P()$view, input$indicator, s$last_year, NULL, 2, state$include_modelled)
        peers <- peers[peers$iso3 != "WLD", ]
        if (nrow(peers) < 3 || !iso() %in% peers$iso3) return("—")
        sc <- if (isTRUE(m$dir < 0)) -peers$value else peers$value
        sprintf("%d / %d", rank(-sc, ties.method = "min")[peers$iso3 == iso()], nrow(peers))
      })
      theme_status <- switch(s$status, Improving = "success", Deteriorating = "danger", Stable = "secondary", "light")
      layout_columns(col_widths = c(3, 3, 3, 3), class = "kpi-row",
        kpi(paste("Latest value ·", s$last_year), fmt_num(s$last, 3), m$unit, "gauge-high", "primary"),
        kpi(sprintf("Change since %d", s$first_year), fmt_pct(s$pct_change), sprintf("Sen slope %s per year", fmt_num(s$sen, 3)), "arrow-trend-up",
            if (is.na(s$pct_change)) "secondary" else if ((s$pct_change * (m$dir %||% 0)) > 0) "success" else if ((s$pct_change * (m$dir %||% 0)) < 0) "warning" else "info"),
        kpi("Trend status", paste(STATUS_ICONS[[s$status]] %||% "", s$status), sprintf("Mann-Kendall p = %s · τ = %s", fmt_p(s$mk_p), fmt_num(s$mk_tau, 2)), "stethoscope", theme_status),
        kpi("Cross-country rank", rank_txt, if (m$dir == 0) "Rank by value (context-dependent indicator)" else "1 = best performer", "ranking-star", "info"))
    })

    # ---- trend ----------------------------------------------------------------------
    fit <- reactive({
      d <- series(); m <- meta(); req(nrow(d) >= 3)
      safely(fit_trend(d$year, d$value, input$method,
                       span = if (isTRUE(input$span_auto)) "auto" else input$span,
                       k = if (isTRUE(input$k_auto)) "auto" else input$k,
                       level = as.numeric(input$level), min_b = m$min_b, max_b = m$max_b), label = "trend fit")
    })
    breaks <- reactive({ d <- series(); detect_breaks(d$year, d$value) })
    pols <- reactive({ policies_for(policy_db(P()$con), iso(), yrs()) })
    notes <- reactive({
      state$notes_version
      DBI::dbGetQuery(P()$con, "SELECT year, text, author FROM annotations WHERE iso3 = ? AND indicator_id = ?", params = list(iso(), input$indicator))
    })

    output$trend_plot <- renderPlotly({
      d <- series(); m <- meta()
      if (!nrow(d)) return(empty_plot())
      L <- input$layers
      chart_trend(d, fit(), m, iso3_to_name(iso()), list(
        show_ci = "ci" %in% L, level = as.numeric(input$level), show_reported = "reported" %in% L, log_y = "log" %in% L,
        breaks = if ("breaks" %in% L) breaks() else NULL, policies = if ("policies" %in% L) pols() else NULL,
        annotations = if ("notes" %in% L) notes() else NULL, dark = isTRUE(state$dark)))
    })
    output$alt <- renderUI(p(class = "visually-hidden", `aria-live` = "polite", chart_alt_text(meta(), summ(), iso3_to_name(iso()))))

    output$narrative <- renderUI({
      req(meta())
      ctx <- build_ai_context(P()$view, P()$catalogue, iso(), input$indicator, yrs(), state$include_modelled)
      tagList(md_to_html(narrate_series(ctx)),
              if (!is.null(fit())) p(class = "small text-muted mb-0", icon("chart-line"), " ", fit()$info$label))
    })

    observeEvent(input$note_add, {
      req(nzchar(input$note_text))
      DBI::dbExecute(P()$con, "INSERT INTO annotations (iso3, indicator_id, year, text, author, created) VALUES (?,?,?,?,?,?)",
                     params = list(iso(), input$indicator, as.integer(input$note_year), input$note_text,
                                   if (nzchar(input$note_author)) input$note_author else "anonymous", format(Sys.time())))
      state$notes_version <- (state$notes_version %||% 0) + 1
      updateTextInput(session, "note_text", value = "")
      showNotification("Note saved — visible to all users of this platform instance.", type = "message")
    })

    # ---- forecast --------------------------------------------------------------------
    fc <- reactive({
      d <- series(); m <- meta(); req(nrow(d) >= 6, length(input$models) > 0)
      lv <- as.numeric(input$levels %||% c(80, 95)); if (!length(lv)) lv <- c(80, 95)
      forecast_suite(d$year, d$value, input$horizon, lv, input$models, input$holdout, m$min_b, m$max_b)
    }) |> bindCache(input$indicator, iso(), yrs(), input$models, input$horizon, input$levels, input$holdout,
                    input$gapfill, input$maxgap, state$include_modelled, state$data_version)

    output$fc_plot <- renderPlotly({
      d <- series()
      if (nrow(d) < 6) return(empty_plot("At least 6 observations are needed for forecasting"))
      f <- fc(); if (!is.null(f$error)) return(empty_plot(f$error))
      mdl <- if (input$show_model == "best" || !input$show_model %in% f$fc$model) f$best else input$show_model
      chart_forecast(f, meta(), mdl, TRUE, isTRUE(state$dark), iso3_to_name(iso()))
    })
    output$fc_acc <- DT::renderDT({
      f <- fc(); req(is.null(f$error))
      a <- f$accuracy
      if (is.null(a)) return(DT::datatable(data.frame(Note = "Series too short for hold-out validation (need ≥ 8 points)."), rownames = FALSE, options = list(dom = "t")))
      a$best <- ifelse(a$model == f$best, "★", "")
      DT::datatable(a, rownames = FALSE, options = list(dom = "t", pageLength = 10)) |>
        DT::formatSignif(c("RMSE", "MAE", "MAPE", "MASE"), 3) |> DT::formatRound("coverage", 0)
    })
    output$fc_spec <- DT::renderDT({
      f <- fc(); req(is.null(f$error))
      DT::datatable(f$specs, rownames = FALSE, options = list(dom = "t")) |> DT::formatRound(c("AIC", "AICc", "BIC"), 1)
    })
    output$fc_diag <- renderUI({
      f <- fc(); req(is.null(f$error)); g <- f$diagnostics
      tags$ul(class = "small mt-2",
        tags$li(sprintf("Transform: %s (keeps intervals inside physical bounds).", f$transform)),
        tags$li(sprintf("ADF p = %s → %s.", fmt_p(g$adf_p), if (is.na(g$adf_p)) "not computed" else if (g$adf_p < 0.05) "stationary (reject unit root)" else "unit root not rejected")),
        tags$li(sprintf("KPSS (trend) p = %s → %s; differences suggested: %s.", fmt_p(g$kpss_p),
                        if (is.na(g$kpss_p)) "not computed" else if (g$kpss_p < 0.05) "not trend-stationary" else "trend-stationary", g$ndiffs %||% "—")),
        tags$li(sprintf("Ljung-Box on %s residuals p = %s → %s.", g$lb_model %||% "best model", fmt_p(g$ljung_box_p),
                        if (is.na(g$ljung_box_p)) "not computed" else if (g$ljung_box_p < 0.05) "remaining autocorrelation — intervals may be too narrow" else "residuals consistent with white noise")),
        tags$li(sprintf("Hold-out: last %d of %d years.", g$holdout, g$n)))
    })

    output$stripes <- renderPlotly(chart_stripes(series(), meta(), isTRUE(state$dark), iso3_to_name(iso())))

    # ---- diagnostics -----------------------------------------------------------------
    output$break_txt <- renderUI({
      b <- breaks()
      p(class = "small", b$note, if (length(b$years)) strong(" New regime from: ", paste(b$years, collapse = ", ")))
    })
    output$break_plot <- renderPlotly({
      d <- series(); b <- breaks(); req(nrow(d) > 0)
      chart_trend(d, NULL, meta(), iso3_to_name(iso()), list(breaks = b, policies = pols(), dark = isTRUE(state$dark)))
    })
    output$acf_plot <- renderPlotly({
      d <- series(); req(nrow(d) >= 6)
      r <- stats::residuals(stats::lm(value ~ year, d))
      a <- stats::acf(r, plot = FALSE, lag.max = min(10, nrow(d) - 2))
      ci <- 1.96 / sqrt(nrow(d))
      plotly::plot_ly(x = a$lag[-1], y = a$acf[-1], type = "bar", marker = list(color = BRAND$sea), name = "ACF") |>
        pl_theme(isTRUE(state$dark), xlab = "Lag (years)", ylab = "Autocorrelation", legend = "none", hovermode = "closest") |>
        plotly::layout(shapes = list(list(type = "line", x0 = 0.5, x1 = max(a$lag), y0 = ci, y1 = ci, line = list(dash = "dash", color = BRAND$coral)),
                                     list(type = "line", x0 = 0.5, x1 = max(a$lag), y0 = -ci, y1 = -ci, line = list(dash = "dash", color = BRAND$coral))))
    })

    # ---- data, metadata, code --------------------------------------------------------
    output$table <- DT::renderDT({
      d <- series(); req(nrow(d) > 0)
      out <- d |> dplyr::transmute(Year = year, Value = signif(value, 5), Lower = signif(lower, 4), Upper = signif(upper, 4),
                                   Type = DATA_TYPE_LABELS[data_type], Source = source, Retrieved = retrieved)
      dt_table(out, 15) |> DT::formatStyle("Type", backgroundColor = DT::styleEqual(unname(DATA_TYPE_LABELS), c("#e6f4ea", "#fff4d6", "#e3f0fb", "#eeeeee")))
    })
    fname <- function(ext) paste0(slugify(paste(meta()$name, iso3_to_name(iso()))), "_", Sys.Date(), ".", ext)
    out_df <- function() { d <- series(); d$country <- iso3_to_name(d$iso3); d$indicator <- meta()$name; d$unit <- meta()$unit; d }
    output$dl_csv <- downloadHandler(function() fname("csv"), function(file) readr::write_csv(out_df(), file, na = ""))
    output$dl_xlsx <- downloadHandler(function() fname("xlsx"), function(file) writexl::write_xlsx(list(data = out_df(), metadata = as.data.frame(meta()[c("id", "name", "unit", "source", "url", "theme", "dpsir")])), file))

    output$meta_card <- renderUI({
      m <- meta()
      gbf <- if (!is.na(m$gbf)) paste(GBF_LABELS[strsplit(m$gbf, ";")[[1]]], collapse = "; ") else "—"
      card(class = "meta-card",
           card_body(
             h3(class = "h5", icon(THEME_ICONS[[m$theme]] %||% "leaf"), " ", m$name),
             if (nzchar(m$desc %||% "")) p(m$desc),
             tags$dl(class = "row small mb-0",
               tags$dt(class = "col-sm-3", "Unit"), tags$dd(class = "col-sm-9", m$unit),
               tags$dt(class = "col-sm-3", "Desirable direction"), tags$dd(class = "col-sm-9", switch(as.character(m$dir), "1" = "Higher is better", "-1" = "Lower is better", "Context-dependent")),
               tags$dt(class = "col-sm-3", "Theme / macro"), tags$dd(class = "col-sm-9", paste(m$theme, "/", m$macro)),
               tags$dt(class = "col-sm-3", "DPSIR role"), tags$dd(class = "col-sm-9", m$dpsir),
               tags$dt(class = "col-sm-3", "GBF"), tags$dd(class = "col-sm-9", gbf),
               tags$dt(class = "col-sm-3", "SDG"), tags$dd(class = "col-sm-9", m$sdg %||% "—"),
               tags$dt(class = "col-sm-3", "Valid range"), tags$dd(class = "col-sm-9", paste(fmt_num(m$min_b), "to", fmt_num(m$max_b))),
               tags$dt(class = "col-sm-3", "Source"), tags$dd(class = "col-sm-9", if (nzchar(m$url)) tags$a(href = m$url, target = "_blank", rel = "noopener", m$source) else m$source),
               tags$dt(class = "col-sm-3", "Live feed"), tags$dd(class = "col-sm-9", if (!is.na(m$wdi)) paste("World Bank WDI", m$wdi) else if (!is.na(m$sdg_series)) paste("UN SDG series", m$sdg_series) else if (m$id == "gbif_records") "GBIF API" else "None"),
               tags$dt(class = "col-sm-3", "Data library"), tags$dd(class = "col-sm-9",
                 if (isTRUE(m$in_library)) tagList(badge("Real data", "success"), " ", m$lib_publisher, tags$br(),
                   tags$span(class = "text-muted", sprintf("%s · %s · licence: %s", m$lib_vintage, m$lib_coverage, m$lib_licence)),
                   if (!is.na(m$lib_note) && nzchar(m$lib_note)) tagList(tags$br(), tags$span(class = "text-muted", m$lib_note)))
                 else badge("Not in library", "warning")),
               tags$dt(class = "col-sm-3", "Data status"), tags$dd(class = "col-sm-9", m$model_method)),
          tags$hr(), h6(icon("book"), " Reference database entry"), reference_card(m)))
    })
    output$related <- renderUI({
      p <- P(); m <- meta()
      rel <- p$catalogue[p$catalogue$theme == m$theme & p$catalogue$id != m$id & p$catalogue$id %in% names(p$view$by_ind), ]
      if (!nrow(rel)) return(p("None"))
      div(class = "related-list", lapply(utils::head(seq_len(nrow(rel)), 14), function(i)
        actionLink(ns(paste0("rel_", rel$id[i])), rel$name[i], class = "badge rounded-pill text-bg-light me-1 mb-1",
                   onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("goto_ind"), rel$id[i]))))
    })
    observeEvent(input$goto_ind, updateSelectizeInput(session, "indicator", selected = input$goto_ind))
    lit <- eventReactive(input$lit, fetch_literature(paste(meta()$name, "biodiversity indicator")))
    output$lit_out <- renderUI({
      l <- lit()
      if (is.null(l)) return(p(class = "small text-muted mt-2", "Could not reach OpenAlex (offline?). Try ", tags$a(href = paste0("https://scholar.google.com/scholar?q=", utils::URLencode(meta()$name)), target = "_blank", "Google Scholar"), "."))
      tags$ol(class = "small mt-2", lapply(seq_len(nrow(l)), function(i) tags$li(
        if (!is.na(l$doi[i])) tags$a(href = l$doi[i], target = "_blank", l$title[i]) else l$title[i],
        sprintf(" (%s%s; cited %s×)", l$year[i], if (!is.na(l$venue[i])) paste0(", ", l$venue[i]) else "", l$cited_by[i]))))
    })
    output$code <- renderText(reproducible_code(iso(), input$indicator, yrs(), input$method, meta()))
    output$dl_code <- downloadHandler(function() fname("R"), function(file) writeLines(reproducible_code(iso(), input$indicator, yrs(), input$method, meta()), file))
  })
}
