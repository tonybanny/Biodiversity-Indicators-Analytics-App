# =============================================================================
# 32_mod_compare.R — multi-country comparison
# v18 limited comparison to a hand-picked list (with "United States" hard-coded
# as excluded), had two competing renderers (the active one ignored the
# chosen comparison method), and could not compare all countries at once.
# =============================================================================

mod_compare_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(width = 320, title = "Comparison",
      pick(ns("indicator"), "Indicator", NULL),
      radioButtons(ns("set"), "Countries", c("Custom selection" = "custom", "All monitored" = "all", "A region" = "region", "Megadiverse (17)" = "mega"), "custom"),
      conditionalPanel(sprintf("input['%s'] == 'custom'", ns("set")), pick(ns("countries"), NULL, NULL, multiple = TRUE, placeholder = "Add countries…")),
      conditionalPanel(sprintf("input['%s'] == 'region'", ns("set")), selectInput(ns("region"), NULL, NULL)),
      selectInput(ns("method"), "Values", c("Absolute" = "absolute", "Indexed (base year = 100)" = "indexed", "% change since base year" = "percent",
                                            "z-score (within country)" = "z", "Per capita (÷ population)" = "percap", "Per 1,000 km² of land" = "perarea")),
      conditionalPanel(sprintf("['indexed','percent'].includes(input['%s'])", ns("method")), numericInput(ns("base"), "Base year", 2010, CONFIG$year_min, CONFIG$year_max)),
      year_slider(ns("years")),
      pick(ns("highlight"), "Highlight", NULL, multiple = TRUE, placeholder = "Emphasise countries (optional)")
    ),
    navset_card_tab(id = ns("view"), full_screen = TRUE,
      nav_panel("Lines", icon = icon("chart-line"), spin(plotlyOutput(ns("lines"), height = "540px"))),
      nav_panel("Small multiples", icon = icon("table-cells"), spin(plotOutput(ns("multiples"), height = "640px"))),
      nav_panel("Slope chart", icon = icon("arrow-right-arrow-left"),
        layout_columns(col_widths = c(3, 3), numericInput(ns("y1"), "From year", 2005, CONFIG$year_min, CONFIG$year_max), numericInput(ns("y2"), "To year", CONFIG$year_max - 1, CONFIG$year_min, CONFIG$year_max)),
        spin(plotlyOutput(ns("slope"), height = "560px"))),
      nav_panel("Ranking", icon = icon("ranking-star"), spin(plotlyOutput(ns("bump"), height = "560px"))),
      nav_panel("Animated bubbles", icon = icon("circle-dot"),
        layout_columns(col_widths = c(3, 3, 3, 3),
          pick(ns("bx"), "X axis", NULL), pick(ns("by"), "Y axis", NULL), pick(ns("bs"), "Bubble size", NULL),
          div(checkboxInput(ns("logx"), "Log X", FALSE), checkboxInput(ns("logy"), "Log Y", FALSE))),
        spin(plotlyOutput(ns("bubble"), height = "560px")))
    ),
    card(card_header(icon("table"), " Summary statistics", class = "d-flex justify-content-between"),
         card_body(DT::DTOutput(ns("table"))))
  )
}

mod_compare_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    observe({
      p <- P()
      ch <- indicator_choices(p$catalogue, "theme", intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)))
      updateSelectizeInput(session, "indicator", choices = ch, selected = isolate(state$indicator))
      cc <- country_choices(p$iso3s, include_world = FALSE)
      updateSelectizeInput(session, "countries", choices = cc, selected = c(isolate(state$iso3), "COL", "IDN", "COD", "IND"))
      updateSelectizeInput(session, "highlight", choices = cc, selected = isolate(state$iso3))
      updateSelectInput(session, "region", choices = sort(setdiff(unique(iso3_to_region(p$iso3s)), "World")))
      all_ch <- indicator_choices(p$catalogue, "theme", intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)))
      updateSelectizeInput(session, "bx", choices = all_ch, selected = "gdp_pc")
      updateSelectizeInput(session, "by", choices = all_ch, selected = isolate(state$indicator))
      updateSelectizeInput(session, "bs", choices = c("Constant" = "", all_ch), selected = "pop")
    }) |> bindEvent(state$data_version)
    observeEvent(state$indicator, if (!identical(state$indicator, input$indicator)) updateSelectizeInput(session, "indicator", selected = state$indicator), ignoreInit = TRUE)

    meta <- reactive({ req(input$indicator); ind_meta(P()$catalogue, input$indicator) })
    isos <- reactive({
      p <- P(); base <- setdiff(p$iso3s, "WLD")
      switch(input$set, custom = input$countries, all = base, region = base[iso3_to_region(base) == input$region],
             mega = intersect(base, MEGADIVERSE))
    })
    yrs <- debounce(reactive(input$years), 400)

    df <- reactive({
      req(length(isos()) > 0, input$indicator)
      p <- P()
      d <- get_obs(p$view, input$indicator, isos(), yrs(), state$include_modelled)
      req(nrow(d) > 0)
      d$name <- iso3_to_name(d$iso3)
      if (input$method %in% c("percap", "perarea")) {
        den_id <- if (input$method == "percap") "pop" else "forest_km2"
        den <- get_obs(p$view, den_id, isos(), yrs(), state$include_modelled)[, c("iso3", "year", "value")]
        if (input$method == "perarea") {   # land area = forest km2 / forest share
          fp <- get_obs(p$view, "forest_pct", isos(), yrs(), state$include_modelled)[, c("iso3", "year", "value")]
          den <- dplyr::inner_join(den, fp, by = c("iso3", "year")) |> dplyr::transmute(iso3, year, value = value.x / (value.y / 100) / 1000)
        }
        d <- dplyr::inner_join(d, dplyr::rename(den, den = value), by = c("iso3", "year"))
        d$y <- d$value / d$den
      } else d$y <- d$value
      base <- input$base %||% CONFIG$year_min
      d <- d |> dplyr::group_by(iso3) |> dplyr::arrange(year, .by_group = TRUE) |>
        dplyr::mutate(y = switch(input$method,
          indexed = { b <- y[which.min(abs(year - base))]; if (abs(b) > 1e-12) y / b * 100 else NA_real_ },
          percent = { b <- y[which.min(abs(year - base))]; if (abs(b) > 1e-12) (y - b) / abs(b) * 100 else NA_real_ },
          z = { s <- stats::sd(y); if (is.finite(s) && s > 0) (y - mean(y)) / s else 0 * y },
          y)) |> dplyr::ungroup()
      d
    })
    ylab <- reactive(switch(input$method, absolute = meta()$unit, indexed = paste0("Index (", input$base, " = 100)"),
                            percent = paste0("% change since ", input$base), z = "z-score", percap = paste(meta()$unit, "per person"),
                            perarea = paste(meta()$unit, "per 1,000 km²")))

    output$lines <- renderPlotly({
      chart_compare(df(), meta(), ylab(), isTRUE(state$dark), input$highlight, subtitle = sprintf("%d countries · %s", length(unique(df()$iso3)), ylab()))
    })
    output$multiples <- renderPlot({
      d <- df(); hl <- input$highlight
      ggplot2::ggplot(d, ggplot2::aes(year, y)) +
        ggplot2::geom_line(ggplot2::aes(colour = iso3 %in% hl, linetype = data_type == "modelled"), linewidth = 0.9, show.legend = FALSE) +
        ggplot2::scale_colour_manual(values = c(`FALSE` = BRAND$sea, `TRUE` = BRAND$coral)) +
        ggplot2::facet_wrap(~name, scales = "free_y") +
        ggplot2::labs(title = meta()$name, subtitle = paste(ylab(), "· dashed = modelled"), x = NULL, y = NULL, caption = meta()$source) +
        theme_report(11)
    }, res = 96)
    output$slope <- renderPlotly(chart_slope(df(), input$y1, input$y2, meta(), isTRUE(state$dark)))
    output$bump <- renderPlotly({
      d <- df(); yrs_k <- sort(unique(d$year)); yrs_k <- yrs_k[seq(1, length(yrs_k), by = max(1, floor(length(yrs_k) / 8)))]
      chart_bump(d[d$year %in% yrs_k, ], meta(), isTRUE(state$dark))
    })
    output$bubble <- renderPlotly({
      req(input$bx, input$by); p <- P()
      g <- function(id) get_obs(p$view, id, isos(), yrs(), state$include_modelled)[, c("iso3", "year", "value")]
      w <- dplyr::inner_join(dplyr::rename(g(input$bx), x = value), dplyr::rename(g(input$by), y = value), by = c("iso3", "year"))
      if (nzchar(input$bs %||% "")) w <- dplyr::left_join(w, dplyr::rename(g(input$bs), size = value), by = c("iso3", "year"))
      w <- w[order(w$year), ]; w$name <- iso3_to_name(w$iso3); w$region <- iso3_to_region(w$iso3)
      # complete panel so the animation frames are stable
      w <- w[w$year %in% names(which(table(w$year) >= max(2, 0.5 * length(unique(w$iso3))))), ]
      chart_bubble(w, ind_meta(p$catalogue, input$bx), ind_meta(p$catalogue, input$by),
                   if (nzchar(input$bs %||% "")) ind_meta(p$catalogue, input$bs)$name else NULL, input$logx, input$logy, isTRUE(state$dark))
    })

    output$table <- DT::renderDT({
      d <- df(); m <- meta()
      tab <- d |> dplyr::group_by(Country = name) |> dplyr::arrange(year, .by_group = TRUE) |>
        dplyr::summarise(Trend = as.character(sparkline_svg(y, col = if (any(iso3 %in% input$highlight)) BRAND$coral else BRAND$sea)),
                         First = dplyr::first(y), Latest = dplyr::last(y), `Latest year` = max(year),
                         `Change %` = pct_change(dplyr::first(y), dplyr::last(y)),
                         `Sen slope/yr` = mann_kendall(year, y)$slope,
                         Status = series_summary(dplyr::tibble(year = year, value = y, data_type = data_type), m)$status,
                         Data = paste(unique(DATA_TYPE_LABELS[data_type]), collapse = ", "), .groups = "drop") |>
        dplyr::arrange(if (isTRUE(m$dir < 0)) Latest else dplyr::desc(Latest))
      DT::datatable(tab, escape = FALSE, rownames = FALSE, extensions = "Buttons",
                    options = list(pageLength = 10, dom = "Bfrtip", buttons = c("csv", "excel"), scrollX = TRUE)) |>
        DT::formatSignif(c("First", "Latest", "Sen slope/yr"), 4) |> DT::formatRound("Change %", 1) |>
        DT::formatStyle("Status", color = DT::styleEqual(names(STATUS_COLS), unname(STATUS_COLS)), fontWeight = "bold")
    })
  })
}
