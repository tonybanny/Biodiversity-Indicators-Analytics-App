# =============================================================================
# 36_mod_scenarios.R — what-if scenarios, target tracking, economic valuation
# v18's scenario sketch multiplied a single baseline row by arbitrary
# exponentials, put ±10% bands around them and had no target tracking or
# valuation. Here scenarios start from the fitted trend (bounded transform),
# can be derived from estimated panel elasticities, and targets are assessed
# with required vs observed rates.
# =============================================================================

mod_scenarios_ui <- function(id) {
  ns <- NS(id)
  navset_card_tab(id = ns("tabs"), full_screen = TRUE,
    nav_panel("Scenario builder", icon = icon("route"),
      layout_columns(col_widths = c(3, 3, 3, 3), class = "control-row",
        pick(ns("sc_country"), "Country", NULL), pick(ns("sc_ind"), "Indicator", NULL),
        sliderInput(ns("sc_h"), "Horizon (years)", 5, 30, 12, 1),
        radioButtons(ns("sc_mode"), "Scenario logic", c("Direct (% change per year)" = "direct", "Via a pressure (elasticity)" = "elastic"))),
      conditionalPanel(sprintf("input['%s'] == 'elastic'", ns("sc_mode")),
        layout_columns(col_widths = c(4, 8), pick(ns("sc_driver"), "Pressure / driver indicator", NULL), uiOutput(ns("elastic_txt")))),
      div(class = "scenario-grid",
        lapply(1:3, function(i) div(class = "scenario-box",
          textInput(ns(paste0("s", i, "_name")), NULL, c("Moderate action", "Ambitious action", "Further degradation")[i]),
          sliderInput(ns(paste0("s", i, "_d")), "Effect, % per year", -10, 10, c(1, 3, -2)[i], 0.25),
          layout_columns(col_widths = c(6, 6),
            numericInput(ns(paste0("s", i, "_start")), "Start", CONFIG$year_max + 1, CONFIG$year_min, 2060),
            numericInput(ns(paste0("s", i, "_ramp")), "Ramp-up (yrs)", c(3, 5, 2)[i], 1, 20)),
          checkboxInput(ns(paste0("s", i, "_on")), "Include", TRUE)))),
      spin(plotlyOutput(ns("sc_plot"), height = "500px")),
      DT::DTOutput(ns("sc_tab"))),
    nav_panel("Target tracker", icon = icon("bullseye"),
      layout_columns(col_widths = c(4, 4, 4), class = "control-row",
        selectInput(ns("tg_preset"), "Target", c(stats::setNames(TARGET_LIBRARY$id, TARGET_LIBRARY$label), "Custom target…" = "custom")),
        pick(ns("tg_countries"), "Countries", NULL, multiple = TRUE),
        uiOutput(ns("tg_custom"))),
      layout_columns(col_widths = c(6, 6),
        spin(plotlyOutput(ns("tg_bullets"), height = "480px")),
        div(selectInput(ns("tg_focus"), "Trajectory for", NULL), spin(plotlyOutput(ns("tg_path"), height = "420px")))),
      DT::DTOutput(ns("tg_tab"))),
    nav_panel("Ecosystem-service value", icon = icon("coins"),
      layout_columns(col_widths = c(3, 9),
        div(pick(ns("es_country"), "Country", NULL),
            p(class = "small text-muted", "Benefit transfer: land/sea-cover areas from the platform × global mean unit values (Costanza et al. 2014; 2007 Int$/ha/yr). Edit unit values in the table to reflect national studies."),
            DT::DTOutput(ns("es_units"))),
        div(uiOutput(ns("es_kpis")), spin(plotlyOutput(ns("es_plot"), height = "460px")),
            p(class = "small text-muted", "Order-of-magnitude estimate for awareness and scenario comparison — not for national accounting. Values are not additive with GDP."))))
  )
}

mod_scenarios_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    observe({
      p <- P(); cc <- country_choices(p$iso3s, FALSE)
      ch <- indicator_choices(p$catalogue, "theme", intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)))
      for (i in c("sc_country", "es_country")) updateSelectizeInput(session, i, choices = cc, selected = isolate(state$iso3))
      updateSelectizeInput(session, "sc_ind", choices = ch, selected = isolate(state$indicator))
      press <- indicator_choices(p$catalogue, "dpsir", intersect(p$catalogue$id[p$catalogue$dpsir %in% c("Pressure", "Driver") & p$catalogue$scale == "national"], names(p$view$by_ind)))
      updateSelectizeInput(session, "sc_driver", choices = press, selected = "agri_land")
      updateSelectizeInput(session, "tg_countries", choices = cc, selected = unique(c(isolate(state$iso3), "COL", "IDN", "AUS", "KEN", "DEU")))
    }) |> bindEvent(state$data_version)

    # ---- Scenarios ----------------------------------------------------------------------
    meta <- reactive({ req(input$sc_ind); ind_meta(P()$catalogue, input$sc_ind) })
    series <- reactive({ req(input$sc_country); get_obs(P()$view, input$sc_ind, input$sc_country, year_seq(), state$include_modelled) })
    elastic <- reactive({
      req(input$sc_mode == "elastic", input$sc_driver)
      p <- P(); isos <- setdiff(p$iso3s, "WLD")
      panel_elasticity(get_obs(p$view, input$sc_ind, isos, year_seq(), state$include_modelled),
                       get_obs(p$view, input$sc_driver, isos, year_seq(), state$include_modelled))
    })
    output$elastic_txt <- renderUI({
      e <- elastic()
      if (is.null(e)) return(div(class = "alert alert-warning small", "Not enough overlapping panel data to estimate an elasticity for this pair."))
      div(class = "alert alert-info small mb-0",
          sprintf("Estimated elasticity of %s to %s: %.3f (SE %.3f, p = %s; %d country-years, %d countries; first-differences with country fixed effects). ",
                  meta()$name, ind_meta(P()$catalogue, input$sc_driver)$name, e$elasticity, e$se, fmt_p(e$p), e$n, e$countries),
          strong("Scenario sliders now set the % change per year in the pressure;"), " the indicator responds by elasticity × change. Correlational evidence — illustrative.")
    })
    scen <- reactive({
      d <- series(); m <- meta(); req(nrow(d) >= 5)
      mult <- if (input$sc_mode == "elastic") { e <- elastic(); if (is.null(e)) 1 else e$elasticity } else 1
      sc <- lapply(1:3, function(i) if (isTRUE(input[[paste0("s", i, "_on")]]))
        list(name = input[[paste0("s", i, "_name")]], delta = input[[paste0("s", i, "_d")]] * mult,
             start = input[[paste0("s", i, "_start")]], ramp = input[[paste0("s", i, "_ramp")]]))
      scenario_project(d$year, d$value, input$sc_h, Filter(Negate(is.null), sc), m$min_b, m$max_b)
    })
    output$sc_plot <- renderPlotly(chart_scenarios(scen(), meta(), isTRUE(state$dark), iso3_to_name(input$sc_country)))
    output$sc_tab <- DT::renderDT({
      s <- scen(); req(!is.null(s))
      last <- s$projection |> dplyr::group_by(Scenario = scenario) |> dplyr::filter(year == max(year)) |>
        dplyr::transmute(Year = year, Value = value, `Lower (90%)` = lo, `Upper (90%)` = hi) |> dplyr::ungroup()
      base <- last$Value[1]
      last$`vs baseline` <- fmt_pct((last$Value - base) / abs(base) * 100)
      DT::datatable(last, rownames = FALSE, options = list(dom = "t")) |> DT::formatSignif(c("Value", "Lower (90%)", "Upper (90%)"), 4)
    })

    # ---- Targets ----------------------------------------------------------------------------
    output$tg_custom <- renderUI({
      if (input$tg_preset != "custom") {
        r <- TARGET_LIBRARY[TARGET_LIBRARY$id == input$tg_preset, ]
        return(div(class = "small text-muted mt-4", icon("circle-info"), sprintf(" %s target: %s %s by %d (baseline %d). Source framework: %s.",
               if (r$type == "absolute") "Absolute" else "Relative", if (r$type == "absolute") fmt_num(r$value) else fmt_pct(r$value),
               if (r$type == "absolute") ind_meta(P()$catalogue, r$indicator_id)$unit else "change", r$year, r$baseline_year, r$framework)))
      }
      p <- P(); ch <- indicator_choices(p$catalogue, "theme", intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)))
      layout_columns(col_widths = c(6, 6),
        pick(session$ns("tg_ind"), "Indicator", ch, selected = isolate(state$indicator)),
        div(radioButtons(session$ns("tg_type"), NULL, c("Absolute value" = "absolute", "% change vs baseline" = "relative"), inline = TRUE),
            layout_columns(col_widths = c(4, 4, 4), numericInput(session$ns("tg_value"), "Target", 30), numericInput(session$ns("tg_year"), "By", 2030),
                           numericInput(session$ns("tg_base"), "Baseline", 2015))))
    })
    target_row <- reactive({
      if (input$tg_preset != "custom") return(TARGET_LIBRARY[TARGET_LIBRARY$id == input$tg_preset, ])
      req(input$tg_ind, input$tg_value)
      tibble::tibble(id = "custom", label = sprintf("Custom: %s", ind_meta(P()$catalogue, input$tg_ind)$name), indicator_id = input$tg_ind,
                     type = input$tg_type, value = input$tg_value, year = input$tg_year, baseline_year = input$tg_base, framework = "User-defined")
    })
    assess <- reactive({
      r <- target_row(); req(nrow(r) > 0, length(input$tg_countries) > 0)
      p <- P()
      lapply(input$tg_countries, function(iso) {
        d <- get_obs(p$view, r$indicator_id, iso, year_seq(), state$include_modelled)
        if (nrow(d) < 3) return(NULL)
        tv <- resolve_target_value(r, d$year, d$value)
        a <- target_assess(d$year, d$value, tv, r$year, r$baseline_year, target_direction(r, ind_meta(p$catalogue, r$indicator_id)$dir))
        if (is.null(a$target)) return(NULL)
        c(a, list(iso3 = iso, country = iso3_to_name(iso), d = d, modelled = all(d$data_type == "modelled")))
      }) |> Filter(f = Negate(is.null))
    })
    observe({ a <- assess(); updateSelectInput(session, "tg_focus", choices = stats::setNames(vapply(a, `[[`, "", "iso3"), vapply(a, `[[`, "", "country"))) })
    output$tg_bullets <- renderPlotly({
      a <- assess(); req(length(a) > 0)
      tab <- tibble::tibble(label = vapply(a, function(x) paste0(x$country, if (x$modelled) " (modelled)" else ""), ""),
                            status = vapply(a, `[[`, "", "status"), progress = vapply(a, `[[`, 0, "progress"))
      chart_target_bullets(tab, isTRUE(state$dark))
    })
    output$tg_path <- renderPlotly({
      a <- assess(); req(length(a) > 0, input$tg_focus)
      x <- Filter(function(z) z$iso3 == input$tg_focus, a); req(length(x) > 0); x <- x[[1]]
      chart_target_path(x$d$year, x$d$value, x, ind_meta(P()$catalogue, target_row()$indicator_id), isTRUE(state$dark), x$country)
    })
    output$tg_tab <- DT::renderDT({
      a <- assess(); req(length(a) > 0)
      tab <- dplyr::bind_rows(lapply(a, function(x) tibble::tibble(Country = x$country, Status = x$status, `Progress %` = round(x$progress),
        Baseline = paste0(fmt_num(x$baseline, 3), " (", x$baseline_year, ")"), Latest = paste0(fmt_num(x$latest, 3), " (", x$latest_year, ")"),
        Target = fmt_num(x$target, 3), `Required /yr` = x$required_rate, `Observed /yr` = x$observed_rate,
        `Projected at target year` = x$projected, `Year reached (proj.)` = ifelse(is.na(x$eta), "—", as.character(round(x$eta))),
        Data = if (x$modelled) "Modelled" else "Observed/user")))
      DT::datatable(tab, rownames = FALSE, extensions = "Buttons", options = list(dom = "Bt", buttons = c("csv", "excel"), pageLength = 50)) |>
        DT::formatSignif(c("Required /yr", "Observed /yr", "Projected at target year"), 3) |>
        DT::formatStyle("Status", backgroundColor = DT::styleEqual(names(TARGET_STATUS_COLS), unname(TARGET_STATUS_COLS)), color = "white", fontWeight = "bold")
    })

    # ---- Valuation ----------------------------------------------------------------------------
    units <- reactiveVal(ES_UNIT_VALUES)
    output$es_units <- DT::renderDT(DT::datatable(units()[, c("biome", "unit_value")], rownames = FALSE, editable = list(target = "cell", disable = list(columns = 0)),
                                                  colnames = c("Biome", "Int$/ha/yr"), options = list(dom = "t")), server = TRUE)
    observeEvent(input$es_units_cell_edit, {
      e <- input$es_units_cell_edit; u <- units()
      v <- suppressWarnings(as.numeric(e$value)); if (is.finite(v) && v >= 0) { u$unit_value[e$row] <- v; units(u) }
    })
    val <- reactive({ req(input$es_country); es_valuation(P()$view, input$es_country, units()) })
    output$es_plot <- renderPlotly(chart_valuation(val(), isTRUE(state$dark), iso3_to_name(input$es_country)))
    output$es_kpis <- renderUI({
      v <- val(); req(!is.null(v), nrow(v) > 0)
      tot <- v |> dplyr::group_by(year) |> dplyr::summarise(t = sum(value_musd), .groups = "drop")
      last <- tot[nrow(tot), ]; first <- tot[1, ]
      pop <- get_obs(P()$view, "pop", input$es_country, last$year)
      layout_columns(col_widths = c(4, 4, 4),
        kpi(paste("Estimated annual value", last$year), paste0(fmt_num(last$t), " M Int$"), "2007 international dollars", "coins", "success"),
        kpi(sprintf("Change since %d", first$year), fmt_pct(pct_change(first$t, last$t)), "driven by area change only", "arrow-trend-down", "warning"),
        kpi("Per person", if (nrow(pop)) paste0(fmt_num(last$t * 1e6 / pop$value[1]), " Int$") else "—", "per year", "user", "info"))
    })
  })
}
