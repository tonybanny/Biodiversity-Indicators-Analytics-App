# =============================================================================
# 35_mod_policy.R — policy database, timeline, and impact analysis (ITS, DiD)
# v18: invented events, no search or date filtering, "Show impacts" checkbox
# not wired, no way to add events, and no statistical link to indicators.
# =============================================================================

mod_policy_ui <- function(id) {
  ns <- NS(id)
  navset_card_tab(id = ns("tabs"), full_screen = TRUE,
    nav_panel("Policy database", icon = icon("landmark"),
      layout_columns(col_widths = c(3, 3, 3, 3), class = "control-row",
        pick(ns("countries"), "Countries", NULL, multiple = TRUE),
        textInput(ns("q"), "Keyword search", placeholder = "e.g. forest, marine, 30%…"),
        sliderInput(ns("yr"), "Years", 1995, 2025, c(2000, CONFIG$year_max), 1, sep = ""),
        div(checkboxInput(ns("global"), "Include global & regional agreements", TRUE),
            pick(ns("overlay"), "Overlay indicator (optional)", NULL))),
      checkboxGroupInput(ns("types"), NULL, POLICY_TYPES, POLICY_TYPES, inline = TRUE),
      spin(plotlyOutput(ns("timeline"), height = "460px")),
      DT::DTOutput(ns("table")),
      accordion(open = FALSE, class = "mt-3",
        accordion_panel("Add a policy or intervention", icon = icon("plus"),
          layout_columns(col_widths = c(3, 2, 4, 3),
            pick(ns("new_country"), "Country", NULL), numericInput(ns("new_year"), "Year", 2020, 1900, 2100),
            textInput(ns("new_title"), "Title"), selectInput(ns("new_type"), "Type", POLICY_TYPES)),
          layout_columns(col_widths = c(8, 4), textAreaInput(ns("new_desc"), "Description", rows = 2), textInput(ns("new_url"), "Source URL")),
          actionButton(ns("add"), "Save policy", icon = icon("floppy-disk"), class = "btn-primary btn-sm")),
        accordion_panel("Bulk upload policies (CSV / Excel)", icon = icon("upload"),
          p(class = "small", "Columns: country, year, title, type, description, url. Country can be a name or ISO code. In a workbook, a sheet named 'Policies' is used (as in the Liberia case-study template)."),
          fileInput(ns("pol_file"), NULL, accept = c(".csv", ".xlsx", ".xls")))
      )),
    nav_panel("Interrupted time series", icon = icon("chart-gantt"),
      layout_columns(col_widths = c(3, 3, 4, 2), class = "control-row",
        pick(ns("its_country"), "Country", NULL), pick(ns("its_ind"), "Indicator", NULL),
        selectInput(ns("its_policy"), "Policy event", NULL), numericInput(ns("its_year"), "…or custom year", NA, 1990, 2100)),
      spin(plotlyOutput(ns("its_plot"), height = "460px")),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Segmented regression"), card_body(DT::DTOutput(ns("its_tab")))),
        card(card_header("Interpretation"), card_body(uiOutput(ns("its_txt")))))),
    nav_panel("Difference-in-differences", icon = icon("code-compare"),
      layout_columns(col_widths = c(3, 3, 4, 2), class = "control-row",
        pick(ns("did_country"), "Treated country", NULL), pick(ns("did_ind"), "Indicator", NULL),
        pick(ns("did_controls"), "Comparison countries", NULL, multiple = TRUE), numericInput(ns("did_year"), "Policy year", 2012, 1990, 2100)),
      spin(plotlyOutput(ns("did_plot"), height = "440px")),
      uiOutput(ns("did_txt")))
  )
}

mod_policy_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    pol_version <- reactiveVal(0)
    db <- reactive({ pol_version(); state$data_version; policy_db(P()$con) })

    observe({
      p <- P(); cc <- country_choices(p$iso3s, FALSE)
      ch <- indicator_choices(p$catalogue, "theme", intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)))
      updateSelectizeInput(session, "countries", choices = cc, selected = isolate(state$iso3))
      for (i in c("new_country", "its_country", "did_country")) updateSelectizeInput(session, i, choices = cc, selected = isolate(state$iso3))
      updateSelectizeInput(session, "overlay", choices = c("None" = "", ch), selected = isolate(state$indicator))
      for (i in c("its_ind", "did_ind")) updateSelectizeInput(session, i, choices = ch, selected = isolate(state$indicator))
      reg <- iso3_to_region(isolate(state$iso3))
      updateSelectizeInput(session, "did_controls", choices = cc, selected = utils::head(setdiff(p$iso3s[iso3_to_region(p$iso3s) == reg], c(isolate(state$iso3), "WLD")), 5))
    }) |> bindEvent(state$data_version)

    filt <- reactive({
      d <- policies_for(db(), if (length(input$countries)) input$countries else NULL, input$yr, input$types, input$q, include_global = input$global)
      if (!isTRUE(input$global)) d <- d[d$scope == "National", ]
      d
    })

    output$timeline <- renderPlotly({
      d <- filt()
      s <- NULL; m <- NULL
      if (nzchar(input$overlay %||% "") && length(input$countries)) {
        m <- ind_meta(P()$catalogue, input$overlay)
        s <- get_obs(P()$view, input$overlay, input$countries[1], input$yr, state$include_modelled)
        if (nrow(s)) m$name <- paste(m$name, "—", iso3_to_name(input$countries[1]))
      }
      chart_timeline(d, s, m, isTRUE(state$dark))
    })
    output$table <- DT::renderDT({
      d <- filt()
      tab <- d |> dplyr::transmute(Year = year, Title = title, Type = type, Scope = scope,
                                   Countries = vapply(strsplit(applies, ","), function(a) paste(iso3_to_name(trimws(a)), collapse = ", "), ""),
                                   Description = description, Source = source)
      dt_table(tab, 8)
    })

    observeEvent(input$add, {
      req(nzchar(input$new_title), input$new_country)
      DBI::dbExecute(P()$con, "INSERT INTO policies_custom (iso3, year, title, type, scope, description, url, added) VALUES (?,?,?,?,?,?,?,?)",
                     params = list(input$new_country, as.integer(input$new_year), input$new_title, input$new_type, "National",
                                   input$new_desc, input$new_url, format(Sys.time())))
      pol_version(pol_version() + 1)
      showNotification("Policy saved to the shared database.", type = "message")
      updateTextInput(session, "new_title", value = ""); updateTextAreaInput(session, "new_desc", value = "")
    })
    observeEvent(input$pol_file, {
      f <- input$pol_file
      sh <- if (grepl("\\.xlsx?$", tolower(f$name))) {
        x <- tryCatch(readxl::excel_sheets(f$datapath), error = function(e) character())
        if (any(tolower(x) == "policies")) x[tolower(x) == "policies"][1] else NULL
      } else NULL
      d <- tryCatch(read_table_any(f$datapath, f$name, sheet = sh), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
      req(d); names(d) <- tolower(names(d))
      need <- c("country", "year", "title")
      if (!all(need %in% names(d))) { showNotification(paste("Missing columns:", paste(setdiff(need, names(d)), collapse = ", ")), type = "error"); return() }
      d$iso3 <- match_country(d$country)
      ok <- !is.na(d$iso3) & !is.na(d$year)
      for (i in which(ok)) DBI::dbExecute(P()$con, "INSERT INTO policies_custom (iso3, year, title, type, scope, description, url, added) VALUES (?,?,?,?,?,?,?,?)",
                                          params = list(d$iso3[i], as.integer(d$year[i]), d$title[i], d$type[i] %||% "Legislation", "National",
                                                        d$description[i] %||% "", d$url[i] %||% "", format(Sys.time())))
      pol_version(pol_version() + 1)
      showNotification(sprintf("%d policies imported, %d rows skipped (unmatched country or missing year).", sum(ok), sum(!ok)), type = if (any(!ok)) "warning" else "message")
    })

    # ---- ITS --------------------------------------------------------------------------
    observe({
      req(input$its_country)
      d <- policies_for(db(), input$its_country, c(CONFIG$year_min + 3, CONFIG$year_max - 1))
      ch <- if (nrow(d)) stats::setNames(paste0(d$year, "|", d$title), paste0(d$year, " — ", d$title)) else c("No events in range" = "")
      nat <- d$scope != "Global"
      updateSelectInput(session, "its_policy", choices = ch, selected = if (any(nat)) ch[which(nat)[1]] else ch[1])
    })
    its_year <- reactive({
      if (is.finite(input$its_year %||% NA)) return(as.integer(input$its_year))
      req(nzchar(input$its_policy %||% "")); as.integer(sub("\\|.*$", "", input$its_policy))
    })
    its <- reactive({
      req(input$its_ind, input$its_country)
      d <- get_obs(P()$view, input$its_ind, input$its_country, year_seq(), state$include_modelled)
      req(nrow(d) > 0); interrupted_ts(d$year, d$value, its_year())
    })
    output$its_plot <- renderPlotly({
      title <- if (is.finite(input$its_year %||% NA)) "Custom intervention" else sub("^\\d+\\|", "", input$its_policy %||% "")
      chart_its(its(), ind_meta(P()$catalogue, input$its_ind), isTRUE(state$dark), paste(iso3_to_name(input$its_country), "·", title))
    })
    output$its_tab <- DT::renderDT({
      r <- its(); req(is.null(r$error))
      DT::datatable(r$coefs, rownames = FALSE, options = list(dom = "t")) |> DT::formatSignif(c("estimate", "std_error"), 3) |> DT::formatRound("p_value", 4)
    })
    output$its_txt <- renderUI({
      r <- its(); if (!is.null(r$error)) return(p(r$error))
      m <- ind_meta(P()$catalogue, input$its_ind); cf <- r$coefs
      d <- get_obs(P()$view, input$its_ind, input$its_country, year_seq(), state$include_modelled)
      b <- detect_breaks(d$year, d$value)
      sig <- function(i) if (cf$p_value[i] < 0.05) "statistically significant" else "not statistically significant"
      tagList(
        p(sprintf("Immediate level change at %d: %s %s (%s, p = %s).", r$t0, fmt_num(cf$estimate[3], 3), m$unit, sig(3), fmt_p(cf$p_value[3]))),
        p(sprintf("Change in annual slope: %s %s/yr (%s, p = %s); pre-policy slope %s/yr.", fmt_num(cf$estimate[4], 3), m$unit, sig(4), fmt_p(cf$p_value[4]), fmt_num(cf$estimate[2], 3))),
        p(sprintf("By %d the series is %s (%s) relative to the counterfactual.", max(r$data$year), fmt_num(r$effect_end, 3), fmt_pct(r$effect_end_pct))),
        if (length(b$years)) p(icon("code-branch"), sprintf(" Independent break detection (no policy information used) finds regime changes in %s%s.",
                                                             paste(b$years, collapse = ", "),
                                                             if (any(abs(b$years - r$t0) <= 2)) " — consistent with the policy date" else " — not aligned with the policy date")),
        if ("modelled" %in% d$data_type) div(class = "alert alert-warning small py-1", "This series is modelled; results illustrate the method only."),
        p(class = "small text-muted", "Caveats: other events may coincide with the policy; effects may be anticipated or lagged; short series give low power. Use the DiD tab to add a comparison group."))
    })

    # ---- DiD --------------------------------------------------------------------------
    did <- reactive({
      req(input$did_country, input$did_ind, length(input$did_controls) > 0)
      isos <- unique(c(input$did_country, input$did_controls))
      d <- get_obs(P()$view, input$did_ind, isos, year_seq(), state$include_modelled)
      req(nrow(d) > 0); did_estimate(d, input$did_country, input$did_year)
    })
    output$did_plot <- renderPlotly(chart_did(did(), input$did_year, isTRUE(state$dark)))
    output$did_txt <- renderUI({
      r <- did(); if (!is.null(r$error)) return(div(class = "alert alert-info", r$error))
      layout_columns(col_widths = c(4, 4, 4),
        kpi("Average treatment effect", sprintf("%+.2f SD", r$att), sprintf("95%% CI %.2f to %.2f · p = %s", r$ci[1], r$ci[2], fmt_p(r$p)), "bullseye", if (r$p < 0.05) "success" else "secondary"),
        kpi("Pre-trend test", fmt_p(r$pretrend_p), if (is.na(r$pretrend_p)) "not computed" else if (r$pretrend_p < 0.1) "Parallel trends doubtful — interpret with caution" else "No evidence against parallel pre-trends", "scale-balanced",
            if (!is.na(r$pretrend_p) && r$pretrend_p < 0.1) "warning" else "info"),
        kpi("Observations", r$n, if (r$clustered) "Country-clustered standard errors" else "OLS standard errors", "table", "light"))
    })
  })
}
