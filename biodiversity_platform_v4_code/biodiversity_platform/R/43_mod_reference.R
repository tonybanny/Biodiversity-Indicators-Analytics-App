# =============================================================================
# 43_mod_reference.R — Biodiversity Indicators Global Reference Database
#
# All six sheets of the reference workbook, made searchable and linked to the
# platform: Overview (Read Me + coverage), Master Register (112 indicators,
# indices and frameworks with 19 annotated fields), Biodiversity Data Sources
# (24 datasets, with the access the platform established), Organisations &
# Sources, Framework Crosswalk (SDG / IPBES / CICES) and Definitions.
# =============================================================================

ref_maturity_group <- function(x) {
  dplyr::case_when(grepl("^Emerging|developing|evolving", x, ignore.case = TRUE) ~ "Emerging / developing",
                   grepl("regional/national", x, ignore.case = TRUE) ~ "Established national / regional",
                   grepl("headline|GBF", x, ignore.case = TRUE) ~ "GBF headline / component",
                   grepl("framework|classification|standard", x, ignore.case = TRUE) ~ "Framework / standard",
                   grepl("^Established", x, ignore.case = TRUE) ~ "Established indicator",
                   TRUE ~ "Other / context-dependent")
}

ref_ipbes_group <- function(x) {
  dplyr::case_when(grepl("NCP", x) ~ "Nature's contributions to people",
                   grepl("GQL|wellbeing|quality of life", x, ignore.case = TRUE) ~ "Good quality of life",
                   grepl("IGID|institution|governance|indirect", x, ignore.case = TRUE) ~ "Institutions & indirect drivers",
                   grepl("DD|direct driver|pressure", x, ignore.case = TRUE) ~ "Direct drivers",
                   grepl("BEF|state|nature", x, ignore.case = TRUE) ~ "Nature (biodiversity & ecosystem functions)",
                   TRUE ~ "Cross-cutting")
}

mod_reference_ui <- function(id) {
  ns <- NS(id)
  tagList(
    section_intro("Indicator reference database",
                  "The Biodiversity Indicators Global Reference Database (v1.0, 28 Nov 2026): 112 annotated indicators, indices and frameworks, 24 data sources, custodians, framework crosswalks and definitions — linked to the platform's data.",
                  "book"),
    navset_card_tab(id = ns("tabs"),
      nav_panel("Overview", value = "overview", icon = icon("compass"),
        uiOutput(ns("kpis")),
        layout_columns(col_widths = c(6, 6),
          plot_card(spin(plotly::plotlyOutput(ns("p_status"), height = "380px")), "Register entries by IPBES component and platform data status"),
          plot_card(spin(plotly::plotlyOutput(ns("p_targets"), height = "380px")), "Register coverage of SDG goals and GBF targets")),
        layout_columns(col_widths = c(7, 5),
          card(card_header("About the database (Read Me)"), card_body(uiOutput(ns("readme")))),
          card(card_header("Downloads"), card_body(
            p(class = "small", "The original workbook and each sheet as CSV (with the platform's crosswalk columns)."),
            downloadButton(ns("dl_xlsx"), "Reference workbook (.xlsx)", class = "btn-sm btn-primary mb-2 w-100"),
            downloadButton(ns("dl_register"), "Master register + platform links (.csv)", class = "btn-sm btn-outline-primary mb-2 w-100"),
            downloadButton(ns("dl_sources"), "Data sources + access status (.csv)", class = "btn-sm btn-outline-primary w-100"))))),
      nav_panel("Master register", value = "register", icon = icon("list-check"),
        layout_columns(col_widths = c(3, 3, 3, 3), class = "control-row",
          selectInput(ns("f_ipbes"), "IPBES component", c("All")),
          selectInput(ns("f_maturity"), "Maturity", c("All")),
          selectInput(ns("f_status"), "Platform status", c("All", "Real data in platform", "In catalogue — awaiting open data", "Framework / classification (no single indicator)")),
          selectInput(ns("f_family"), "Family contains", c("All", "GBF monitoring framework", "EEA / SEBI Europe", "UK Biodiversity Indicators",
                                                           "Canada", "Stats NZ", "SANBI", "Global"))),
        p(class = "small text-muted", icon("hand-pointer"), " Click a row to open all 19 annotated fields and the linked platform indicators."),
        DT::DTOutput(ns("register"))),
      nav_panel("Biodiversity data sources", value = "sources", icon = icon("database"),
        uiOutput(ns("src_title")),
        plot_card(spin(plotly::plotlyOutput(ns("p_access"), height = "220px")), NULL, height = "220px", full = FALSE),
        DT::DTOutput(ns("sources"))),
      nav_panel("Organisations & sources", value = "orgs", icon = icon("building-columns"), DT::DTOutput(ns("orgs"))),
      nav_panel("Framework crosswalk", value = "crosswalk", icon = icon("diagram-project"),
        p(class = "small text-muted", "How SDGs, the IPBES conceptual framework and CICES sections relate to the indicators in the register. Crosswalks are indicative and need expert validation for local application."),
        DT::DTOutput(ns("crosswalk"))),
      nav_panel("Definitions", value = "defs", icon = icon("spell-check"), DT::DTOutput(ns("defs")))
    )
  )
}

mod_reference_server <- function(id, P, state, goto = NULL) {
  moduleServer(id, function(input, output, session) {
    dark <- reactive(isTRUE(state$dark))
    cov <- reactive({ state$data_version; register_coverage(P()$catalogue) })

    observe({
      r <- cov(); req(nrow(r) > 0)
      updateSelectInput(session, "f_ipbes", choices = c("All", sort(unique(ref_ipbes_group(r$ref_ipbes)))))
      updateSelectInput(session, "f_maturity", choices = c("All", sort(unique(ref_maturity_group(r$ref_maturity)))))
    })

    output$kpis <- renderUI({
      r <- cov(); req(nrow(r) > 0)
      cat <- P()$catalogue
      n_real <- sum(r$platform_status == "Real data in platform")
      n_wait <- sum(r$platform_status == "In catalogue — awaiting open data")
      ds <- REFERENCE$data_sources
      acc <- if (nrow(ds)) sum(ds$`Platform access status` %in% c("In data library", "Live API", "Substituted by equivalent open data")) else 0
      layout_columns(col_widths = c(3, 3, 3, 3), class = "mb-2",
        kpi("Register entries", nrow(r), sprintf("%d domains · %d custodians", length(unique(r$ref_domain)), length(unique(r$ref_custodian))), "book", "primary"),
        kpi("With real data in the platform", n_real, sprintf("%.0f%% of entries", 100 * n_real / nrow(r)), "database", "success"),
        kpi("In catalogue, awaiting open data", n_wait, "metadata and sources shown; upload values to populate", "hourglass-half", "warning"),
        kpi("Data sources reached", sprintf("%d / %d", acc, nrow(ds)), "in the library, via live API, or through an equivalent open dataset", "plug", "info"))
    })

    output$p_status <- plotly::renderPlotly({
      r <- cov(); req(nrow(r) > 0)
      r$ipbes <- ref_ipbes_group(r$ref_ipbes)
      g <- dplyr::count(r, ipbes, platform_status)
      cols <- c("Real data in platform" = BRAND$forest, "In catalogue — awaiting open data" = BRAND$sand,
                "Framework / classification (no single indicator)" = "#9e9e9e")
      plotly::plot_ly(g, y = ~ipbes, x = ~n, color = ~platform_status, colors = cols, type = "bar", orientation = "h",
                      hovertemplate = "%{y}<br>%{x} entries<extra>%{fullData.name}</extra>") |>
        pl_theme(dark(), xlab = "Register entries", legend = "h", hovermode = "closest") |>
        plotly::layout(barmode = "stack", yaxis = list(title = "", categoryorder = "total ascending")) |> pl_config("reference_status")
    })

    output$p_targets <- plotly::renderPlotly({
      r <- cov(); req(nrow(r) > 0)
      sdg <- unlist(lapply(regmatches(r$ref_sdg, gregexpr("\\b([0-9]{1,2})\\.[0-9a-z]+", r$ref_sdg)), function(x) unique(sub("\\..*", "", x))))
      gbf <- unlist(lapply(regmatches(r$ref_gbf, gregexpr("Targets? [0-9, and]+|\\b[0-9]{1,2}\\.[0-9]\\b", r$ref_gbf)), function(x) {
        n <- unlist(regmatches(x, gregexpr("[0-9]{1,2}", x))); unique(n[as.integer(n) <= 23])
      }))
      d <- dplyr::bind_rows(tibble::tibble(framework = "SDG goal", code = sdg), tibble::tibble(framework = "GBF target", code = gbf)) |>
        dplyr::filter(!is.na(code)) |> dplyr::count(framework, code) |> dplyr::mutate(code_n = as.integer(code))
      d <- d[order(d$framework, d$code_n), ]
      d$label <- paste(ifelse(d$framework == "SDG goal", "SDG", "T"), d$code)
      plotly::plot_ly(d, x = ~label, y = ~n, color = ~framework, colors = c("SDG goal" = BRAND$sea, "GBF target" = BRAND$leaf), type = "bar",
                      hovertemplate = "%{x}: %{y} register entries<extra></extra>") |>
        pl_theme(dark(), ylab = "Register entries", legend = "h", hovermode = "closest") |>
        plotly::layout(xaxis = list(categoryorder = "array", categoryarray = d$label, tickangle = -60, title = "")) |> pl_config("reference_targets")
    })

    output$readme <- renderUI({
      rm <- REFERENCE$readme; req(nrow(rm) > 0)
      tags$dl(class = "row small mb-0", lapply(seq_len(nrow(rm)), function(i)
        tagList(tags$dt(class = "col-sm-4", rm[[1]][i]), tags$dd(class = "col-sm-8", rm[[2]][i]))))
    })
    ref_file <- function(f) file.path(REFERENCE_DIR, f)
    output$dl_xlsx <- downloadHandler("Biodiversity_Indicators_Global_Reference_Database.xlsx", function(file) file.copy(ref_file("Biodiversity_Indicators_Global_Reference_Database.xlsx"), file))
    output$dl_register <- downloadHandler("reference_master_register.csv", function(file) readr::write_csv(cov(), file, na = ""))
    output$dl_sources <- downloadHandler("reference_data_sources.csv", function(file) file.copy(ref_file("data_sources.csv"), file))

    reg_view <- reactive({
      r <- cov(); req(nrow(r) > 0)
      r$ipbes <- ref_ipbes_group(r$ref_ipbes); r$maturity_group <- ref_maturity_group(r$ref_maturity)
      if (!identical(input$f_ipbes, "All")) r <- r[r$ipbes == input$f_ipbes, ]
      if (!identical(input$f_maturity, "All")) r <- r[r$maturity_group == input$f_maturity, ]
      if (!identical(input$f_status, "All")) r <- r[r$platform_status == input$f_status, ]
      if (!identical(input$f_family, "All")) {
        r <- if (input$f_family == "Global") r[!grepl("GBF monitoring|SEBI|UK Biodiversity|Canada|Stats NZ|SANBI", r$ref_family), ]
             else r[grepl(input$f_family, r$ref_family, fixed = TRUE) | grepl(input$f_family, r$ref_custodian, fixed = TRUE), ]
      }
      r
    })
    output$register <- DT::renderDT({
      r <- reg_view()
      DT::datatable(r |> dplyr::transmute(ID = ref_id, Indicator = ref_name, Family = ref_family, Custodian = ref_custodian,
                                          Domain = ref_domain, SDG = ref_sdg, GBF = ref_gbf, IPBES = ipbes, Maturity = ref_maturity,
                                          `Platform status` = platform_status, `Platform indicators` = linked),
                    rownames = FALSE, selection = "single", filter = "top", extensions = "Buttons",
                    options = list(pageLength = 12, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                                   columnDefs = list(list(targets = c(2, 3, 5, 6), render = DT::JS(
                                     "function(d,t){return t==='display' && d && d.length>60 ? '<span title=\"'+d.replace(/\"/g,'&quot;')+'\">'+d.substr(0,60)+'…</span>' : d;}"))))) |>
        DT::formatStyle("Platform status", backgroundColor = DT::styleEqual(
          c("Real data in platform", "In catalogue — awaiting open data", "Framework / classification (no single indicator)"),
          c(hex_alpha(BRAND$leaf, 0.18), hex_alpha(BRAND$sand, 0.35), "#f2f2f2")))
    })

    observeEvent(input$register_rows_selected, {
      i <- input$register_rows_selected; req(length(i) == 1)
      r <- reg_view()[i, ]; cat <- P()$catalogue
      ids <- strsplit(dplyr::coalesce(r$platform_ids, ""), ";")[[1]]; ids <- ids[nzchar(ids) & ids %in% cat$id]
      m <- as.list(r)
      has_data <- names(P()$view$by_ind)
      links <- if (length(ids)) tags$div(class = "d-flex flex-wrap gap-2 mt-2", lapply(ids, function(x) {
        k <- which(cat$id == x); f <- feed_label(cat[k, ])
        if (!x %in% has_data) return(tags$span(badge(f, if (f %in% c("Awaiting data", "Modelled")) "warning" else "success"), " ", cat$name[k],
                                                  tags$span(class = "small text-muted", if (f %in% c("Awaiting data", "Modelled")) " (no data yet — upload via Data Hub)" else "")))
        actionLink(session$ns(paste0("open_", x)), tagList(badge(f, if (f %in% c("Awaiting data", "Modelled")) "warning" else "success"), " ", cat$name[k]),
                   onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", session$ns("open_ind"), x))
      })) else p(class = "small text-muted", "Framework or classification — no single platform indicator.")
      showModal(modalDialog(title = sprintf("%s — %s", r$ref_id, r$ref_name), size = "xl", easyClose = TRUE,
                            reference_card(c(m, list(ref_ids = r$ref_id))), tags$hr(), strong("Platform indicators"), links,
                            footer = modalButton("Close")))
    })
    observeEvent(input$open_ind, {
      removeModal()
      state$indicator <- input$open_ind
      if (!is.null(goto)) goto("explorer")
    })

    output$src_title <- renderUI({
      f <- file.path(REFERENCE_DIR, "data_sources_title.txt")
      t <- if (file.exists(f)) readLines(f, warn = FALSE) else character()
      div(if (length(t)) h5(class = "mb-1", t[1]), if (length(t) > 1) p(class = "small text-muted", t[2]),
          p(class = "small", icon("plug"), " For every source the platform records how it was accessed: ",
            badge("In data library", "success"), " ", badge("Live API", "primary"), " ", badge("Substituted by equivalent open data", "info"), " ",
            badge("Reference only", "secondary"), "."))
    })
    output$p_access <- plotly::renderPlotly({
      ds <- REFERENCE$data_sources; req(nrow(ds) > 0)
      g <- dplyr::count(ds, status = `Platform access status`)
      cols <- c("In data library" = BRAND$forest, "Live API" = BRAND$sea, "Substituted by equivalent open data" = BRAND$leaf,
                "Reference only (no open national data)" = "#9e9e9e")
      plotly::plot_ly(g, x = ~n, y = "Sources", color = ~status, colors = cols, type = "bar", orientation = "h",
                      hovertemplate = "%{x} sources<extra>%{fullData.name}</extra>") |>
        pl_theme(dark(), legend = "h", hovermode = "closest") |>
        plotly::layout(barmode = "stack", yaxis = list(visible = FALSE), margin = list(t = 10, b = 30)) |> pl_config("data_source_access")
    })
    output$sources <- DT::renderDT({
      ds <- REFERENCE$data_sources; req(nrow(ds) > 0)
      if ("URL" %in% names(ds)) ds$URL <- ifelse(nzchar(ds$URL), sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', ds$URL, htmltools::htmlEscape(ds$URL)), "")
      DT::datatable(ds, escape = FALSE, rownames = FALSE, filter = "top", extensions = "Buttons",
                    options = list(pageLength = 8, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                                   columnDefs = list(list(targets = c(3, 4, 5, 6, 9, 10, 13), render = DT::JS(
                                     "function(d,t){return t==='display' && d && d.length>90 ? '<span title=\"'+d.replace(/\"/g,'&quot;')+'\">'+d.substr(0,90)+'…</span>' : d;}"))))) |>
        DT::formatStyle("Platform access status", fontWeight = "600", color = DT::styleEqual(
          c("In data library", "Live API", "Substituted by equivalent open data", "Reference only (no open national data)"),
          c(BRAND$forest, BRAND$sea, BRAND$leaf, "#777777")))
    })
    output$orgs <- DT::renderDT({
      o <- REFERENCE$organisations; req(nrow(o) > 0)
      u <- grep("URL", names(o), value = TRUE)[1]
      if (!is.na(u)) o[[u]] <- sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', o[[u]], htmltools::htmlEscape(o[[u]]))
      DT::datatable(o, escape = FALSE, rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE))
    })
    output$crosswalk <- DT::renderDT({
      x <- REFERENCE$crosswalk; req(nrow(x) > 0)
      DT::datatable(x, rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE, dom = "ft"))
    })
    output$defs <- DT::renderDT({
      x <- REFERENCE$definitions; req(nrow(x) > 0)
      DT::datatable(x, rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE, dom = "ft"))
    })
  })
}
