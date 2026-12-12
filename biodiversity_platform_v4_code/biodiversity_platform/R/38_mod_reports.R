# =============================================================================
# 38_mod_reports.R — Report Studio
# =============================================================================

mod_reports_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(width = 360, title = "Report builder",
      selectInput(ns("type"), "Report type", REPORT_TYPES),
      pick(ns("countries"), "Countries", NULL, multiple = TRUE),
      pick(ns("ids"), "Indicators", NULL, multiple = TRUE),
      div(class = "d-flex flex-wrap gap-1 mb-2",
        span(class = "small text-muted me-1", "Quick add:"),
        {
          qa <- c(gbf = "Headline GBF", forest = "Forests", marine = "Marine", pressure = "Pressures", obs = "Observed only")
          lapply(names(qa), function(k) actionLink(ns(paste0("qa_", k)), qa[[k]], class = "badge text-bg-light"))
        }),
      year_slider(ns("years")),
      checkboxGroupInput(ns("sections"), "Sections", REPORT_SECTIONS, unname(REPORT_SECTIONS)),
      selectInput(ns("trend"), "Trend smoother", c("LOESS (auto span)" = "loess", "GAM (auto k)" = "gam", "Linear" = "linear", "Sen (robust)" = "sen")),
      sliderInput(ns("horizon"), "Projection horizon (years)", 5, 20, 10, 1),
      if (isTRUE(CONFIG$generate_modelled)) checkboxInput(ns("modelled"), "Include modelled series (flagged)", TRUE),
      accordion(open = FALSE,
        accordion_panel("Branding", icon = icon("palette"),
          textInput(ns("title"), "Title", ""), textInput(ns("subtitle"), "Subtitle", ""),
          textInput(ns("author"), "Author(s)", ""), textInput(ns("org"), "Organisation", ""),
          fileInput(ns("logo"), "Logo (PNG/JPG)", accept = c(".png", ".jpg", ".jpeg")))),
      selectInput(ns("format"), "Format", report_formats()),
      actionButton(ns("build"), "Generate report", icon = icon("gears"), class = "btn-primary w-100"),
      uiOutput(ns("dl_ui"))
    ),
    layout_columns(col_widths = c(8, 4),
      card(full_screen = TRUE, card_header(icon("eye"), " Preview"), card_body(padding = 0, uiOutput(ns("preview")))),
      div(
        card(card_header(icon("pen-nib"), " Narrative"), card_body(
          radioButtons(ns("nar_src"), NULL, c("Automatic (statistical narrative)" = "auto", "AI assistant" = "ai", "Write my own" = "own")),
          conditionalPanel(sprintf("input['%s'] != 'auto'", ns("nar_src")),
            textAreaInput(ns("narrative"), NULL, rows = 10, placeholder = "Executive narrative (Markdown supported)…"),
            conditionalPanel(sprintf("input['%s'] == 'ai'", ns("nar_src")), actionButton(ns("draft"), "Draft with AI", icon = icon("wand-magic-sparkles"), class = "btn-sm"))),
          uiOutput(ns("notes_hint")))),
        card(card_header(icon("box-archive"), " Quick exports"), card_body(
          downloadButton(ns("figs"), "Figure pack (300-dpi PNG, .zip)", class = "w-100 mb-2 btn-sm"),
          downloadButton(ns("dpkg"), "Data package (CSV + metadata + citations)", class = "w-100 mb-2 btn-sm"),
          downloadButton(ns("bib"), "Citations (BibTeX)", class = "w-100 mb-2 btn-sm"),
          downloadButton(ns("ris"), "Citations (RIS / EndNote / Zotero)", class = "w-100 btn-sm"))),
        card(card_header(icon("quote-left"), " Cite the platform"), card_body(p(class = "small", platform_citation()))))
    )
  )
}

mod_reports_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    out <- reactiveVal(NULL)
    observe({
      p <- P()
      updateSelectizeInput(session, "countries", choices = country_choices(p$iso3s), selected = isolate(state$iso3))
      ch <- indicator_choices(p$catalogue, "theme", names(p$view$by_ind))
      updateSelectizeInput(session, "ids", choices = ch, selected = intersect(c(isolate(state$indicator), "forest_pct", "pa_total", "rli", "thr_mam", "fert", "pm25", "renew_cons"), names(p$view$by_ind)))
    }) |> bindEvent(state$data_version)

    quick <- list(gbf = c("rli", "pa_total", "mpa", "forest_pct", "kba_terr", "restoration", "fert", "ias", "cons_spend"),
                  forest = c("forest_pct", "forest_km2", "oldgrowth", "defor", "forest_carbon", "flii", "forest_depl"),
                  marine = c("mpa", "coral", "mangrove", "seagrass", "fish_stocks", "fish_capture", "aquaculture"),
                  pressure = c("agri_land", "fert", "pm25", "co2_pc", "water_stress", "human_fp", "pesticide"))
    for (k in names(quick)) local({ kk <- k; observeEvent(input[[paste0("qa_", kk)]], updateSelectizeInput(session, "ids", selected = unique(c(input$ids, intersect(quick[[kk]], names(P()$view$by_ind)))))) })
    observeEvent(input$qa_obs, {
      p <- P(); obs <- names(Filter(function(d) any(d$data_type %in% c("observed", "user")), p$view$by_ind))
      if (!length(obs)) showNotification("No observed series yet — refresh live data in the Data Hub.", type = "warning")
      updateSelectizeInput(session, "ids", selected = intersect(input$ids, obs))
    })

    output$notes_hint <- renderUI({
      n <- length(state$ai_notes)
      if (n) p(class = "small text-success mt-2", icon("check"), sprintf(" %d AI answer(s) saved from the assistant will be appended.", n))
    })

    observeEvent(input$draft, {
      req(length(input$countries) > 0, length(input$ids) > 0)
      ctxs <- lapply(utils::head(input$ids, 6), function(i) build_ai_context(P()$view, P()$catalogue, input$countries[1], i, input$years, isTRUE(input$modelled)))
      q <- sprintf("Draft a 250-word executive summary for a biodiversity assessment of %s (%d-%d) for policymakers. Prioritise the most important changes, flag modelled data, and end with two evidence-based priorities.",
                   paste(iso3_to_name(input$countries), collapse = ", "), input$years[1], input$years[2])
      withProgress(message = "Drafting narrative…", {
        r <- ai_chat(list(list(role = "user", content = q)), list(indicators = ctxs))
      })
      txt <- if (isTRUE(r$ok)) r$text else paste(vapply(ctxs, narrate_series, ""), collapse = "\n\n")
      if (!isTRUE(r$ok)) showNotification("AI service not configured — inserted the statistical narrative instead.", type = "warning")
      updateTextAreaInput(session, "narrative", value = txt)
    })

    observeEvent(input$build, {
      req(length(input$countries) > 0, length(input$ids) > 0)
      if (length(input$ids) * length(input$countries) > 120) { showNotification("Please select fewer indicator × country combinations (max 120).", type = "error"); return() }
      nar <- if (input$nar_src == "auto") NULL else input$narrative
      if (length(state$ai_notes)) nar <- paste(c(nar %||% "", "### Notes from the AI assistant", state$ai_notes), collapse = "\n\n")
      logo <- if (!is.null(input$logo)) { f <- file.path(CONFIG$report_dir, paste0("logo_", basename(input$logo$name))); file.copy(input$logo$datapath, f, overwrite = TRUE); f } else NULL
      res <- withProgress(message = "Building report", value = 0, tryCatch({
        pl <- build_report_payload(P(), input$countries, input$ids, input$years, input$sections, isTRUE(input$modelled), input$trend, input$horizon,
                                   nar, list(title = if (nzchar(input$title)) input$title else NULL, subtitle = if (nzchar(input$subtitle)) input$subtitle else NULL,
                                             author = input$author, org = input$org, logo = logo), input$type,
                                   progress = function(v, m) setProgress(v * 0.6, detail = m))
        setProgress(0.7, detail = paste("Rendering", toupper(input$format)))
        f <- render_report(pl, input$format)
        list(file = f, payload = pl)
      }, error = function(e) list(error = conditionMessage(e))))
      if (!is.null(res$error)) { showNotification(paste("Report failed:", res$error), type = "error", duration = 15); return() }
      out(res)
      store_log_history(P()$con, session$token, "reports", "generate", list(type = input$type, format = input$format, countries = input$countries, indicators = input$ids))
      showNotification("Report ready — download it from the sidebar.", type = "message")
    })

    output$dl_ui <- renderUI({
      r <- out(); req(r)
      downloadButton(ns("download"), paste("Download", toupper(tools::file_ext(r$file))), class = "btn-success w-100 mt-2")
    })
    output$download <- downloadHandler(function() { r <- out(); paste0(slugify(r$payload$title), "_", Sys.Date(), ".", tools::file_ext(r$file)) },
                                       function(file) file.copy(out()$file, file))
    output$preview <- renderUI({
      r <- out()
      if (is.null(r)) return(div(class = "report-placeholder", icon("file-lines", class = "fa-3x"), h4("Your report will appear here"),
                                 p("Choose countries, indicators and sections, then click ", strong("Generate report"), ". HTML reports preview inline; Word and PDF are downloadable.")))
      if (tools::file_ext(r$file) == "html") {
        rel <- sub(paste0("^", normalizePath(CONFIG$report_dir, winslash = "/"), "/?"), "", normalizePath(r$file, winslash = "/"))
        tags$iframe(src = paste0("reports_out/", rel), style = "width:100%;height:78vh;border:0", title = "Report preview")
      } else div(class = "report-placeholder", icon("circle-check", class = "fa-3x text-success"), h4(paste(toupper(tools::file_ext(r$file)), "report ready")),
                 p(sprintf("%d indicator series · %s", nrow(r$payload$scorecard), paste(r$payload$countries, collapse = ", "))))
    })

    payload_quick <- function() build_report_payload(P(), input$countries, input$ids, input$years, c("scorecard", "trends", "maps", "forecast", "targets", "policy"),
                                                     isTRUE(input$modelled), input$trend, input$horizon)
    output$figs <- downloadHandler(function() paste0("figures_", Sys.Date(), ".zip"), function(file) withProgress(message = "Rendering figures", export_figure_pack(payload_quick(), file)))
    output$dpkg <- downloadHandler(function() paste0("data_package_", Sys.Date(), ".zip"), function(file)
      export_data_package(get_obs(P()$view, input$ids, input$countries, input$years, isTRUE(input$modelled)), P()$catalogue, file))
    cites <- reactive(cite_sources(P()$catalogue[P()$catalogue$id %in% input$ids, ]))
    output$bib <- downloadHandler("citations.bib", function(file) writeLines(c(cites()$bibtex, sprintf("@misc{biodiv_platform,\n  title = {%s},\n  year = {%s},\n  note = {Version %s}\n}", APP_NAME, format(Sys.Date(), "%Y"), APP_VERSION)), file))
    output$ris <- downloadHandler("citations.ris", function(file) writeLines(cites()$ris, file))
  })
}
