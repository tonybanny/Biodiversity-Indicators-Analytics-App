# =============================================================================
# 37_mod_data.R — Data Hub: import, validation, custom indicators & countries,
# live refresh, bulk export, history and API information.
# v18 accepted CSV/Excel only, one file at a time, checked 4 columns, could
# not register new indicators or countries, and its "Use my data" switch did
# not reach the trend plot because another observer overwrote the selection.
# =============================================================================

mod_data_ui <- function(id) {
  ns <- NS(id)
  navset_card_tab(id = ns("tabs"), full_screen = TRUE,
    nav_panel("Import", icon = icon("upload"),
      layout_columns(col_widths = c(4, 8),
        div(
          fileInput(ns("files"), "Upload one or more files", multiple = TRUE,
                    accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls", ".json", ".geojson", ".gpkg", ".kml", ".zip", ".tif", ".tiff", ".nc")),
          p(class = "small text-muted", "Tables: CSV, TSV, Excel, JSON · Vector: GeoJSON, GeoPackage, KML, zipped Shapefile · Raster: GeoTIFF, NetCDF (summarised per country). Long or wide layouts are detected automatically."),
          downloadButton(ns("template"), "Download documented template (.xlsx)", class = "btn-sm btn-outline-secondary mb-2"),
          downloadButton(ns("case_study"), "Download worked example: Liberia case study (real data)", class = "btn-sm btn-outline-success mb-3"),
          uiOutput(ns("file_picker")),
          uiOutput(ns("mapping_ui")),
          actionButton(ns("import_all"), "Auto-import all valid files", icon = icon("bolt"), class = "btn-sm btn-outline-primary mt-2")
        ),
        div(
          conditionalPanel(sprintf("!output['%s']", ns("has_files")),
            div(class = "report-placeholder", style = "min-height:40vh", icon("cloud-arrow-up", class = "fa-3x"), h4("Bring your own data"),
                p("Upload national or sub-national data for existing indicators, create new indicators and countries, or add map layers.", br(),
                  "Everything is validated (schema, ranges, units, gaps, outliers) before import, and keeps its provenance."))),
          conditionalPanel(sprintf("output['%s']", ns("has_files")),
          uiOutput(ns("notes")),
          navset_underline(
            nav_panel("Preview", DT::DTOutput(ns("preview_raw"), fill = FALSE), h6(class = "mt-3", "Standardised"), DT::DTOutput(ns("preview_std"), fill = FALSE)),
            nav_panel("Validation", uiOutput(ns("val_summary")), DT::DTOutput(ns("val_issues"), fill = FALSE)),
            nav_panel("New indicators", uiOutput(ns("newind_ui")))),
          card(class = "mt-3", card_header(icon("database"), " Save to platform"),
               card_body(layout_columns(col_widths = c(4, 5, 3),
                 textInput(ns("ds_name"), "Dataset name", placeholder = "e.g. National forest inventory 2024"),
                 textInput(ns("ds_desc"), "Description / licence", placeholder = "Source, licence, contact"),
                 div(class = "pt-4", actionButton(ns("import"), "Import dataset", icon = icon("file-import"), class = "btn-primary"))),
                 uiOutput(ns("layer_save")))))
        ))),
    nav_panel("Datasets", icon = icon("folder-open"),
      p(class = "small text-muted mt-2", "User datasets take precedence over API and modelled series for the same country-indicator (they are never spliced)."),
      DT::DTOutput(ns("datasets")),
      actionButton(ns("delete_ds"), "Delete selected dataset", icon = icon("trash"), class = "btn-sm btn-outline-danger mt-2")),
    nav_panel("Indicator catalogue", icon = icon("book"),
      layout_columns(col_widths = c(7, 5), spin(plotlyOutput(ns("sankey"), height = "520px")),
        card(card_header(icon("plus"), " Register a custom indicator"), card_body(
          textInput(ns("ci_name"), "Name"), layout_columns(col_widths = c(6, 6), selectInput(ns("ci_theme"), "Theme", THEMES), selectInput(ns("ci_dpsir"), "DPSIR", DPSIR_LEVELS)),
          layout_columns(col_widths = c(6, 6), textInput(ns("ci_unit"), "Unit"), selectInput(ns("ci_dir"), "Desirable direction", c("Higher is better" = 1, "Lower is better" = -1, "Context-dependent" = 0))),
          layout_columns(col_widths = c(6, 6), numericInput(ns("ci_min"), "Minimum valid", NA), numericInput(ns("ci_max"), "Maximum valid", NA)),
          textInput(ns("ci_source"), "Source"), textInput(ns("ci_url"), "URL"), textAreaInput(ns("ci_desc"), "Definition", rows = 2),
          selectizeInput(ns("ci_gbf"), "GBF targets", names(GBF_LABELS), multiple = TRUE),
          actionButton(ns("ci_add"), "Add indicator", class = "btn-primary btn-sm")))),
      DT::DTOutput(ns("catalogue"))),
    nav_panel("Countries", icon = icon("flag"),
      layout_columns(col_widths = c(5, 7),
        card(card_header("Add countries"), card_body(
          pick(ns("add_iso"), "Countries to add", NULL, multiple = TRUE),
          checkboxInput(ns("add_fetch"), "Retrieve live API data for them now", TRUE),
          p(class = "small text-muted", icon("database"), " Real data for 100+ indicators are loaded automatically from the built-in data library for any added country (about 250 countries and areas are covered)."),
          actionButton(ns("add_countries"), "Add", icon = icon("plus"), class = "btn-primary btn-sm"),
          hr(), pick(ns("rm_iso"), "Remove custom countries", NULL, multiple = TRUE),
          actionButton(ns("rm_countries"), "Remove", icon = icon("minus"), class = "btn-sm btn-outline-danger"))),
        card(card_header("Monitored countries"), card_body(DT::DTOutput(ns("country_tab")))))),
    nav_panel("Live data", icon = icon("cloud-arrow-down"),
      layout_columns(col_widths = c(4, 8),
        card(card_body(
          uiOutput(ns("live_status")),
          checkboxGroupInput(ns("live_src"), "Sources", c("World Bank WDI" = "wdi", "UN SDG Global Database" = "sdg", "GBIF occurrences" = "gbif"), c("wdi", "sdg", "gbif")),
          actionButton(ns("refresh"), "Refresh live data now", icon = icon("rotate"), class = "btn-primary"),
          p(class = "small text-muted mt-2", "Requests time out after ", CONFIG$http_timeout, " s each; the app keeps working offline with cached and modelled data. Schedule ",
            code("Rscript scripts/refresh_data.R"), " (e.g. weekly cron) on servers."))),
        DT::DTOutput(ns("live_log")))),
    nav_panel("Source library", icon = icon("book-atlas"),
      navset_underline(
        nav_panel("Data library",
          div(class = "mt-2", uiOutput(ns("lib_info"))),
          layout_columns(col_widths = c(4, 4, 4), class = "control-row",
            pick(ns("lib_iso"), "Browse a country's library data", NULL),
            div(class = "pt-4", downloadButton(ns("lib_country_dl"), "Download country library data (.csv)", class = "btn-sm btn-outline-primary")),
            div(class = "pt-4", downloadButton(ns("lib_manifest_dl"), "Download library manifest (.csv)", class = "btn-sm btn-outline-secondary"))),
          DT::DTOutput(ns("lib_manifest"))),
        nav_panel("Indicators awaiting data",
          p(class = "small text-muted mt-2", "Indicators for which no openly licensed, machine-readable national series could be harvested. ",
            "The platform shows no values for them (synthetic placeholders are switched off). Each row says where real data can be obtained; upload them via Import."),
          DT::DTOutput(ns("lib_modelled"))),
        nav_panel("Portal registry",
          p(class = "small text-muted mt-2", "Searchable registry of biodiversity databases and indicator portals (UK/EU and global), compiled from ",
            code("Biodiversity_Data_Portals_UKEU_Global.xlsx"), ". Each entry is linked to the platform indicators it informs and flagged when its data are already in the data library."),
          layout_columns(col_widths = c(3, 4, 5), class = "control-row",
            selectInput(ns("reg_scope"), "Scope", c("All", "UK & Europe", "Global")),
            selectInput(ns("reg_status"), "Library status", c("All", "In / related to library", "Portal only")),
            selectizeInput(ns("reg_ind"), "Informs indicator", NULL, multiple = TRUE)),
          DT::DTOutput(ns("registry"))))),
    nav_panel("Export", icon = icon("download"),
      layout_columns(col_widths = c(4, 4, 4), class = "control-row",
        pick(ns("ex_ids"), "Indicators (empty = all)", NULL, multiple = TRUE),
        pick(ns("ex_iso"), "Countries (empty = all)", NULL, multiple = TRUE),
        div(year_slider(ns("ex_years")), if (isTRUE(CONFIG$generate_modelled)) checkboxInput(ns("ex_modelled"), "Include modelled series", FALSE))),
      layout_columns(col_widths = c(3, 3, 3, 3),
        downloadButton(ns("ex_csv"), "CSV (long)", class = "w-100"), downloadButton(ns("ex_xlsx"), "Excel (data + metadata)", class = "w-100"),
        downloadButton(ns("ex_json"), "JSON", class = "w-100"), downloadButton(ns("ex_dp"), "Data package (.zip)", class = "w-100")),
      uiOutput(ns("ex_info"))),
    nav_panel("History & notes", icon = icon("clock-rotate-left"),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Analysis history"), card_body(DT::DTOutput(ns("history")))),
        card(card_header("Shared chart notes"), card_body(DT::DTOutput(ns("notes_tab"))))),
      p(class = "small text-muted", "Use the bookmark button in the top bar to save and share the exact state of your analysis as a link.")),
    nav_panel("API", icon = icon("plug"),
      div(class = "p-3",
        h5("Programmatic access (REST)"),
        p("The repository ships a ", code("plumber"), " API that reads the same database:"),
        tags$pre("Rscript -e 'plumber::pr_run(plumber::pr(\"api/plumber.R\"), port = 8001)'"),
        tags$ul(
          tags$li(code("GET /catalogue"), " — indicator metadata"),
          tags$li(code("GET /countries"), " — monitored countries"),
          tags$li(code("GET /data?indicator=forest_pct&country=BRA,COL&from=2000&to=2023&modelled=false&format=csv"), " — observations"),
          tags$li(code("GET /summary?indicator=rli&country=KEN"), " — trend statistics (Mann-Kendall, Sen slope)")),
        p("From R: ", code("source('bootstrap.R'); P <- init_platform(); get_obs(P$view, 'rli', 'KEN')"))))
  )
}

mod_data_server <- function(id, P, state, bump) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    up <- reactiveValues(files = list(), imported = character())

    output$has_files <- reactive(length(up$files) > 0)
    outputOptions(output, "has_files", suspendWhenHidden = FALSE)

    output$template <- downloadHandler("biodiversity_upload_template.xlsx", function(file) write_upload_template(file, P()$catalogue))

    observeEvent(input$files, {
      f <- input$files
      for (i in seq_len(nrow(f))) {
        r <- tryCatch(read_upload(f$datapath[i], f$name[i]), error = function(e) list(error = conditionMessage(e), name = f$name[i]))
        r$path <- f$datapath[i]
        if (is.null(r$error)) {
          r$layout <- detect_layout(r$table); r$mapping <- guess_mapping(r$table)
          if (r$kind == "raster") { r$layout <- "long"; r$mapping <- list(country = "country", indicator = "indicator", year = "year", value = "value") }
        }
        up$files[[f$name[i]]] <- r
      }
      bad <- vapply(up$files, function(x) !is.null(x$error), logical(1))
      if (any(bad)) showNotification(paste("Could not read:", paste(names(bad)[bad], collapse = ", ")), type = "error", duration = 10)
      showNotification(sprintf("%d file(s) loaded. Check the mapping, preview and validation, then import.", sum(!bad)), type = "message")
    })

    output$file_picker <- renderUI({
      req(length(up$files) > 0)
      ok <- names(up$files)[vapply(up$files, function(x) is.null(x$error), logical(1))]
      lab <- paste0(ok, ifelse(ok %in% up$imported, "  ✓ imported", ""))
      selectInput(ns("active"), "File to configure", stats::setNames(ok, lab))
    })
    cur <- reactive({ req(input$active); up$files[[input$active]] })

    output$mapping_ui <- renderUI({
      r <- cur(); cols <- c("(none)" = "", names(r$table)); m <- r$mapping
      sel <- function(id, lab, key) selectInput(ns(id), lab, cols, m[[key]] %||% "")
      tagList(
        if (tolower(tools::file_ext(r$name)) %in% c("xlsx", "xls")) selectInput(ns("sheet"), "Sheet", readxl::excel_sheets(r$path), selected = { ds <- default_data_sheet(r$path); if (is.character(ds)) ds else NULL }),
        selectInput(ns("layout"), "Layout", c("Long (one row per observation)" = "long", "Wide: one column per year" = "wide_years",
                                             "Wide: one column per indicator" = "wide_indicators"), r$layout),
        layout_columns(col_widths = c(6, 6), sel("m_country", "Country / ISO", "country"), sel("m_subunit", "Sub-national unit", "subunit")),
        conditionalPanel(sprintf("input['%s'] != 'wide_indicators'", ns("layout")),
          layout_columns(col_widths = c(6, 6), sel("m_indicator", "Indicator", "indicator"), textInput(ns("f_indicator"), "…or fixed indicator name"))),
        conditionalPanel(sprintf("input['%s'] != 'wide_years'", ns("layout")),
          layout_columns(col_widths = c(6, 6), sel("m_year", "Year / date", "year"), numericInput(ns("f_year"), "…or fixed year", NA))),
        conditionalPanel(sprintf("input['%s'] == 'long'", ns("layout")), sel("m_value", "Value", "value")),
        layout_columns(col_widths = c(6, 6), sel("m_lower", "Lower bound", "lower"), sel("m_upper", "Upper bound", "upper")),
        layout_columns(col_widths = c(6, 6), sel("m_unit", "Unit column", "unit"), sel("m_source", "Source column", "source")))
    })

    observeEvent(input$sheet, {
      r <- cur(); t <- tryCatch(read_table_any(r$path, r$name, input$sheet), error = function(e) NULL)
      if (!is.null(t)) { r$table <- t; r$layout <- detect_layout(t); r$mapping <- guess_mapping(t); up$files[[input$active]] <- r }
    }, ignoreInit = TRUE)

    mapping <- reactive(list(country = input$m_country, subunit = input$m_subunit, indicator = input$m_indicator, year = input$m_year,
                             value = input$m_value, lower = input$m_lower, upper = input$m_upper, unit = input$m_unit, source = input$m_source))
    std <- reactive({
      r <- cur(); req(input$layout)
      fixed <- list(indicator = if (nzchar(input$f_indicator %||% "")) input$f_indicator else tools::file_path_sans_ext(r$name),
                    year = if (is.finite(input$f_year %||% NA)) input$f_year else NA)
      tryCatch(standardise_upload(r$table, mapping(), input$layout, fixed, P()$catalogue), error = function(e) structure(list(msg = conditionMessage(e)), class = "std_error"))
    })
    validation <- reactive({ s <- std(); req(!inherits(s, "std_error")); validate_observations(s, P()$catalogue, s$raw_country) })

    output$notes <- renderUI({
      r <- cur(); s <- std()
      tagList(if (length(r$notes)) div(class = "alert alert-info small py-2", icon("circle-info"), " ", paste(r$notes, collapse = " ")),
              if (inherits(s, "std_error")) div(class = "alert alert-warning small py-2", icon("triangle-exclamation"), " ", s$msg))
    })
    output$preview_raw <- DT::renderDT(DT::datatable(utils::head(cur()$table, 200), options = list(scrollX = TRUE, pageLength = 5, dom = "tip"), rownames = FALSE))
    output$preview_std <- DT::renderDT({
      s <- std(); req(!inherits(s, "std_error"))
      DT::datatable(utils::head(s[, c("raw_country", "iso3", "subunit", "indicator_raw", "indicator_id", "year", "value", "lower", "upper", "unit_in")], 200),
                    options = list(scrollX = TRUE, pageLength = 5, dom = "tip"), rownames = FALSE)
    })
    output$val_summary <- renderUI({
      v <- validation()
      ic <- c(pass = "circle-check", info = "circle-info", warn = "triangle-exclamation", fail = "circle-xmark")
      cl <- c(pass = "text-success", info = "text-info", warn = "text-warning", fail = "text-danger")
      tagList(
        div(class = "d-flex align-items-center gap-3 my-2", div(class = "quality-score", style = sprintf("--score:%d", round(v$score)), span(round(v$score))),
            div(strong("Data-quality score"), p(class = "small text-muted mb-0", "Failures block nothing but are excluded or flagged; review warnings before publishing results."))),
        tags$ul(class = "list-unstyled val-list", lapply(seq_len(nrow(v$summary)), function(i) tags$li(
          span(class = cl[[v$summary$status[i]]], icon(ic[[v$summary$status[i]]])), strong(" ", v$summary$check[i], ": "), v$summary$detail[i]))))
    })
    output$val_issues <- DT::renderDT({ v <- validation(); req(nrow(v$issues) > 0); dt_table(v$issues, 8) })

    output$newind_ui <- renderUI({
      s <- std(); req(!inherits(s, "std_error"))
      new <- unique(s$indicator_id[startsWith(s$indicator_id, "u_")])
      if (!length(new)) return(p(class = "text-muted mt-2", icon("check"), " All indicators already exist in the catalogue."))
      tagList(p(class = "small mt-2", "These indicators will be registered as custom indicators. Classify them so they appear in the right menus, maps and reports."),
        lapply(utils::head(new, 15), function(i) {
          nm <- s$indicator_raw[match(i, s$indicator_id)]
          div(class = "newind-row", strong(nm),
              layout_columns(col_widths = c(3, 3, 3, 3),
                selectInput(ns(paste0("nt_", i)), "Theme", THEMES, "Knowledge & Monitoring"),
                selectInput(ns(paste0("nd_", i)), "DPSIR", DPSIR_LEVELS, "State"),
                textInput(ns(paste0("nu_", i)), "Unit", stats::na.omit(s$unit_in[s$indicator_id == i])[1] %||% ""),
                selectInput(ns(paste0("nr_", i)), "Direction", c("Higher is better" = 1, "Lower is better" = -1, "Context-dependent" = 0), 0)))
        }))
    })

    output$layer_save <- renderUI({
      r <- cur(); if (r$kind != "vector") return(NULL)
      layout_columns(col_widths = c(6, 6), textInput(ns("layer_name"), "Save geometry as map layer named", tools::file_path_sans_ext(r$name)),
                     div(class = "pt-4", actionButton(ns("save_layer"), "Save map layer", icon = icon("layer-group"), class = "btn-outline-primary btn-sm")))
    })
    observeEvent(input$save_layer, {
      r <- cur(); g <- r$geometry
      g <- suppressWarnings(sf::st_simplify(g, dTolerance = 0.005, preserveTopology = TRUE))
      tf <- tempfile(fileext = ".geojson"); sf::st_write(g, tf, quiet = TRUE, driver = "GeoJSON")
      gj <- paste(readLines(tf, warn = FALSE), collapse = "")
      if (nchar(gj) > 25e6) { showNotification("Layer too large (>25 MB after simplification).", type = "error"); return() }
      lid <- paste0("lyr_", as.integer(Sys.time()))
      DBI::dbExecute(P()$con, "INSERT INTO spatial_layers (layer, name, geojson, created) VALUES (?,?,?,?)", params = list(lid, input$layer_name, gj, format(Sys.time())))
      bump(); showNotification("Map layer saved — toggle it in Spatial → Your layers.", type = "message")
    })

    do_import <- function(s, name, desc, defaults_fun = function(i) list()) {
      p <- P()
      ds <- paste0("user_", format(Sys.time(), "%Y%m%d%H%M%S"), "_", slugify(substr(name, 1, 30)))
      newrows <- new_indicator_rows(s)
      for (k in seq_len(nrow(newrows))) {
        d <- defaults_fun(newrows$id[k])
        if (length(d)) { newrows$theme[k] <- d$theme; newrows$dpsir[k] <- d$dpsir; newrows$unit[k] <- d$unit; newrows$dir[k] <- as.numeric(d$dir)
                         newrows$macro[k] <- unname(THEME_TO_MACRO[d$theme]) }
        store_add_custom_indicator(p$con, as.list(newrows[k, ]))
      }
      obs <- finalise_upload(s, ds)
      new_iso <- setdiff(unique(obs$iso3), p$iso3s)
      for (iso in new_iso) DBI::dbExecute(p$con, "INSERT OR IGNORE INTO custom_countries (iso3, added) VALUES (?, ?)", params = list(iso, format(Sys.time())))
      store_replace_dataset(p$con, obs, ds)
      DBI::dbExecute(p$con, "INSERT OR REPLACE INTO datasets (dataset, name, description, created, n_rows, files, license) VALUES (?,?,?,?,?,?,?)",
                     params = list(ds, name, desc, format(Sys.time()), nrow(obs), name, desc))
      store_log_history(p$con, session$token, "data", "import", list(dataset = ds, rows = nrow(obs), indicators = unique(obs$indicator_id)))
      list(n = nrow(obs), new_ind = nrow(newrows), new_iso = length(new_iso))
    }

    observeEvent(input$import, {
      s <- std(); req(!inherits(s, "std_error"))
      v <- validation()
      name <- if (nzchar(input$ds_name)) input$ds_name else input$active
      res <- do_import(s, name, input$ds_desc, function(i) list(theme = input[[paste0("nt_", i)]] %||% "Knowledge & Monitoring",
                                                                 dpsir = input[[paste0("nd_", i)]] %||% "State", unit = input[[paste0("nu_", i)]] %||% "Value",
                                                                 dir = input[[paste0("nr_", i)]] %||% 0))
      up$imported <- union(up$imported, input$active)
      bump()
      showNotification(sprintf("Imported %s rows (%d new indicators, %d new countries). Quality score %d/100.", format(res$n, big.mark = ","), res$new_ind, res$new_iso, round(v$score)),
                       type = "message", duration = 8)
    })

    observeEvent(input$import_all, {
      n_ok <- 0; msgs <- character()
      for (nm in names(up$files)) {
        r <- up$files[[nm]]; if (!is.null(r$error) || nm %in% up$imported) next
        s <- tryCatch(standardise_upload(r$table, r$mapping, r$layout, list(indicator = tools::file_path_sans_ext(nm)), P()$catalogue), error = function(e) NULL)
        if (is.null(s)) { msgs <- c(msgs, paste(nm, ": mapping incomplete")); next }
        v <- validate_observations(s, P()$catalogue, s$raw_country)
        if (any(v$summary$status == "fail" & v$summary$check %in% c("Country names", "Years"))) { msgs <- c(msgs, paste(nm, ": validation failed")); next }
        do_import(s, nm, "Auto-imported"); up$imported <- union(up$imported, nm); n_ok <- n_ok + 1
      }
      bump()
      showNotification(paste0(n_ok, " file(s) imported.", if (length(msgs)) paste0(" Skipped: ", paste(msgs, collapse = "; "))), type = if (length(msgs)) "warning" else "message", duration = 10)
    })

    # ---- datasets ----------------------------------------------------------------------
    ds_tab <- reactive({ state$data_version; DBI::dbGetQuery(P()$con, "SELECT dataset, name, description, created, n_rows FROM datasets ORDER BY created DESC") })
    output$datasets <- DT::renderDT(DT::datatable(ds_tab(), selection = "single", rownames = FALSE, options = list(dom = "tip")))
    observeEvent(input$delete_ds, {
      i <- input$datasets_rows_selected; req(length(i) > 0)
      ds <- ds_tab()$dataset[i]
      DBI::dbExecute(P()$con, "DELETE FROM observations WHERE dataset = ?", params = list(ds))
      DBI::dbExecute(P()$con, "DELETE FROM datasets WHERE dataset = ?", params = list(ds))
      bump(); showNotification("Dataset deleted.", type = "warning")
    })

    # ---- catalogue ---------------------------------------------------------------------
    output$sankey <- renderPlotly(chart_sankey(P()$catalogue, isTRUE(state$dark)))
    output$catalogue <- DT::renderDT({
      cat <- P()$catalogue
      tab <- cat |> dplyr::transmute(Name = name, Theme = theme, DPSIR = dpsir, Unit = unit,
                                     Direction = c("-1" = "Lower better", "0" = "Context", "1" = "Higher better")[as.character(dir)],
                                     GBF = gbf, SDG = sdg, Feed = feed_label(cat), Coverage = dplyr::coalesce(lib_coverage, ""),
                                     Source = ifelse(nzchar(url), sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', url, htmltools::htmlEscape(source)), source))
      DT::datatable(tab, escape = FALSE, rownames = FALSE, filter = "top", extensions = "Buttons",
                    options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "excel")))
    })
    observeEvent(input$ci_add, {
      req(nzchar(input$ci_name))
      id <- paste0("u_", slugify(input$ci_name))
      if (id %in% P()$catalogue$id) { showNotification("An indicator with this name already exists.", type = "error"); return() }
      row <- ind(id, input$ci_name, input$ci_theme, input$ci_dpsir, input$ci_unit %||% "Value", as.numeric(input$ci_dir), NA, NA, 0,
                 if (is.finite(input$ci_min)) input$ci_min else -Inf, if (is.finite(input$ci_max)) input$ci_max else Inf,
                 input$ci_source %||% "User-defined", input$ci_url %||% "", gbf = if (length(input$ci_gbf)) paste(input$ci_gbf, collapse = ";") else NA,
                 desc = input$ci_desc %||% "") |>
        dplyr::mutate(macro = unname(THEME_TO_MACRO[theme]), year_from = CONFIG$year_min, has_api = FALSE, custom = TRUE)
      store_add_custom_indicator(P()$con, as.list(row))
      bump(); showNotification(paste0("Indicator '", input$ci_name, "' registered (id ", id, "). Upload data for it in the Import tab."), type = "message")
    })

    # ---- countries -----------------------------------------------------------------------
    observe({
      p <- P()
      others <- COUNTRY_REGISTRY[!COUNTRY_REGISTRY$iso3 %in% p$iso3s, ]
      updateSelectizeInput(session, "add_iso", choices = country_choices(others$iso3, FALSE), server = TRUE)
      cust <- DBI::dbGetQuery(p$con, "SELECT iso3 FROM custom_countries")$iso3
      updateSelectizeInput(session, "rm_iso", choices = stats::setNames(cust, iso3_to_name(cust)))
      for (i in c("ex_ids")) updateSelectizeInput(session, i, choices = indicator_choices(p$catalogue, "theme", names(p$view$by_ind)))
      updateSelectizeInput(session, "ex_iso", choices = country_choices(p$iso3s))
      lc <- library_countries()
      updateSelectizeInput(session, "lib_iso", choices = c("All countries" = "", stats::setNames(lc, iso3_to_name(lc))), server = TRUE)
    }) |> bindEvent(state$data_version)
    output$country_tab <- DT::renderDT({
      p <- P(); r <- COUNTRY_REGISTRY[COUNTRY_REGISTRY$iso3 %in% p$iso3s, c("name", "iso3", "region", "megadiverse", "default")]
      DT::datatable(r, rownames = FALSE, colnames = c("Country", "ISO3", "Region", "Megadiverse", "Default set"), options = list(pageLength = 12))
    })
    observeEvent(input$add_countries, {
      req(length(input$add_iso) > 0); p <- P()
      for (iso in input$add_iso) DBI::dbExecute(p$con, "INSERT OR IGNORE INTO custom_countries (iso3, added) VALUES (?, ?)", params = list(iso, format(Sys.time())))
      if (isTRUE(input$add_fetch)) withProgress(message = "Retrieving live data", value = 0, {
        res <- refresh_observed(p$catalogue, input$add_iso, progress = function(v, lab) setProgress(v, detail = lab))
        if (nrow(res$data)) DBI::dbAppendTable(p$con, "observations", as.data.frame(res$data))
        showNotification(sprintf("%d observations retrieved for the new countries.", nrow(res$data)), type = if (nrow(res$data)) "message" else "warning")
      })
      bump()
    })
    observeEvent(input$rm_countries, {
      req(length(input$rm_iso) > 0)
      for (iso in input$rm_iso) DBI::dbExecute(P()$con, "DELETE FROM custom_countries WHERE iso3 = ?", params = list(iso))
      bump()
    })

    # ---- live data --------------------------------------------------------------------------
    log_v <- reactiveVal(0)
    output$live_status <- renderUI({
      log_v(); state$data_version
      last <- meta_get(P()$con, "observed_refreshed", NA)
      n <- DBI::dbGetQuery(P()$con, "SELECT COUNT(*) n FROM observations WHERE data_type = 'observed'")$n
      div(class = "mb-3", if (is.na(last)) div(class = "alert alert-warning small", "No live data retrieved yet.") else
        div(class = "alert alert-success small", sprintf("Last refresh: %s · %s observed values stored.", last, format(n, big.mark = ","))))
    })
    output$live_log <- DT::renderDT({
      log_v(); l <- DBI::dbGetQuery(P()$con, "SELECT * FROM refresh_log")
      if (!nrow(l)) return(DT::datatable(data.frame(Status = "No refresh log yet."), rownames = FALSE, options = list(dom = "t")))
      l$ok <- ifelse(l$ok == 1, "✓", "✗")
      DT::datatable(l, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) |> DT::formatStyle("ok", color = DT::styleEqual(c("✓", "✗"), c("#1B9E77", "#D95F02")))
    })
    observeEvent(input$refresh, {
      p <- P()
      withProgress(message = "Refreshing live data", value = 0, {
        res <- refresh_observed(p$catalogue, p$iso3s, sources = input$live_src, progress = function(v, lab) setProgress(v, detail = lab))
      })
      if (nrow(res$data)) {
        store_replace_observed(p$con, res$data)
        meta_set(p$con, "observed_refreshed", format(Sys.time(), "%Y-%m-%d %H:%M"))
      }
      DBI::dbExecute(p$con, "DELETE FROM refresh_log")
      DBI::dbAppendTable(p$con, "refresh_log", as.data.frame(dplyr::mutate(res$log, ok = as.integer(ok))))
      store_log_history(p$con, session$token, "data", "refresh", list(rows = nrow(res$data)))
      log_v(log_v() + 1); bump()
      showNotification(sprintf("%s observations retrieved (%d of %d requests succeeded).", format(nrow(res$data), big.mark = ","), sum(res$log$ok), nrow(res$log)),
                       type = if (nrow(res$data)) "message" else "warning", duration = 8)
    })

    # ---- export ----------------------------------------------------------------------------
    ex_df <- reactive({
      p <- P(); ids <- if (length(input$ex_ids)) input$ex_ids else names(p$view$by_ind)
      get_obs(p$view, ids, if (length(input$ex_iso)) input$ex_iso else NULL, input$ex_years, isTRUE(input$ex_modelled))
    })
    output$ex_info <- renderUI({ d <- ex_df(); p(class = "small text-muted mt-2", sprintf("%s rows · %d indicators · %d countries", format(nrow(d), big.mark = ","), length(unique(d$indicator_id)), length(unique(d$iso3)))) })
    enrich <- function(d) { cat <- P()$catalogue; d$country <- iso3_to_name(d$iso3); d$indicator <- cat$name[match(d$indicator_id, cat$id)]; d$unit <- cat$unit[match(d$indicator_id, cat$id)]; d }
    stamp <- function(ext) paste0("biodiversity_extract_", format(Sys.time(), "%Y%m%d_%H%M"), ".", ext)
    output$ex_csv <- downloadHandler(function() stamp("csv"), function(file) readr::write_csv(enrich(ex_df()), file, na = ""))
    output$ex_json <- downloadHandler(function() stamp("json"), function(file) jsonlite::write_json(enrich(ex_df()), file, dataframe = "rows", na = "null", digits = NA))
    output$ex_xlsx <- downloadHandler(function() stamp("xlsx"), function(file) {
      d <- enrich(ex_df()); cat <- P()$catalogue
      writexl::write_xlsx(list(data = d, indicators = cat[cat$id %in% d$indicator_id, ], citations = cite_sources(cat[cat$id %in% d$indicator_id, ])[, c("source", "url", "apa")]), file)
    })
    output$ex_dp <- downloadHandler(function() stamp("zip"), function(file) export_data_package(ex_df(), P()$catalogue, file))

    # ---- source library ------------------------------------------------------------------------
    output$case_study <- downloadHandler("Liberia_biodiversity_case_study.xlsx", function(file)
      file.copy(file.path(APP_ROOT, "inst", "extdata", "case_study", "Liberia_biodiversity_case_study.xlsx"), file))
    output$lib_info <- renderUI({
      man <- LIBRARY_MANIFEST; info <- library_build_info()
      if (!nrow(man)) return(div(class = "alert alert-warning", "The data library is not installed. Run ", code("Rscript data-raw/build_data_library.R"), "."))
      prov <- dplyr::count(man, provider, wt = n_obs)
      div(class = "alert alert-success small",
          icon("database"), strong(sprintf(" %s real observations · %d indicators · %d countries/areas. ",
                                           format(sum(man$n_obs), big.mark = ","), nrow(man), length(library_countries()))),
          paste(sprintf("%s: %s", PROVIDER_LABELS[prov$provider], format(prov$n, big.mark = ",")), collapse = " · "),
          tags$br(), paste(info, collapse = " · "), tags$br(),
          "Rebuild with ", code("Rscript data-raw/build_data_library.R"), " — precedence: your uploads > live API refresh > library > modelled.")
    })
    output$lib_manifest <- DT::renderDT({
      cat <- P()$catalogue; man <- LIBRARY_MANIFEST
      tab <- man |> dplyr::transmute(Indicator = cat$name[match(indicator_id, cat$id)], ID = indicator_id,
                                     Provider = unname(PROVIDER_LABELS[provider]), Publisher = publisher, Code = original_code,
                                     Vintage = vintage, Licence = licence, Countries = n_countries, Observations = n_obs,
                                     Years = paste0(first_year, "–", last_year), Method = method, Mirror = mirror)
      DT::datatable(tab, rownames = FALSE, filter = "top", extensions = "Buttons",
                    options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "excel")))
    })
    output$lib_manifest_dl <- downloadHandler("library_manifest.csv", function(file) file.copy(file.path(LIBRARY_DIR, "library_manifest.csv"), file))
    output$lib_country_dl <- downloadHandler(function() sprintf("library_%s.csv", input$lib_iso %||% "all"), function(file) {
      d <- load_library(if (length(input$lib_iso) && nzchar(input$lib_iso)) input$lib_iso else NULL)
      d$country <- iso3_to_name(d$iso3)
      readr::write_csv(d[, c("iso3", "country", "indicator_id", "year", "value", "lower", "upper", "source", "dataset")], file, na = "")
    })
    output$lib_modelled <- DT::renderDT({
      cat <- P()$catalogue; cat <- cat[!(cat$custom %in% TRUE) & !(cat$in_library %in% TRUE) & !(cat$has_api %in% TRUE), ]
      cat <- cat[order(cat$in_library, cat$theme), ]
      tab <- cat |> dplyr::transmute(Indicator = name, Theme = theme, Status = feed_label(cat),
                                     `Real data coverage` = dplyr::coalesce(lib_coverage, "none"), `Data status / where to obtain data` = model_method,
                                     `Reference entry` = dplyr::coalesce(ref_id, ""))
      DT::datatable(tab, rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE, autoWidth = FALSE))
    })
    registry <- reactive({
      f <- file.path(APP_ROOT, "inst", "extdata", "source_registry.csv")
      if (!file.exists(f)) return(tibble::tibble())
      readr::read_csv(f, show_col_types = FALSE, progress = FALSE)
    })
    observe({
      r <- registry(); req(nrow(r) > 0)
      ids <- sort(unique(unlist(strsplit(stats::na.omit(r$indicator_ids), ";"))))
      cat <- P()$catalogue
      updateSelectizeInput(session, "reg_ind", choices = stats::setNames(ids, ifelse(ids %in% cat$id, cat$name[match(ids, cat$id)], ids)))
    })
    output$registry <- DT::renderDT({
      r <- registry(); req(nrow(r) > 0)
      if (input$reg_scope != "All") r <- r[r$scope == input$reg_scope, ]
      if (input$reg_status == "Portal only") r <- r[startsWith(r$library_status, "Portal"), ]
      if (input$reg_status == "In / related to library") r <- r[!startsWith(r$library_status, "Portal"), ]
      if (length(input$reg_ind)) r <- r[vapply(strsplit(dplyr::coalesce(r$indicator_ids, ""), ";"), function(x) any(x %in% input$reg_ind), logical(1)), ]
      tab <- r |> dplyr::transmute(Scope = scope, Source = source,
                                   Link = ifelse(!is.na(url) & nzchar(url), sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', url, htmltools::htmlEscape(substr(dplyr::coalesce(link_text, url), 1, 60))), htmltools::htmlEscape(dplyr::coalesce(link_text, ""))),
                                   Description = substr(dplyr::coalesce(description, ""), 1, 400), Habitat = habitat, Access = access,
                                   Indicators = indicator_ids, `Library status` = library_status)
      DT::datatable(tab, escape = FALSE, rownames = FALSE, filter = "top", extensions = "Buttons",
                    options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "excel")))
    })

    # ---- history ----------------------------------------------------------------------------
    output$history <- DT::renderDT({ state$data_version; DT::datatable(DBI::dbGetQuery(P()$con, "SELECT ts, module, action, params FROM history ORDER BY id DESC LIMIT 500"), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) })
    output$notes_tab <- DT::renderDT({
      state$notes_version
      n <- DBI::dbGetQuery(P()$con, "SELECT iso3, indicator_id, year, text, author, created FROM annotations ORDER BY id DESC")
      n$iso3 <- iso3_to_name(n$iso3)
      DT::datatable(n, rownames = FALSE, colnames = c("Country", "Indicator", "Year", "Note", "Author", "Created"), options = list(pageLength = 10))
    })
  })
}
