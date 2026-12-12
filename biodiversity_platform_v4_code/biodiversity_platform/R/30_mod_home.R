# =============================================================================
# 30_mod_home.R — animated landing page
# v18: hero relied on a JS state hack for "Launch Dashboard", showed "19
# indicators" twice next to "80+" elsewhere, and placed 5 width-3 columns in
# a 12-column row. Counters, insights and cards are now computed from data;
# navigation is server-side (nav_select) and keyboard accessible.
# =============================================================================

HOME_CARDS <- list(
  list(tab = "explorer", icon = "chart-line", title = "Indicator Explorer", text = "Trends with Mann-Kendall tests, LOESS/GAM with automatic tuning, breakpoints and policy overlays."),
  list(tab = "compare", icon = "scale-balanced", title = "Compare", text = "All countries or any peer group: indexed, ranked, slope and animated bubble charts."),
  list(tab = "lab", icon = "flask", title = "Indicator Lab", text = "Profiles, correlation networks, clustering, PCA, composite indices and a Chart Studio."),
  list(tab = "spatial", icon = "earth-americas", title = "Spatial Intelligence", text = "Any indicator on the map, time animation, bivariate maps and Gi* hotspots."),
  list(tab = "global", icon = "globe", title = "Global Trends & Spatial Analytics", text = "World and regional aggregates for ~250 countries, share of countries improving, Moran's I, LISA clusters and latitudinal gradients."),
  list(tab = "reference", icon = "book", title = "Indicator Reference Database", text = "112 annotated indicators and frameworks with SDG, GBF, IPBES, NCP and CICES links, 24 data sources and their access status."),
  list(tab = "policy", icon = "landmark", title = "Policy & Impact", text = "Searchable policy database, interrupted time series and difference-in-differences."),
  list(tab = "scenarios", icon = "bullseye", title = "Scenarios & Targets", text = "What-if scenarios, GBF/SDG target tracking and ecosystem-service valuation."),
  list(tab = "data", icon = "database", title = "Data Hub", text = "Upload CSV, Excel, JSON, GeoJSON, Shapefile, GeoTIFF, NetCDF; validate, extend and export."),
  list(tab = "reports", icon = "file-lines", title = "Report Studio", text = "One-click HTML, Word and PDF assessments and policy briefs with citations."),
  list(tab = "ai", icon = "wand-magic-sparkles", title = "AI Assistant", text = "Ask questions about the data in plain language — grounded, cautious, cited."),
  list(tab = "learn", icon = "graduation-cap", title = "Learn", text = "Guided tour, case studies, glossary and a self-check quiz for teaching.")
)

mod_home_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "hero",
        tags$canvas(id = "hero-canvas", `aria-hidden` = "true"),
        div(class = "hero-inner",
            div(class = "hero-kicker", icon("leaf"), " Kunming-Montreal GBF · SDG 14 & 15 · DPSIR"),
            h1(class = "hero-title", "Understand biodiversity change.", tags$br(), tags$span(class = "grad", "Act on evidence.")),
            p(class = "hero-sub", "An open analytics, reporting and decision-support platform for policy, research and teaching — ",
              tags$span(id = "hero-rotator", class = "rotator", `aria-live` = "polite", "analyse real data for 250 countries.")),
            div(class = "hero-cta",
                actionButton(ns("go_explore"), tagList(icon("compass"), "Start exploring"), class = "btn btn-hero"),
                actionButton(ns("go_report"), tagList(icon("file-lines"), "Build a report"), class = "btn btn-ghost"),
                actionButton(ns("start_tour"), tagList(icon("route"), "Take the tour"), class = "btn btn-ghost")),
            uiOutput(ns("stats"), class = "hero-stats")
        ),
        div(class = "hero-scroll", `aria-hidden` = "true", icon("chevron-down"))
    ),
    div(class = "container-xxl home-body",
        uiOutput(ns("banner")),
        div(class = "insight-strip", role = "region", `aria-label` = "Headline insights",
            div(class = "insight-label", icon("bolt"), "Headline signals"), uiOutput(ns("insights"), class = "insight-track")),
        h2(class = "home-h2", "Everything you need, in one place"),
        div(class = "module-grid",
            lapply(HOME_CARDS, function(c) tags$button(
              class = "module-card", type = "button", `data-tab` = c$tab,
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("card"), c$tab),
              div(class = "module-icon", icon(c$icon)), h3(c$title), p(c$text), span(class = "module-go", "Open ", icon("arrow-right"))))),
        layout_columns(col_widths = c(7, 5), class = "mt-4",
          card(card_header(icon("sitemap"), " The indicator universe"), card_body(spin(plotlyOutput(ns("sunburst"), height = "460px")),
               p(class = "small text-muted", "Click a segment to zoom. 13 themes, 6 macro-categories, mapped to DPSIR, the GBF and the SDGs."))),
          card(card_header(icon("shield-halved"), " Data provenance"), card_body(spin(plotlyOutput(ns("provenance"), height = "300px")),
               p(class = "small", "Every value carries its provenance. All values are ", strong("real"), ": the built-in data library (World Bank, UN SDG, IUCN, FAO, OHI, EPI, ND-GAIN, Germanwatch, Human Footprint, NASA/NOAA and cited literature), live API refreshes, or your uploads. ",
                 "Indicators without open data are listed as ", strong("awaiting data"), " with the sources to obtain them — no synthetic values are shown."),
               actionLink(ns("go_data"), "Browse the data library or upload your own →")))
        ),
        div(class = "whats-new mt-4", h2(class = "home-h2", "What's new in version 4"),
            layout_columns(col_widths = c(4, 4, 4),
              div(class = "wn", icon("database"), h4("Real data only"), p("Synthetic series removed. 126 indicators carry real observations from 1990 for up to 250 countries; the rest are flagged 'awaiting data' with sources.")),
              div(class = "wn", icon("globe"), h4("Global trends & spatial analytics"), p("World and regional aggregates with balanced panels, country trend shares, Moran's I, LISA clusters, Gi* hot spots and latitudinal gradients.")),
              div(class = "wn", icon("book"), h4("Reference database"), p("All six sheets of the Global Reference Database: 112 annotated indicators, 24 data sources with access status, custodians, crosswalks and definitions."))))
    )
  )
}

mod_home_server <- function(id, P, state, goto) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$go_explore, goto("explorer"))
    observeEvent(input$go_report, goto("reports"))
    observeEvent(input$go_data, goto("data"))
    observeEvent(input$card, goto(input$card))
    observeEvent(input$start_tour, session$sendCustomMessage("start-tour", TOUR_STEPS))

    output$stats <- renderUI({
      p <- P(); cat <- p$catalogue
      prov <- view_provenance(p$view)
      n_obs <- sum(prov$observations[prov$data_type %in% c("observed", "user")])
      stat <- function(n, lab, suffix = "") div(class = "stat", div(class = "stat-num", `data-target` = n, `data-suffix` = suffix, "0"), div(class = "stat-lab", lab))
      tagList(stat(length(setdiff(p$iso3s, "WLD")), "countries"), stat(nrow(cat), "indicators", "+"),
              stat(length(THEMES), "themes"), stat(sum(cat$in_library %in% TRUE | cat$has_api), "real-data indicators"),
              stat(CONFIG$year_max - CONFIG$year_min + 1, "years"), stat(n_obs, "observed values"))
    })

    output$banner <- renderUI({
      p <- P(); prov <- view_provenance(p$view)
      lib_only <- !nrow(DBI::dbGetQuery(p$con, "SELECT 1 FROM observations WHERE data_type = 'observed' LIMIT 1"))
      if (any(prov$data_type == "observed") && lib_only) {
        n_lib <- sum(p$catalogue$in_library %in% TRUE)
        div(class = "alert alert-success d-flex gap-2 align-items-center mt-3", role = "status", icon("database"),
            div(strong("Real data loaded: "), sprintf("%d indicators come from the built-in data library (World Bank, UN SDG, IUCN, FAO, OHI, EPI, ND-GAIN, Germanwatch CRI, Human Footprint, NASA/NOAA, literature). ", n_lib),
                "Indicators without open data are shown as 'awaiting data' (no synthetic values). ",
                actionLink(session$ns("go_data2"), "Refresh from live APIs or browse the source library"), "."))
      } else if (!any(prov$data_type == "observed")) {
        div(class = "alert alert-warning d-flex gap-2 align-items-center mt-3", role = "status", icon("wifi"),
            div(strong("No data loaded: "), "the data library is missing and live World Bank / UN SDG / GBIF data have not been retrieved yet. ",
                actionLink(session$ns("go_data2"), "Retrieve live data in the Data Hub"), " (takes about a minute)."))
      }
    })
    observeEvent(input$go_data2, goto("data"))

    insights <- reactive({
      p <- P()
      heads <- c("pa_total", "forest_pct", "renew_cons", "pm25", "co2_pc", "thr_mam", "fert", "rli", "mpa", "water_stress")
      out <- lapply(intersect(heads, names(p$view$by_ind)), function(id) {
        m <- ind_meta(p$catalogue, id)
        d <- get_obs(p$view, id, setdiff(p$iso3s, "WLD"), year_seq(), TRUE)
        if (!nrow(d)) return(NULL)
        st <- vapply(split(d, d$iso3), function(s) series_summary(s, m)$status, character(1))
        good <- sum(st %in% c("Improving")); bad <- sum(st %in% c("Deteriorating")); n <- length(st)
        obs <- if (all(d$data_type == "modelled")) "modelled" else "observed"
        list(text = sprintf("%s: improving in %d, deteriorating in %d of %d countries", m$name, good, bad, n),
             kind = if (good >= bad) "up" else "down", obs = obs, id = id)
      })
      Filter(Negate(is.null), out)
    }) |> bindCache(state$data_version)

    output$insights <- renderUI({
      ins <- insights()
      if (!length(ins)) return(span(class = "text-muted", "Insights appear when data are loaded."))
      items <- lapply(ins, function(i) span(class = paste("insight", i$kind), icon(if (i$kind == "up") "arrow-trend-up" else "arrow-trend-down"),
                                            i$text, if (i$obs == "modelled") span(class = "badge text-bg-warning ms-1", "modelled")))
      div(class = "ticker", div(class = "ticker-move", items, items))
    })

    output$sunburst <- renderPlotly(chart_sunburst(P()$catalogue, isTRUE(state$dark)))
    output$provenance <- renderPlotly({
      prov <- view_provenance(P()$view)
      if (!nrow(prov)) return(empty_plot())
      plotly::plot_ly(prov, labels = ~DATA_TYPE_LABELS[data_type], values = ~observations, type = "pie", hole = 0.62,
                      marker = list(colors = c(observed = BRAND$leaf, modelled = BRAND$sand, user = BRAND$sea, imputed = "#999")[prov$data_type],
                                    line = list(color = "#fff", width = 2)),
                      textinfo = "percent", hovertemplate = "%{label}: %{value:,} values<extra></extra>") |>
        plotly::layout(showlegend = TRUE, legend = list(orientation = "h"), paper_bgcolor = "rgba(0,0,0,0)",
                       font = list(color = theme_cols(isTRUE(state$dark))$font), margin = list(t = 10, b = 10),
                       annotations = list(list(text = paste0("<b>", format(sum(prov$observations), big.mark = ","), "</b><br>values"),
                                               showarrow = FALSE, font = list(size = 14)))) |>
        plotly::config(displayModeBar = FALSE)
    })
  })
}
