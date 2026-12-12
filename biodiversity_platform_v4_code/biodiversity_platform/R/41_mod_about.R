# =============================================================================
# 41_mod_about.R — About & methodology (live provenance, methods, citation)
# v18's page hard-coded "80 indicators", "Version 2.0.0 (January 2024)" and
# claimed bootstrap CIs and quarterly updates that the code did not do.
# =============================================================================

mod_about_ui <- function(id) {
  ns <- NS(id)
  div(class = "container-xxl about",
    div(class = "about-hero", h2(APP_NAME), p(sprintf("Version %s · open analytics for policy, research and teaching", APP_VERSION))),
    uiOutput(ns("facts")),
    layout_columns(col_widths = c(6, 6),
      card(card_header(icon("bullseye"), " Purpose"), card_body(
        p("The platform turns heterogeneous biodiversity indicators into decision-relevant evidence: it retrieves open data, lets users add their own, applies transparent and robust statistics, and produces citable reports aligned with the Kunming-Montreal Global Biodiversity Framework and the SDGs."),
        tags$ul(tags$li(strong("Policymakers:"), " target tracking, scenario comparison, policy-impact screening, policy briefs."),
                tags$li(strong("Researchers:"), " reproducible code, diagnostics, correlation/clustering, data packages and an API."),
                tags$li(strong("Educators & students:"), " guided tour, case studies, glossary, quiz, explainers.")))),
      card(card_header(icon("shield-halved"), " Data provenance & integrity"), card_body(
        p("Every value is tagged ", badge("Observed", "success"), badge("User-supplied", "info"), badge("Gap-filled", "secondary"), ". Version 4 uses real data only."),
        tags$ul(
          tags$li("Observed series: the built-in data library (≈391,000 real observations, 125 indicators, 250 countries, 1990–2025) from World Bank WDI, UN SDG Global Database, IUCN Red List, FAO FRA/FAOSTAT, Ocean Health Index, Yale EPI 2024, ND-GAIN 2023, Germanwatch CRI 2025, National Footprint & Biocapacity Accounts 2025, the Human Footprint 2000–2013 (national means computed from the published rasters), NASA GISTEMP, NOAA/EPA and cited literature — plus live World Bank / UN SDG / GBIF refreshes. See DATA_LIBRARY.md."),
          tags$li("No synthetic data: indicators without open data are listed as 'awaiting data' with the sources to obtain them (Data Hub → Source library). Users can populate them by upload."),
          tags$li("The 24 sources of the reference database's 'Biodiversity Data Sources' sheet each carry an access status: in the data library, live API, substituted by an equivalent open dataset, or reference only."),
          tags$li("Precedence per country-indicator: user upload > live API > data library; series are never spliced."),
          tags$li("Uncertainty bands are only drawn when reported by the source or estimated by a model — none are invented."))))),
    layout_columns(col_widths = c(6, 6),
      card(card_header(icon("square-root-variable"), " Statistical methods"), card_body(accordion(open = FALSE,
        accordion_panel("Trends", p("Mann-Kendall test with Sen's slope (and Gilbert CI). Status calls require p < 0.10 and ≥ 2% cumulative change, using the indicator's desirable direction. Smoothers: OLS, LOESS (span by leave-one-out CV), GAM (REML, basis dimension checked with the k-index), Sen line.")),
        accordion_panel("Forecasting", p("ARIMA (AICc), ETS, Theta, linear trend, drift and their ensemble. Rolling hold-out validation (RMSE, MAE, MAPE, MASE, interval coverage); ADF and KPSS stationarity tests; Ljung-Box residual test. Bounded indicators are forecast on the logit scale and positive ones on the log scale so intervals respect physical limits.")),
        accordion_panel("Structural change & policy impact", p("Bai-Perron breakpoints (strucchange, BIC). Interrupted time series by segmented regression with AR(1) errors (GLS). Difference-in-differences on pre-period-standardised outcomes with two-way fixed effects, country-clustered errors and a pre-trend test.")),
        accordion_panel("Multi-indicator & spatial", p("Pearson/Spearman/Kendall correlations on levels, first differences or detrended series with Benjamini-Hochberg FDR; Ward/k-means clustering with silhouette-optimal k; PCA; composite indices with min-max, z or rank normalisation and arithmetic/geometric aggregation; Getis-Ord Gi* hotspots on a composite pressure-state risk score; bivariate choropleths.")),
        accordion_panel("Global trends & spatial analytics", p("World aggregates across all library countries: median with inter-quartile and 10th–90th percentile bands, unweighted and population- or area-weighted means, optional balanced panel (countries reporting in ≥80% of years) to remove composition bias; regional aggregates; per-country Mann–Kendall classification (improving / deteriorating at p < 0.05). Spatial autocorrelation: global Moran's I with k-nearest-neighbour weights on great-circle centroid distances (999 permutations), local Moran's I (LISA, 499 conditional permutations), Getis–Ord Gi*, latitudinal gradients (Spearman + LOESS) and concentration (Gini, top-decile share).")),
        accordion_panel("Indicator reference database", p("Each indicator is linked to the Biodiversity Indicators Global Reference Database (112 entries): custodian, calculation approach, spatial and temporal resolution, SDG and GBF linkage, IPBES conceptual-framework relationship, NCP and CICES (indicative), data inputs, transferability, maturity and interpretation limits. Shown in Explorer → About, the Reference tab and reports.")),
        accordion_panel("Scenarios, targets & valuation", p("Scenarios modify the current Sen-slope trajectory (on the bounded scale) with user-defined ramps, or via panel elasticities (first differences, country fixed effects). Targets compare required with observed rates (SDG-style status classes). Ecosystem-service values use benefit transfer with editable unit values (Costanza et al. 2014)."))))),
      card(card_header(icon("triangle-exclamation"), " Limitations"), card_body(tags$ul(
        tags$li("National aggregates hide sub-national variation — upload sub-national data where available."),
        tags$li("Indicator definitions and source methods change over time; check source metadata before comparing long periods."),
        tags$li("Most indicators have 1-3-year publication lags."),
        tags$li("Correlation, ITS and DiD provide evidence, not proof, of causal effects."),
        tags$li("Projections and scenarios assume current dynamics persist."),
        tags$li("Some library values are single-year snapshots (EPI 2024, ND-GAIN 2023, CRI 2025, Ecological Footprint 2022) or periodic (Human Footprint 2000–2013, FAO FRA period averages); they support cross-country comparison, not trend analysis."),
        tags$li("Spatial statistics treat countries as units of very different size; LISA p-values are not corrected for multiple testing."),
        tags$li("Curated policy events are a starting point; verify dates against primary legal sources."))))),
    layout_columns(col_widths = c(6, 6),
      card(card_header(icon("database"), " Data sources in the catalogue"), card_body(DT::DTOutput(ns("sources")))),
      card(card_header(icon("quote-left"), " Cite, contact, accessibility"), card_body(
        h6("How to cite"), div(class = "cite-box", platform_citation()),
        h6(class = "mt-3", "Accessibility"), p(class = "small", "Designed toward WCAG 2.1 AA: colour-blind-safe palettes with redundant shape/line encodings, light and dark themes, keyboard-navigable maps and menus, visible focus, skip link, ARIA labels, and screen-reader summaries of charts."),
        h6(class = "mt-3", "Contact"), p(class = "small", CONFIG$contact),
        h6(class = "mt-3", "Licence"), p(class = "small", "Code: MIT. Data retain their original licences; see each source.")))
    )
  )
}

mod_about_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    output$facts <- renderUI({
      p <- P(); prov <- view_provenance(p$view); cat <- p$catalogue
      g <- function(t) sum(prov$observations[prov$data_type == t])
      layout_columns(col_widths = c(2, 2, 2, 2, 2, 2), class = "about-facts",
        kpi("Indicators", nrow(cat), sprintf("%d with real data", sum(cat$in_library %in% TRUE | cat$has_api)), "list-check", "primary"),
        kpi("Themes", length(THEMES), "+ DPSIR, GBF, SDG views", "layer-group", "info"),
        kpi("Countries", length(setdiff(p$iso3s, "WLD")), "plus World aggregates", "earth-africa", "success"),
        kpi("Observed values", format(g("observed"), big.mark = ","), "data library + live APIs", "cloud-arrow-down", "success"),
        kpi("User values", format(g("user"), big.mark = ","), "uploaded datasets", "upload", "info"),
        kpi("Modelled values", format(g("modelled"), big.mark = ","), "illustrative placeholders", "flask", "warning"))
    })
    output$sources <- DT::renderDT({
      s <- cite_sources(P()$catalogue)
      tab <- s |> dplyr::transmute(Source = ifelse(nzchar(url), sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', url, htmltools::htmlEscape(source)), source),
                                   Indicators = stringr::str_trunc(indicators, 90), Type = ifelse(modelled, "Modelled placeholder", "Live / reference"))
      DT::datatable(tab, escape = FALSE, rownames = FALSE, options = list(pageLength = 8, dom = "ftip"))
    })
  })
}
