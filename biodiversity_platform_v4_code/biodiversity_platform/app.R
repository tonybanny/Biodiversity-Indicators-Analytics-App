# =============================================================================
#  Biodiversity Indicator Analytics Platform — v4.0.0
#  Entry point. Files in R/ are auto-sourced by Shiny (alphabetical order).
#  Run:  shiny::runApp()          (from this folder)
# =============================================================================

library(rsconnect)



if (!exists("init_platform", mode = "function")) source("bootstrap.R")

# ---- one-time, per-process initialisation (shared by all sessions) ------------
PLATFORM <- new.env()
PLATFORM$P <- init_platform()
GLOBAL_DATA_VERSION <- shiny::reactiveVal(0)       # bumps propagate to every session
shiny::addResourcePath("reports_out", CONFIG$report_dir)
shiny::enableBookmarking("server")

app_theme <- bs_theme(
  version = 5, preset = "shiny",
  primary = BRAND$forest, secondary = "#5f6b7a", success = "#1B9E77", info = BRAND$sea,
  warning = "#E6AB02", danger = "#C0392B",
  base_font = font_collection(font_google("Inter", local = FALSE), "Segoe UI", "system-ui", "sans-serif"),
  heading_font = font_collection(font_google("Plus Jakarta Sans", local = FALSE), "Inter", "Segoe UI", "sans-serif"),
  code_font = font_collection("JetBrains Mono", "SFMono-Regular", "Consolas", "monospace"),
  "border-radius" = "0.7rem", "card-border-radius" = "1rem", "navbar-padding-y" = "0.35rem"
)

ui <- function(request) {
  page_navbar(
    id = "nav", lang = "en", fillable = FALSE, theme = app_theme, window_title = APP_NAME,
    title = tags$span(class = "brand", tags$img(src = "logo.svg", height = "30", alt = ""),
                      tags$span(class = "brand-text", tags$span(class = "brand-l1", "Biodiversity Indicator"), tags$span(class = "brand-l2", "Analytics Platform"))),
    header = tagList(
      tags$head(
        tags$meta(name = "description", content = "Open biodiversity indicator analytics, reporting and decision support (GBF, SDG, DPSIR)."),
        tags$link(rel = "icon", href = "logo.svg"),
        tags$link(rel = "stylesheet", href = "styles.css"),
        tags$script(src = "app.js")
      ),
      tags$a(href = "#main-content", class = "skip-link", "Skip to main content"),
      if (has_pkg("shinyjs")) shinyjs::useShinyjs(),
      tags$div(id = "main-content", tabindex = "-1")
    ),
    nav_panel("Home", value = "home", icon = icon("house"), mod_home_ui("home")),
    nav_panel("Explorer", value = "explorer", icon = icon("chart-line"), mod_explorer_ui("explorer")),
    nav_panel("Compare", value = "compare", icon = icon("scale-balanced"), mod_compare_ui("compare")),
    nav_panel("Lab", value = "lab", icon = icon("flask"), mod_lab_ui("lab")),
    nav_panel("Spatial", value = "spatial", icon = icon("earth-americas"), mod_spatial_ui("spatial")),
    nav_panel("Global", value = "global", icon = icon("globe"), mod_global_ui("global")),
    nav_panel("Policy", value = "policy", icon = icon("landmark"), mod_policy_ui("policy")),
    nav_panel("Scenarios", value = "scenarios", icon = icon("bullseye"), mod_scenarios_ui("scenarios")),
    nav_panel("Data", value = "data", icon = icon("database"), mod_data_ui("data")),
    nav_panel("Reference", value = "reference", icon = icon("book"), mod_reference_ui("reference")),
    nav_panel("Reports", value = "reports", icon = icon("file-lines"), mod_reports_ui("reports")),
    nav_panel("AI", value = "ai", icon = icon("wand-magic-sparkles"), mod_ai_ui("ai")),
    nav_menu("More", icon = icon("ellipsis"), align = "right",
      nav_panel("Learn", value = "learn", icon = icon("graduation-cap"), mod_learn_ui("learn")),
      nav_panel("About & methods", value = "about", icon = icon("circle-info"), mod_about_ui("about"))),
    nav_spacer(),
    nav_menu(tags$span(id = "nav_settings", icon("gear"), tags$span(class = "visually-hidden", "Settings")), align = "right",
      nav_item(div(class = "px-3 py-2 settings-menu",
        div(id = "nav_role", selectInput("role", "I am a…", ROLES, width = "100%")),
        if (isTRUE(CONFIG$generate_modelled)) tagList(
          input_switch("modelled", "Show modelled (illustrative) series", TRUE),
          p(class = "small text-muted mb-2", "Turn off to analyse observed and user data only.")) else
          p(class = "small text-muted mb-2", icon("database"), " Real data only: synthetic series are switched off."),
        bookmarkButton(label = "Save & share this view", class = "btn-sm btn-outline-primary w-100"),
        actionButton("tour_btn", "Guided tour", icon = icon("route"), class = "btn-sm btn-outline-secondary w-100 mt-2")))),
    nav_item(input_dark_mode(id = "dark", mode = "light"))
  )
}

server <- function(input, output, session) {
  state <- reactiveValues(iso3 = "BRA", indicator = "forest_pct", years = c(CONFIG$year_min, CONFIG$year_max),
                          include_modelled = isTRUE(CONFIG$generate_modelled), role = "researcher", advanced = TRUE, dark = FALSE,
                          data_version = 0, notes_version = 0, ai_notes = character())
  P <- reactive({ GLOBAL_DATA_VERSION(); PLATFORM$P })
  observe(state$data_version <- GLOBAL_DATA_VERSION())
  bump <- function() {
    PLATFORM$P <- rebuild_platform_view(PLATFORM$P)
    GLOBAL_DATA_VERSION(GLOBAL_DATA_VERSION() + 1)
  }
  goto <- function(tab) nav_select("nav", tab, session = session)

  observeEvent(input$modelled, state$include_modelled <- isTRUE(input$modelled))
  observeEvent(input$dark, state$dark <- identical(input$dark, "dark"), ignoreNULL = FALSE)
  observeEvent(input$tour_tab, goto(input$tour_tab))
  observeEvent(input$tour_btn, session$sendCustomMessage("start-tour", TOUR_STEPS))
  observeEvent(input$role, {
    keep <- ROLE_TABS[[input$role]] %||% ALL_TABS
    for (t in setdiff(ALL_TABS, c("learn", "about"))) if (t %in% keep) nav_show("nav", t) else nav_hide("nav", t)
    state$role <- input$role
    state$advanced <- input$role %in% c("researcher", "educator")
    store_log_history(PLATFORM$P$con, session$token, "app", "role", list(role = input$role))
  })

  mod_home_server("home", P, state, goto)
  mod_explorer_server("explorer", P, state)
  mod_compare_server("compare", P, state)
  mod_lab_server("lab", P, state)
  mod_spatial_server("spatial", P, state)
  mod_global_server("global", P, state)
  mod_policy_server("policy", P, state)
  mod_scenarios_server("scenarios", P, state)
  mod_data_server("data", P, state, bump)
  mod_reference_server("reference", P, state, goto)
  mod_reports_server("reports", P, state)
  mod_ai_server("ai", P, state)
  mod_learn_server("learn", P, state, goto)
  mod_about_server("about", P, state)

  # Bookmarking: persist the shared selection along with module inputs
  onBookmark(function(st) st$values$sel <- list(iso3 = state$iso3, indicator = state$indicator, years = state$years))
  onRestored(function(st) {
    s <- st$values$sel
    if (!is.null(s)) { state$iso3 <- s$iso3; state$indicator <- s$indicator; state$years <- s$years }
  })
  onBookmarked(function(url) { showBookmarkUrlModal(url); store_log_history(PLATFORM$P$con, session$token, "app", "bookmark", list(url = url)) })
}

shinyApp(ui, server)
