# =============================================================================
# 20_ui_helpers.R — shared UI builders
# =============================================================================

country_choices <- function(iso3s, include_world = TRUE) {
  iso3s <- unique(iso3s)
  if (!include_world) iso3s <- setdiff(iso3s, "WLD")
  reg <- iso3_to_region(iso3s); nm <- iso3_to_name(iso3s)
  out <- split(stats::setNames(iso3s, nm), reg)
  out <- lapply(out, function(v) v[order(names(v))])
  if ("World" %in% names(out)) out <- c(out["World"], out[setdiff(names(out), "World")])
  out
}

# Searchable selectize (v18 had plain selectInputs with up to 80 options)
pick <- function(id, label, choices = NULL, selected = NULL, multiple = FALSE, placeholder = "Type to search…", max_items = NULL, width = "100%") {
  shiny::selectizeInput(id, label, choices = choices, selected = selected, multiple = multiple, width = width,
                        options = c(list(placeholder = placeholder, searchField = c("label", "value", "optgroup")),
                                    if (multiple) list(plugins = list("remove_button")),
                                    if (!is.null(max_items)) list(maxItems = max_items)))
}

year_slider <- function(id, label = "Years", value = c(CONFIG$year_min, CONFIG$year_max), animate = FALSE) {
  shiny::sliderInput(id, label, min = CONFIG$year_min, max = CONFIG$year_max, value = value, step = 1, sep = "",
                     ticks = FALSE, animate = if (animate) shiny::animationOptions(interval = 1200, loop = FALSE) else FALSE)
}

plot_card <- function(output, title = NULL, height = "480px", footer = NULL, full = TRUE, ...) {
  bslib::card(full_screen = full, class = "plot-card",
              if (!is.null(title)) bslib::card_header(title),
              bslib::card_body(..., output, padding = 6, min_height = height),
              if (!is.null(footer)) bslib::card_footer(footer))
}

spin <- function(x) if (has_pkg("shinycssloaders")) shinycssloaders::withSpinner(x, type = 8, color = BRAND$leaf, size = 0.6) else x

section_intro <- function(title, text, icon_name = NULL) {
  htmltools::div(class = "section-intro",
                 htmltools::h2(class = "h4 mb-1", if (!is.null(icon_name)) shiny::icon(icon_name), title),
                 htmltools::p(class = "text-muted mb-0", text))
}

kpi <- function(title, value, sub = NULL, icon_name = "chart-line", theme = "primary") {
  bslib::value_box(title = title, value = value, if (!is.null(sub)) htmltools::p(class = "small mb-0", tidy_p(sub)),
                   showcase = shiny::icon(icon_name), showcase_layout = "top right", theme = theme, class = "kpi")
}

dt_table <- function(df, page = 10, ...) {
  DT::datatable(df, rownames = FALSE, filter = "top", extensions = "Buttons",
                options = list(pageLength = page, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"),
                               language = list(search = "Search:")), ...)
}

status_badge <- function(status) {
  col <- STATUS_COLS[[status]] %||% "#999"
  htmltools::tags$span(class = "status-badge", style = sprintf("background:%s", col),
                       `aria-label` = paste("Status:", status), paste(STATUS_ICONS[[status]] %||% "", status))
}

ROLES <- c("Researcher" = "researcher", "Policymaker" = "policy", "Educator" = "educator",
           "Student" = "student", "General public" = "public")
ROLE_TABS <- list(
  researcher = c("home", "explorer", "compare", "lab", "spatial", "global", "policy", "scenarios", "data", "reference", "reports", "ai", "learn", "about"),
  policy = c("home", "explorer", "compare", "spatial", "global", "policy", "scenarios", "reference", "reports", "ai", "learn", "about"),
  educator = c("home", "explorer", "compare", "lab", "spatial", "global", "policy", "scenarios", "data", "reference", "reports", "ai", "learn", "about"),
  student = c("home", "explorer", "compare", "lab", "spatial", "global", "scenarios", "reference", "ai", "learn", "about"),
  public = c("home", "explorer", "compare", "spatial", "global", "reference", "ai", "learn", "about")
)
ALL_TABS <- ROLE_TABS$researcher
