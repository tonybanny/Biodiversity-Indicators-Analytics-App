# =============================================================================
# 40_mod_learn.R — teaching: tour, case studies, glossary, quiz, explainers
# =============================================================================

mod_learn_ui <- function(id) {
  ns <- NS(id)
  navset_card_tab(id = ns("tabs"),
    nav_panel("Start here", icon = icon("graduation-cap"),
      div(class = "p-3 learn-hero",
        h3("Learn biodiversity analytics by doing"),
        p("Follow the guided tour, open a case study that configures the platform for you, look up terms in the glossary, and test yourself with the quiz."),
        actionButton(ns("tour"), "Start the guided tour", icon = icon("route"), class = "btn-primary"),
        h5(class = "mt-4", "How to read the charts"),
        layout_columns(col_widths = c(3, 3, 3, 3),
          div(class = "legend-tile", span(class = "lt-mark obs"), strong("Observed"), p(class = "small", "Filled circle, solid line — from the cited source.")),
          div(class = "legend-tile", span(class = "lt-mark mod"), strong("Modelled"), p(class = "small", "Open diamond, dashed line — illustrative placeholder.")),
          div(class = "legend-tile", span(class = "lt-mark usr"), strong("User data"), p(class = "small", "Square marker — uploaded by a user.")),
          div(class = "legend-tile", span(class = "lt-mark imp"), strong("Gap-filled"), p(class = "small", "Hollow circle — interpolated, optional.")))
      )),
    nav_panel("Case studies", icon = icon("book-open-reader"),
      div(class = "case-grid p-2", lapply(CASE_STUDIES, function(cs) div(class = "case-card",
        span(class = "badge text-bg-light", cs$level), h5(cs$title), p(class = "small", cs$text),
        actionButton(ns(paste0("case_", cs$id)), "Open this analysis", icon = icon("arrow-right"), class = "btn-sm btn-outline-primary"))))),
    nav_panel("Glossary", icon = icon("spell-check"), DT::DTOutput(ns("glossary"))),
    nav_panel("Quiz", icon = icon("circle-question"),
      div(class = "p-2", p("Ten questions on indicators, frameworks and statistics. Your answers stay in your browser session."),
          lapply(seq_along(QUIZ), function(i) div(class = "quiz-q", radioButtons(ns(paste0("q", i)), paste0(i, ". ", QUIZ[[i]]$q), stats::setNames(seq_along(QUIZ[[i]]$options), QUIZ[[i]]$options), selected = character(0)))),
          actionButton(ns("check"), "Check my answers", icon = icon("check-double"), class = "btn-primary"), uiOutput(ns("score")))),
    nav_panel("Indicator explainers", icon = icon("lightbulb"),
      layout_columns(col_widths = c(3, 9), selectInput(ns("ex_theme"), "Theme", THEMES), uiOutput(ns("explainers"))))
  )
}

mod_learn_server <- function(id, P, state, goto) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$tour, session$sendCustomMessage("start-tour", TOUR_STEPS))
    for (cs in CASE_STUDIES) local({
      x <- cs
      observeEvent(input[[paste0("case_", x$id)]], {
        state$iso3 <- x$country; state$indicator <- x$indicator
        goto(x$module)
        showNotification(paste("Case study loaded:", x$title), type = "message")
      })
    })
    output$glossary <- DT::renderDT(DT::datatable(GLOSSARY, rownames = FALSE, colnames = c("Term", "Definition", "Category"), filter = "top",
                                                  options = list(pageLength = 12, autoWidth = TRUE)))
    output$score <- renderUI({
      req(input$check)
      isolate({
        res <- vapply(seq_along(QUIZ), function(i) identical(as.integer(input[[paste0("q", i)]] %||% 0), as.integer(QUIZ[[i]]$answer)), logical(1))
        div(class = "mt-3",
          div(class = paste("alert", if (mean(res) >= 0.7) "alert-success" else "alert-warning"), sprintf("Score: %d / %d", sum(res), length(res))),
          tags$ol(lapply(seq_along(QUIZ), function(i) tags$li(class = if (res[i]) "text-success" else "text-danger",
            if (res[i]) icon("check") else icon("xmark"), " ", strong(QUIZ[[i]]$options[QUIZ[[i]]$answer]), " — ", QUIZ[[i]]$why))))
      })
    })
    output$explainers <- renderUI({
      cat <- P()$catalogue; cat <- cat[cat$theme == input$ex_theme, ]
      div(class = "explainer-grid", lapply(seq_len(nrow(cat)), function(i) div(class = "explainer",
        h6(icon(THEME_ICONS[[cat$theme[i]]] %||% "leaf"), " ", cat$name[i]),
        p(class = "small mb-1", if (nzchar(cat$desc[i])) cat$desc[i] else paste0("Measured in ", cat$unit[i], ".")),
        div(class = "small text-muted", badge(cat$dpsir[i], "light"), if (!is.na(cat$sdg[i])) badge(paste("SDG", cat$sdg[i]), "light"),
            if (!is.na(cat$gbf[i])) badge(paste("GBF", gsub(";", ", ", cat$gbf[i])), "light"),
            badge(feed_label(cat[i, ]), if (feed_label(cat[i, ]) %in% c("Modelled", "Custom")) "warning" else "success")))))
    })
  })
}
