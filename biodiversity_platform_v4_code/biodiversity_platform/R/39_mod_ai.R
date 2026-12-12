# =============================================================================
# 39_mod_ai.R — AI assistant (chat grounded in the current selection)
# =============================================================================

AI_QUICK <- c(
  "Explain this trend in plain language" = "Explain the trend of this indicator in plain language for a non-specialist.",
  "What does this indicator measure?" = "What is this indicator, how is it measured and what are its limitations?",
  "How does this country compare?" = "How does this country compare with others on this indicator?",
  "Which policy options could help?" = "What evidence-based policy options could improve this indicator? Link them to GBF targets.",
  "Is the trend statistically robust?" = "Is the trend statistically robust? Explain the Mann-Kendall result and the data caveats.",
  "Suggest related analyses" = "Which related indicators and analyses in the platform should I look at next, and why?"
)

mod_ai_ui <- function(id) {
  ns <- NS(id)
  layout_columns(col_widths = c(8, 4),
    card(class = "chat-card", full_screen = TRUE,
      card_header(class = "d-flex justify-content-between align-items-center",
        span(icon("wand-magic-sparkles"), " AI analysis assistant"), uiOutput(ns("provider"), inline = TRUE)),
      card_body(class = "chat-body", uiOutput(ns("chat"))),
      card_footer(
        div(class = "chat-input",
          textAreaInput(ns("q"), NULL, placeholder = "Ask about the data you are viewing…  (Ctrl+Enter to send)", rows = 2, width = "100%"),
          actionButton(ns("send"), icon("paper-plane"), class = "btn-primary", `aria-label` = "Send question")),
        div(class = "d-flex gap-2 mt-2 flex-wrap",
          actionButton(ns("to_report"), "Add last answer to report", icon = icon("file-circle-plus"), class = "btn-sm btn-outline-secondary"),
          actionButton(ns("clear"), "Clear chat", icon = icon("broom"), class = "btn-sm btn-outline-secondary")))),
    div(
      card(card_header(icon("crosshairs"), " Context sent to the assistant"), card_body(uiOutput(ns("ctx")),
        p(class = "small text-muted mt-2", "Only summary statistics and metadata of the current Explorer selection are shared — never raw uploads."))),
      card(card_header(icon("bolt"), " Quick questions"), card_body(
        lapply(seq_along(AI_QUICK), function(i) actionButton(ns(paste0("quick_", i)), names(AI_QUICK)[i], class = "btn-sm btn-outline-primary w-100 mb-1 text-start")))),
      card(card_header(icon("gears"), " Configure"), card_body(p(class = "small mb-0",
        "Set ", code("ANTHROPIC_API_KEY"), " (or ", code("OPENAI_API_KEY"), " / ", code("BIODIV_OPENAI_BASE_URL"), " for a local OpenAI-compatible model such as Ollama) before starting the app. Without a key, the offline insight engine answers using the platform's statistics.")))
    )
  )
}

mod_ai_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    msgs <- reactiveVal(list())
    ctx <- reactive({
      req(state$iso3, state$indicator)
      iso <- if (isTRUE(ind_meta(P()$catalogue, state$indicator)$scale == "global")) "WLD" else state$iso3
      build_ai_context(P()$view, P()$catalogue, iso, state$indicator, state$years %||% range(year_seq()), state$include_modelled)
    })
    output$provider <- renderUI(span(class = paste("badge", if (ai_provider() == "offline") "text-bg-secondary" else "text-bg-success"), ai_provider_label()))
    output$ctx <- renderUI({
      cx <- ctx()
      tags$dl(class = "row small mb-0",
        tags$dt(class = "col-5", "Country"), tags$dd(class = "col-7", cx$country),
        tags$dt(class = "col-5", "Indicator"), tags$dd(class = "col-7", cx$indicator),
        tags$dt(class = "col-5", "Period"), tags$dd(class = "col-7", cx$period %||% "—"),
        tags$dt(class = "col-5", "Status"), tags$dd(class = "col-7", status_badge(cx$status %||% "Insufficient data")),
        tags$dt(class = "col-5", "Data"), tags$dd(class = "col-7", data_type_badge(cx$data_types)))
    })

    ask <- function(q) {
      q <- trimws(q); if (!nzchar(q)) return()
      hist <- msgs()
      msgs(c(hist, list(list(role = "user", content = q))))
      api_hist <- lapply(utils::tail(hist, 8), function(m) list(role = m$role, content = m$content))
      r <- withProgress(message = "Thinking…", ai_answer(q, ctx(), api_hist, P()$catalogue))
      msgs(c(msgs(), list(list(role = "assistant", content = r$text, provider = r$provider))))
      store_log_history(P()$con, session$token, "ai", "question", list(q = substr(q, 1, 200), provider = r$provider))
      updateTextAreaInput(session, "q", value = "")
    }
    observeEvent(input$send, ask(input$q))
    for (i in seq_along(AI_QUICK)) local({ k <- i; observeEvent(input[[paste0("quick_", k)]], ask(AI_QUICK[[k]])) })
    observeEvent(input$clear, msgs(list()))
    observeEvent(input$to_report, {
      a <- Filter(function(m) m$role == "assistant", msgs())
      if (!length(a)) return()
      state$ai_notes <- c(state$ai_notes, a[[length(a)]]$content)
      showNotification("Saved — it will be included in the next report's narrative.", type = "message")
    })

    output$chat <- renderUI({
      m <- msgs()
      if (!length(m)) return(div(class = "chat-empty", icon("comments", class = "fa-2x"),
        p("Ask anything about ", strong(ctx()$indicator), " in ", strong(ctx()$country), " — or use a quick question."),
        p(class = "small text-muted", "Answers are grounded in the platform's statistics, flag modelled data, and distinguish correlation from causation.")))
      div(class = "chat-log", role = "log", `aria-live` = "polite",
          lapply(m, function(x) div(class = paste("msg", x$role),
            div(class = "bubble", if (x$role == "assistant") md_to_html(x$content) else x$content),
            if (!is.null(x$provider)) div(class = "msg-meta", x$provider))),
          tags$script("var c=document.querySelector('.chat-body'); if(c){c.scrollTop=c.scrollHeight;}"))
    })
  })
}
