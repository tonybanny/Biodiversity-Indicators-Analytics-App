# =============================================================================
# 17_reports.R — report payloads, rendering, citations and bundled exports
#
# v18 had no reporting at all; the proposed snippets in the review used a
# pseudo-template syntax ({{if}} ... {{endif}}) that R Markdown cannot run,
# referenced params that were never passed, and hard-coded a fake reference
# docx. Here the app computes a *payload* (so the report matches what the user
# saw on screen) and renders a real parameterised R Markdown template.
# =============================================================================

REPORT_TYPES <- c("Full assessment" = "assessment", "Policy brief (2-4 pages)" = "brief")
REPORT_SECTIONS <- c(
  "Executive summary" = "summary", "Indicator scorecard" = "scorecard", "Trend analysis" = "trends",
  "Cross-country comparison" = "compare", "Global context & spatial patterns" = "global", "Maps" = "maps", "Policy timeline & impact" = "policy",
  "Projections" = "forecast", "Targets (GBF/SDG)" = "targets", "Options for action" = "options",
  "Methodology & limitations" = "methods", "Indicator reference metadata" = "reference",
  "Data sources & citations" = "sources", "Data appendix" = "appendix"
)

latex_available <- function() nzchar(Sys.which("xelatex")) || nzchar(Sys.which("pdflatex")) ||
  (has_pkg("tinytex") && isTRUE(tryCatch(tinytex::is_tinytex(), error = function(e) FALSE)))

pdf_font_ok <- function() {
  if (!nzchar(Sys.which("fc-list"))) return(FALSE)
  any(grepl("DejaVu Sans", suppressWarnings(system("fc-list", intern = TRUE)), fixed = TRUE))
}

report_formats <- function() {
  f <- c("HTML (interactive-ready, self-contained)" = "html", "Word (.docx)" = "docx")
  if (latex_available()) f <- c(f, "PDF" = "pdf")
  f
}

# ---- Data derivation (which series are real, which are modelled and how) ----------
data_derivation <- function(data, meta) {
  if (!nrow(data)) return(tibble::tibble())
  data |> dplyr::group_by(indicator_id) |>
    dplyr::summarise(real = paste(sort(unique(iso3_to_name(iso3[data_type != "modelled"]))), collapse = ", "),
                     modelled = paste(sort(unique(iso3_to_name(iso3[data_type == "modelled"]))), collapse = ", "),
                     datasets = paste(sort(unique(stats::na.omit(dataset_label(dataset[data_type != "modelled"])))), collapse = "; "),
                     .groups = "drop") |>
    dplyr::left_join(dplyr::select(meta, indicator_id = id, name, model_method), by = "indicator_id") |>
    dplyr::mutate(model_method = ifelse(nzchar(modelled), model_method, ""))
}

# ---- Citations ----------------------------------------------------------------
cite_sources <- function(cat_rows, accessed = Sys.Date()) {
  if (!nrow(cat_rows)) return(tibble::tibble())
  s <- cat_rows |> dplyr::group_by(source, url) |>
    dplyr::summarise(indicators = paste(sort(unique(name)), collapse = "; "), modelled = all(!has_api & !custom & !(in_library %in% TRUE)), .groups = "drop")
  yr <- format(accessed, "%Y")
  s$apa <- sprintf("%s (%s). %s [Data set]. %s%s Accessed %s.", s$source, yr, s$indicators,
                   ifelse(nzchar(s$url), paste0(s$url, ". "), ""),
                   ifelse(s$modelled, " No open data were available for this indicator; values come only from user uploads.", ""),
                   format(accessed, "%d %B %Y"))
  s$key <- make.unique(paste0(slugify(substr(s$source, 1, 25)), yr), sep = "_")
  s$bibtex <- sprintf("@misc{%s,\n  title = {%s},\n  author = {{%s}},\n  year = {%s},\n  howpublished = {\\url{%s}},\n  note = {Accessed %s}\n}",
                      s$key, s$indicators, s$source, yr, s$url, format(accessed, "%Y-%m-%d"))
  s$ris <- sprintf("TY  - DATA\nTI  - %s\nAU  - %s\nPY  - %s\nUR  - %s\nY2  - %s\nER  - ", s$indicators, s$source, yr, s$url, format(accessed, "%Y/%m/%d"))
  s
}

platform_citation <- function() {
  sprintf("%s (%s). Version %s. Interactive biodiversity indicator analytics, reporting and decision-support platform. Accessed %s.",
          APP_NAME, format(Sys.Date(), "%Y"), APP_VERSION, format(Sys.Date(), "%d %B %Y"))
}

# ---- Payload ----------------------------------------------------------------------
build_report_payload <- function(P, iso3s, ids, years, sections = unname(REPORT_SECTIONS), include_modelled = TRUE,
                                 trend_method = "loess", horizon = 10, narrative = NULL, branding = list(),
                                 report_type = "assessment", progress = NULL) {
  cat <- P$catalogue; view <- P$view
  ids <- intersect(ids, names(view$by_ind))
  step <- function(v, m) if (!is.null(progress)) progress(v, m)
  step(0.05, "Collecting data")
  data <- get_obs(view, ids, iso3s, years, include_modelled)
  data$country <- iso3_to_name(data$iso3)
  meta <- cat[match(ids, cat$id), ]

  step(0.2, "Computing trends")
  per <- lapply(ids, function(id) {
    m <- as.list(meta[meta$id == id, ])
    by_c <- lapply(iso3s, function(iso) {
      d <- data[data$indicator_id == id & data$iso3 == iso, ]
      if (!nrow(d)) return(NULL)
      s <- series_summary(d, m)
      fit <- if (nrow(d) >= 5) safely(fit_trend(d$year, d$value, trend_method, min_b = m$min_b, max_b = m$max_b)) else NULL
      list(iso3 = iso, country = iso3_to_name(iso), data = d, summary = s, fit = fit)
    })
    list(id = id, meta = m, countries = Filter(Negate(is.null), by_c))
  })
  per <- Filter(function(x) length(x$countries) > 0, per)

  score <- dplyr::bind_rows(lapply(per, function(p) dplyr::bind_rows(lapply(p$countries, function(cc) tibble::tibble(
    label = p$meta$name, id = p$id, theme = p$meta$theme, dpsir = p$meta$dpsir, country = cc$country,
    status = cc$summary$status, first_year = cc$summary$first_year, last_year = cc$summary$last_year,
    latest = cc$summary$last, change = cc$summary$pct_change, sen = cc$summary$sen, p_mk = cc$summary$mk_p,
    unit = p$meta$unit, data_type = paste(DATA_TYPE_LABELS[cc$summary$types], collapse = ", "), source = p$meta$source)))))

  step(0.4, "Policies and impact analysis")
  pol <- policies_for(policy_db(P$con), iso3s, years)
  its <- NULL
  if ("policy" %in% sections && nrow(pol) && length(per)) {
    nat <- pol[pol$scope != "Global", ]
    cand <- if (nrow(nat)) nat else pol
    cand <- cand[cand$year > min(years) + 3 & cand$year < max(years) - 1, ]
    if (nrow(cand)) {
      pv <- cand[ceiling(nrow(cand) / 2), ]
      p1 <- per[[1]]; cc <- p1$countries[[1]]
      its <- list(policy = pv, indicator = p1$meta, country = cc$country,
                  res = interrupted_ts(cc$data$year, cc$data$value, pv$year))
    }
  }

  step(0.55, "Projections")
  fcs <- list()
  if ("forecast" %in% sections) {
    for (p in utils::head(per, 4)) {
      cc <- p$countries[[1]]
      if (nrow(cc$data) >= 8) {
        fs <- safely(forecast_suite(cc$data$year, cc$data$value, horizon, c(80, 95), min_b = p$meta$min_b, max_b = p$meta$max_b))
        if (!is.null(fs) && is.null(fs$error)) fcs[[length(fcs) + 1]] <- list(meta = p$meta, country = cc$country, fs = fs)
      }
    }
  }

  step(0.7, "Targets")
  tg <- NULL
  if ("targets" %in% sections) {
    tl <- TARGET_LIBRARY[TARGET_LIBRARY$indicator_id %in% ids, ]
    tg <- dplyr::bind_rows(lapply(seq_len(nrow(tl)), function(i) {
      row <- tl[i, ]
      dplyr::bind_rows(lapply(iso3s, function(iso) {
        d <- data[data$indicator_id == row$indicator_id & data$iso3 == iso, ]
        if (nrow(d) < 3) return(NULL)
        tv <- resolve_target_value(row, d$year, d$value)
        a <- target_assess(d$year, d$value, tv, row$year, row$baseline_year, target_direction(row, cat$dir[cat$id == row$indicator_id]))
        if (is.null(a$target)) return(NULL)
        tibble::tibble(label = paste0(row$label, if (length(iso3s) > 1) paste0(" — ", iso3_to_name(iso)) else ""),
                       target = row$label, country = iso3_to_name(iso), status = a$status, progress = a$progress,
                       latest = a$latest, latest_year = a$latest_year, target_value = a$target, target_year = a$target_year,
                       required = a$required_rate, observed = a$observed_rate, eta = a$eta)
      }))
    }))
  }

  step(0.8, "Maps, narrative and citations")
  maps <- list()
  if ("maps" %in% sections && !is.null(WORLD_SF)) {
    for (p in utils::head(per, 2)) {
      # map every country in the data library, not just the report countries
      pn <- if (isTRUE(p$meta$scale == "national")) global_panel(P, p$id, years) else empty_obs()
      v <- if (nrow(pn)) {
        yl <- { cnt <- table(pn$year); yy <- as.integer(names(cnt)); max(yy[cnt >= 0.6 * max(cnt)]) }
        pn |> dplyr::filter(iso3 != "WLD", abs(year - yl) <= 3) |> dplyr::group_by(iso3) |>
          dplyr::slice_min(abs(year - yl), n = 1, with_ties = FALSE) |> dplyr::ungroup() |> dplyr::select(iso3, value, year, data_type)
      } else values_at_year(view, p$id, max(years), NULL, 3, include_modelled)
      if (nrow(v) >= 3) maps[[length(maps) + 1]] <- list(meta = p$meta, vals = v, year = max(v$year))
    }
  }
  glob <- if ("global" %in% sections) safely(global_context(P, vapply(per, `[[`, "", "id"), iso3s, years)) else NULL
  if (!is.null(glob$error)) glob <- NULL
  refmeta <- meta[meta$id %in% vapply(per, `[[`, "", "id"), ]
  nar <- narrative
  if (is.null(nar) || !nzchar(nar)) {
    nar <- paste(vapply(utils::head(per, 6), function(p) {
      ctx <- build_ai_context(view, cat, p$countries[[1]]$iso3, p$id, years, include_modelled)
      narrate_series(ctx)
    }, character(1)), collapse = "\n\n")
  }
  cites <- cite_sources(meta[meta$id %in% vapply(per, `[[`, "", "id"), ])
  prov <- dplyr::count(data, data_type)
  derivation <- data_derivation(data, meta)

  step(0.9, "Assembling")
  list(
    title = branding$title %||% paste("Biodiversity assessment:", paste(iso3_to_name(iso3s), collapse = ", ")),
    subtitle = branding$subtitle %||% sprintf("%d indicators · %d–%d", length(per), min(years), max(years)),
    author = branding$author %||% "", org = branding$org %||% "", accent = branding$accent %||% BRAND$forest,
    logo = branding$logo %||% NULL, report_type = report_type,
    countries = iso3_to_name(iso3s), iso3s = iso3s, years = years, sections = sections,
    include_modelled = include_modelled, trend_method = trend_method,
    per = per, scorecard = score, data = data, policies = pol, its = its, forecasts = fcs, targets = tg, maps = maps,
    narrative = nar, citations = cites, provenance = prov, derivation = derivation, global = glob, refmeta = refmeta,
    reference_note = sprintf("Indicator metadata from the Biodiversity Indicators Global Reference Database v1.0 (%d register entries).", nrow(REGISTER)),
    platform_citation = platform_citation(),
    generated = format(Sys.time(), "%d %B %Y, %H:%M"), version = APP_VERSION, contact = CONFIG$contact
  )
}

# ---- Rendering -------------------------------------------------------------------------
render_report <- function(payload, format = c("html", "docx", "pdf"), file = NULL) {
  format <- match.arg(format)
  if (!has_pkg("rmarkdown") || !rmarkdown::pandoc_available()) stop("Report rendering requires the 'rmarkdown' package and Pandoc.")
  if (format == "pdf" && !latex_available()) stop("PDF output needs a LaTeX installation (e.g. tinytex::install_tinytex()). Choose HTML or Word.")
  tpl <- if (payload$report_type == "brief") "policy_brief.Rmd" else "assessment.Rmd"
  src <- file.path(APP_ROOT, "reports", "templates", tpl)
  work <- file.path(CONFIG$report_dir, paste0("r_", format(Sys.time(), "%Y%m%d%H%M%S"), "_", sample.int(1e6, 1)))
  dir.create(work, recursive = TRUE, showWarnings = FALSE)
  file.copy(src, file.path(work, tpl))
  css <- file.path(APP_ROOT, "reports", "templates", "report.css")
  if (file.exists(css)) file.copy(css, file.path(work, "report.css"))
  fmt <- switch(format,
    html = rmarkdown::html_document(toc = TRUE, toc_float = TRUE, toc_depth = 2, number_sections = TRUE,
                                    self_contained = TRUE, theme = "flatly", css = if (file.exists(file.path(work, "report.css"))) "report.css" else NULL,
                                    fig_width = 8, fig_height = 4.6),
    docx = rmarkdown::word_document(toc = TRUE, toc_depth = 2, fig_width = 6.5, fig_height = 3.8),
    pdf = rmarkdown::pdf_document(toc = TRUE, toc_depth = 2, number_sections = TRUE,
                                  latex_engine = if (nzchar(Sys.which("xelatex"))) "xelatex" else "pdflatex",
                                  fig_width = 6.5, fig_height = 3.8, extra_dependencies = c("booktabs", "longtable", "float"),
                                  pandoc_args = c("-V", "geometry:margin=2.2cm", "-V", "colorlinks=true",
                                                  if (nzchar(Sys.which("xelatex")) && pdf_font_ok()) c("-V", "mainfont=DejaVu Sans"))))
  env <- new.env(parent = environment(build_report_payload))
  out <- rmarkdown::render(file.path(work, tpl), output_format = fmt, params = list(payload = payload),
                           envir = env, output_dir = work, intermediates_dir = work, quiet = TRUE)
  if (!is.null(file)) { file.copy(out, file, overwrite = TRUE); return(invisible(file)) }
  out
}

# ---- Figure pack & data package --------------------------------------------------------
export_figure_pack <- function(payload, zipfile) {
  dir <- file.path(CONFIG$report_dir, paste0("fig_", as.integer(Sys.time())))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  files <- character()
  for (p in payload$per) for (cc in p$countries) {
    f <- file.path(dir, sprintf("trend_%s_%s.png", p$id, cc$iso3))
    safely(save_gg(gg_trend(cc$data, p$meta, cc$country, cc$fit), f), label = "figure")
    if (file.exists(f)) files <- c(files, f)
  }
  if (nrow(payload$scorecard)) { f <- file.path(dir, "scorecard.png"); save_gg(gg_scorecard(payload$scorecard), f, height = max(3, 0.28 * nrow(payload$scorecard) + 1.5)); files <- c(files, f) }
  for (m in payload$maps) { f <- file.path(dir, sprintf("map_%s.png", m$meta$id)); safely(save_gg(gg_map(WORLD_SF, m$vals, m$meta, m$year, payload$iso3s), f, width = 9, height = 4.8)); if (file.exists(f)) files <- c(files, f) }
  for (fc in payload$forecasts) { f <- file.path(dir, sprintf("forecast_%s.png", fc$meta$id)); safely(save_gg(gg_forecast(fc$fs, fc$meta, fc$fs$best, fc$country), f)); if (file.exists(f)) files <- c(files, f) }
  if (!is.null(payload$targets) && nrow(payload$targets)) { f <- file.path(dir, "targets.png"); save_gg(gg_targets(payload$targets), f); files <- c(files, f) }
  if (nrow(payload$policies)) { f <- file.path(dir, "policy_timeline.png"); safely(save_gg(gg_timeline(payload$policies), f, height = max(3, 0.22 * nrow(payload$policies) + 1))); if (file.exists(f)) files <- c(files, f) }
  writeLines(c(payload$platform_citation, "", "Figures: 300 dpi PNG. Data sources:", payload$citations$apa), file.path(dir, "CITATION.txt"))
  files <- c(files, file.path(dir, "CITATION.txt"))
  zip::zipr(zipfile, files)
  invisible(zipfile)
}

export_data_package <- function(df, catalogue, zipfile, title = "Biodiversity indicators extract") {
  dir <- file.path(CONFIG$report_dir, paste0("dp_", as.integer(Sys.time())))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  df$country <- iso3_to_name(df$iso3)
  df$indicator <- catalogue$name[match(df$indicator_id, catalogue$id)]
  df$unit <- catalogue$unit[match(df$indicator_id, catalogue$id)]
  df <- df[, c("country", "iso3", "subunit", "indicator_id", "indicator", "unit", "year", "value", "lower", "upper", "data_type", "source", "dataset", "retrieved")]
  readr::write_csv(df, file.path(dir, "data.csv"), na = "")
  meta <- catalogue[catalogue$id %in% df$indicator_id, ]
  readr::write_csv(meta[, c("id", "name", "theme", "macro", "dpsir", "unit", "dir", "min_b", "max_b", "source", "url", "wdi", "sdg_series", "gbf", "sdg", "desc")],
                   file.path(dir, "indicators.csv"), na = "")
  cites <- cite_sources(meta)
  writeLines(cites$bibtex, file.path(dir, "citations.bib"))
  writeLines(cites$ris, file.path(dir, "citations.ris"))
  dp <- list(
    profile = "tabular-data-package", name = slugify(title), title = title, created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
    licenses = list(list(name = "Mixed", title = "Each source retains its licence; see sources")),
    sources = lapply(seq_len(nrow(cites)), function(i) list(title = cites$source[i], path = cites$url[i])),
    resources = list(
      list(name = "data", path = "data.csv", format = "csv", schema = list(fields = list(
        list(name = "country", type = "string"), list(name = "iso3", type = "string"), list(name = "subunit", type = "string"),
        list(name = "indicator_id", type = "string"), list(name = "indicator", type = "string"), list(name = "unit", type = "string"),
        list(name = "year", type = "integer"), list(name = "value", type = "number"), list(name = "lower", type = "number"),
        list(name = "upper", type = "number"),
        list(name = "data_type", type = "string", constraints = list(enum = c("observed", "modelled", "user", "imputed"))),
        list(name = "source", type = "string"), list(name = "dataset", type = "string"), list(name = "retrieved", type = "string")))),
      list(name = "indicators", path = "indicators.csv", format = "csv")))
  jsonlite::write_json(dp, file.path(dir, "datapackage.json"), auto_unbox = TRUE, pretty = TRUE)
  writeLines(c(paste("#", title), "", platform_citation(), "",
               "Files: data.csv (long format), indicators.csv (metadata), datapackage.json (Frictionless Data descriptor),",
               "citations.bib / citations.ris (reference-manager imports).", "",
               "IMPORTANT: rows with data_type = 'modelled' are illustrative placeholders generated by the platform and must not be cited as observations."),
             file.path(dir, "README.md"))
  zip::zipr(zipfile, list.files(dir, full.names = TRUE))
  invisible(zipfile)
}

# Reproducible R code for the current Explorer view (teaching / research)
reproducible_code <- function(iso3, id, years, method, meta) {
  sprintf(
'# Reproduce this analysis — %s, %s (%d-%d)
# Exported from %s v%s on %s
# Option A: inside the platform repository
source("bootstrap.R"); P <- init_platform()
d <- get_obs(P$view, "%s", "%s", %d:%d)
s <- series_summary(d, ind_meta(P$catalogue, "%s")); str(s)
fit <- fit_trend(d$year, d$value, method = "%s", min_b = %s, max_b = %s)
fc  <- forecast_suite(d$year, d$value, horizon = 10, min_b = %s, max_b = %s)
fc$accuracy

# Option B: stand-alone with the exported CSV (Explorer -> Data -> Download)
# library(readr); library(mgcv); library(forecast)
# d <- read_csv("explorer_data.csv")
# m <- gam(value ~ s(year, k = min(10, nrow(d) - 2)), data = d, method = "REML"); summary(m)
# auto.arima(ts(d$value, start = min(d$year)))
', meta$name, iso3_to_name(iso3), min(years), max(years), APP_NAME, APP_VERSION, Sys.Date(),
    id, iso3, min(years), max(years), id, method, meta$min_b, meta$max_b, meta$min_b, meta$max_b)
}
