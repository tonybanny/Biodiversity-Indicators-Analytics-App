# =============================================================================
# 34_mod_spatial.R — maps: choropleth (any indicator), time animation,
# bivariate maps, data-driven hotspots (Gi*) and user-uploaded layers.
# The base map is drawn once; layers are swapped with leafletProxy.
# =============================================================================

mod_spatial_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(width = 320, title = "Map controls",
      radioButtons(ns("mode"), "Map type", c("Choropleth" = "choro", "Bivariate (2 indicators)" = "bivar", "Hotspots (Gi*)" = "hot")),
      pick(ns("ind"), "Indicator", NULL),
      conditionalPanel(sprintf("input['%s'] == 'bivar'", ns("mode")), pick(ns("ind2"), "Second indicator (vertical axis)", NULL)),
      sliderInput(ns("year"), "Year", CONFIG$year_min, CONFIG$year_max, CONFIG$year_max - 1, 1, sep = "",
                  animate = animationOptions(interval = 1400, loop = FALSE)),
      conditionalPanel(sprintf("input['%s'] == 'choro'", ns("mode")),
        selectInput(ns("classes"), "Classification", c("Quantiles" = "quantile", "Equal intervals" = "equal", "Pretty breaks" = "pretty", "Standard deviations" = "sd", "Continuous" = "continuous")),
        sliderInput(ns("n"), "Classes", 3, 9, 5, 1),
        selectInput(ns("palette"), "Palette", c("Viridis" = "viridis", "Cividis (CVD-optimised)" = "cividis", "Magma" = "magma", "Yellow-Green-Blue" = "YlGnBu", "Red-Yellow-Blue" = "RdYlBu"))),
      conditionalPanel(sprintf("input['%s'] == 'hot'", ns("mode")),
        p(class = "small text-muted", "Composite risk = mean percentile of Pressure indicators + (1 − mean percentile of State indicators). Gi* tests whether high-risk countries cluster among their 5 nearest neighbours.")),
      selectInput(ns("zoom"), "Zoom to", names(REGION_VIEWS)),
      checkboxInput(ns("ci_ref"), "Show CI biodiversity-hotspot labels (reference)", FALSE),
      uiOutput(ns("layers_ui")),
      p(class = "small text-muted mt-2", icon("keyboard"), " Map supports keyboard: Tab to focus, arrows to pan, +/− to zoom.")
    ),
    uiOutput(ns("kpis")),
    card(full_screen = TRUE, class = "map-card", card_body(padding = 0, spin(leafletOutput(ns("map"), height = "620px")))),
    uiOutput(ns("legend_extra")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Regional statistics"), card_body(DT::DTOutput(ns("regions")))),
      card(card_header("Country values"), card_body(DT::DTOutput(ns("values")))))
  )
}

mod_spatial_server <- function(id, P, state) {
  moduleServer(id, function(input, output, session) {
    world <- WORLD_SF
    observe({
      p <- P(); ch <- indicator_choices(p$catalogue, "theme", intersect(p$catalogue$id[p$catalogue$scale == "national"], names(p$view$by_ind)))
      updateSelectizeInput(session, "ind", choices = ch, selected = isolate(state$indicator))
      updateSelectizeInput(session, "ind2", choices = ch, selected = "pm25")
    }) |> bindEvent(state$data_version)

    output$layers_ui <- renderUI({
      state$data_version
      L <- DBI::dbGetQuery(P()$con, "SELECT layer, name FROM spatial_layers")
      if (!nrow(L)) return(p(class = "small text-muted", icon("layer-group"), " Upload GeoJSON/Shapefile/GeoPackage in the Data Hub to overlay your own layers."))
      checkboxGroupInput(session$ns("user_layers"), "Your layers", stats::setNames(L$layer, L$name))
    })

    meta <- reactive({ req(input$ind); ind_meta(P()$catalogue, input$ind) })
    vals <- reactive({ req(input$ind); values_at_year(P()$view, input$ind, input$year, NULL, 3, state$include_modelled) |> dplyr::filter(iso3 != "WLD") })
    vals2 <- reactive({ req(input$ind2); values_at_year(P()$view, input$ind2, input$year, NULL, 3, state$include_modelled) |> dplyr::filter(iso3 != "WLD") })
    hot <- reactive({ p <- P(); hotspot_analysis(p$view, p$catalogue, input$year, setdiff(p$iso3s, "WLD"), include_modelled = state$include_modelled) })

    output$map <- renderLeaflet({
      req(!is.null(world))
      leaflet(options = leafletOptions(worldCopyJump = TRUE, minZoom = 1.5, keyboard = TRUE, zoomControl = TRUE)) |>
        addProviderTiles(providers$CartoDB.Positron, group = "Light", options = providerTileOptions(noWrap = FALSE)) |>
        addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") |>
        addProviderTiles(providers$CartoDB.DarkMatter, group = "Dark") |>
        addLayersControl(baseGroups = c("Light", "Satellite", "Dark"), overlayGroups = c("Indicator", "Reference hotspots", "Your layers"),
                         options = layersControlOptions(collapsed = TRUE)) |>
        addScaleBar(position = "bottomleft") |>
        setView(10, 20, 2)
    })

    map_ready <- reactiveVal(FALSE)
    observeEvent(input$map_zoom, map_ready(TRUE), once = TRUE)

    observeEvent(input$zoom, { v <- REGION_VIEWS[[input$zoom]]; leafletProxy("map") |> setView(v[["lng"]], v[["lat"]], v[["zoom"]]) }, ignoreInit = TRUE)

    observe({
      req(!is.null(world), map_ready())
      m <- meta(); prx <- leafletProxy("map") |> clearGroup("Indicator") |> removeControl("legend")
      if (input$mode == "choro") {
        v <- vals(); req(nrow(v) > 0)
        w <- dplyr::left_join(world, v, by = "iso3")
        pal <- map_palette(v$value, if (m$dir == 0) 1 else m$dir, input$palette, input$classes, input$n)
        lab <- sprintf("<b>%s</b><br>%s: %s %s<br><span style='color:#666'>%s%s</span>", w$name, m$name, fmt_num(w$value, 3), m$unit,
                       ifelse(is.na(w$year), "no data", paste("year", w$year)), ifelse(w$data_type %in% "modelled", " · modelled", ""))
        prx |> addPolygons(data = w, group = "Indicator", fillColor = ~pal(value), fillOpacity = ~ifelse(is.na(value), 0.25, 0.85),
                           color = "#ffffff", weight = 0.6, label = lapply(lab, htmltools::HTML),
                           highlightOptions = highlightOptions(weight = 2.5, color = BRAND$ink, bringToFront = TRUE),
                           labelOptions = labelOptions(textsize = "13px", direction = "auto")) |>
          addLegend(pal = pal, values = v$value, title = htmltools::HTML(paste0(stringr::str_wrap(m$name, 22), "<br><small>", m$unit, "</small>")),
                    position = "bottomright", layerId = "legend", opacity = 0.9,
                    labFormat = labelFormat(transform = identity, big.mark = ","))
      } else if (input$mode == "bivar") {
        v1 <- vals(); v2 <- vals2(); req(nrow(v1) > 0, nrow(v2) > 0)
        j <- dplyr::inner_join(v1[, c("iso3", "value")], v2[, c("iso3", "value")], by = "iso3", suffix = c("1", "2"))
        j$cls <- bivariate_classes(j$value1, j$value2)
        w <- dplyr::left_join(world, j, by = "iso3")
        m2 <- ind_meta(P()$catalogue, input$ind2)
        lab <- sprintf("<b>%s</b><br>%s: %s<br>%s: %s", w$name, m$name, fmt_num(w$value1, 3), m2$name, fmt_num(w$value2, 3))
        prx |> addPolygons(data = w, group = "Indicator", fillColor = ifelse(is.na(w$cls), "#f0f0f0", BIVAR_PAL[w$cls]), fillOpacity = 0.9,
                           color = "#fff", weight = 0.6, label = lapply(lab, htmltools::HTML),
                           highlightOptions = highlightOptions(weight = 2.5, color = BRAND$ink, bringToFront = TRUE)) |>
          addControl(htmltools::HTML(bivariate_legend_html(m$name, m2$name)), position = "bottomright", layerId = "legend")
      } else {
        h <- hot(); req(!is.null(h), nrow(h) > 0)
        w <- dplyr::left_join(world, h[, c("iso3", "risk", "gi_z", "class", "score_state", "score_pressure")], by = "iso3")
        cols <- ifelse(is.na(w$class), "#eeeeee", HOTSPOT_COLS[as.character(w$class)])
        lab <- sprintf("<b>%s</b><br>Composite risk: %s<br>Gi* z = %s → %s<br>State percentile %s · Pressure percentile %s",
                       w$name, fmt_num(w$risk, 2), fmt_num(w$gi_z, 2), w$class, round(w$score_state * 100), round(w$score_pressure * 100))
        prx |> addPolygons(data = w, group = "Indicator", fillColor = cols, fillOpacity = 0.85, color = "#999", weight = 0.5,
                           label = lapply(lab, htmltools::HTML), highlightOptions = highlightOptions(weight = 2.5, color = BRAND$ink, bringToFront = TRUE)) |>
          addLegend(colors = unname(HOTSPOT_COLS), labels = names(HOTSPOT_COLS), title = "Getis-Ord Gi*", position = "bottomright", layerId = "legend", opacity = 0.9)
      }
    })

    observe({
      req(map_ready())
      prx <- leafletProxy("map") |> clearGroup("Reference hotspots")
      if (isTRUE(input$ci_ref)) prx |> addLabelOnlyMarkers(data = CI_HOTSPOTS_REF, ~lon, ~lat, label = ~name, group = "Reference hotspots",
                                                           labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, style = list("color" = BRAND$plum, "font-weight" = "600", "font-size" = "11px", "text-shadow" = "0 0 3px #fff")))
    })
    observe({
      req(map_ready())
      prx <- leafletProxy("map") |> clearGroup("Your layers")
      for (lyr in input$user_layers) {
        gj <- DBI::dbGetQuery(P()$con, "SELECT geojson FROM spatial_layers WHERE layer = ?", params = list(lyr))$geojson
        if (length(gj)) prx <- prx |> addGeoJSON(gj, group = "Your layers", color = BRAND$coral, weight = 1.5, fillOpacity = 0.25)
      }
    })

    output$kpis <- renderUI({
      if (input$mode == "hot") {
        h <- hot(); if (is.null(h)) return(NULL)
        hs <- h$name[grepl("Hotspot", h$class)]; cs <- h$name[grepl("Coldspot", h$class)]
        return(layout_columns(col_widths = c(4, 4, 4),
          kpi("Countries assessed", nrow(h), sprintf("%d state · pressure indicators", max(h$n_ind_state)), "earth-americas", "primary"),
          kpi("Significant hotspots", length(hs), paste(utils::head(hs, 4), collapse = ", "), "fire", "danger"),
          kpi("Significant coldspots", length(cs), paste(utils::head(cs, 4), collapse = ", "), "snowflake", "info")))
      }
      v <- vals(); m <- meta(); req(nrow(v) > 0)
      o <- if (isTRUE(m$dir < 0)) order(v$value) else order(-v$value)
      layout_columns(col_widths = c(3, 3, 3, 3),
        kpi("Countries with data", nrow(v), sprintf("values from %d–%d", min(v$year), max(v$year)), "earth-americas", "primary"),
        kpi("Median", fmt_num(stats::median(v$value), 3), m$unit, "chart-simple", "info"),
        kpi(if (m$dir == 0) "Highest" else "Best", iso3_to_name(v$iso3[o[1]]), fmt_num(v$value[o[1]], 3), "trophy", "success"),
        kpi(if (m$dir == 0) "Lowest" else "Needs most attention", iso3_to_name(v$iso3[o[length(o)]]), fmt_num(v$value[o[length(o)]], 3), "triangle-exclamation", "warning"))
    })

    output$regions <- DT::renderDT({
      v <- if (input$mode == "hot") { h <- hot(); req(!is.null(h)); dplyr::transmute(h, iso3, value = risk) } else vals()
      req(nrow(v) > 0)
      tab <- v |> dplyr::mutate(Region = iso3_to_region(iso3)) |> dplyr::group_by(Region) |>
        dplyr::summarise(Countries = dplyr::n(), Mean = mean(value), Median = stats::median(value), Min = min(value), Max = max(value),
                         `Std dev` = stats::sd(value), .groups = "drop") |> dplyr::arrange(dplyr::desc(Mean))
      DT::datatable(tab, rownames = FALSE, options = list(dom = "t", pageLength = 20)) |> DT::formatSignif(c("Mean", "Median", "Min", "Max", "Std dev"), 3)
    })
    output$values <- DT::renderDT({
      if (input$mode == "hot") {
        h <- hot(); req(!is.null(h))
        tab <- h |> dplyr::transmute(Country = name, Risk = risk, `Gi* z` = gi_z, Class = as.character(class)) |> dplyr::arrange(dplyr::desc(`Gi* z`))
        return(DT::datatable(tab, rownames = FALSE, options = list(pageLength = 10)) |> DT::formatRound(c("Risk", "Gi* z"), 2))
      }
      v <- vals(); req(nrow(v) > 0)
      tab <- v |> dplyr::transmute(Country = iso3_to_name(iso3), Value = value, Year = year, Type = DATA_TYPE_LABELS[data_type]) |> dplyr::arrange(dplyr::desc(Value))
      DT::datatable(tab, rownames = FALSE, extensions = "Buttons", options = list(pageLength = 10, dom = "Bfrtip", buttons = c("csv", "excel"))) |> DT::formatSignif("Value", 4)
    })
  })
}
