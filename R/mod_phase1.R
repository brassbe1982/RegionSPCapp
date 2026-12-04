#' Phase I charts module
#'
#' Leaflet maps of an index by profile (level or growth), at region or
#' nation level, with the centre line and the flagged units outlined by the
#' rules of the article (S2/S3) or by the calibrated rules (S2*/S3*);
#' control and funnel charts; the table of values and flags. When both a
#' legacy and a corrected bundle are loaded, a toggle switches between
#' them (the index is matched across the two namings).
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_phase1_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 310,
      uiOutput(ns("mode_ui")),
      radioButtons(ns("level"), tr("level", lang), inline = TRUE,
                   choices = stats::setNames(c("region", "country"),
                                             tr(c("region", "country"),
                                                lang))),
      selectInput(ns("index"), tr("index", lang), choices = character()),
      selectInput(ns("profile"), tr("profile", lang), choices = character()),
      radioButtons(ns("overlay"), tr("overlay", lang),
                   choices = stats::setNames(
                     c("rule", "calibrated", "none"),
                     tr(c("overlay_rule", "overlay_cal", "overlay_none"),
                        lang))),
      uiOutput(ns("centre"))),
    bslib::navset_card_tab(
      id = ns("panels"),
      bslib::nav_panel(tr("map", lang), value = "map",
                       leaflet::leafletOutput(ns("map"), height = "560px")),
      bslib::nav_panel(tr("control_chart", lang), value = "chart",
                       plotOutput(ns("chart"), height = "700px")),
      bslib::nav_panel(tr("funnel", lang), value = "funnel",
                       plotOutput(ns("funnel"), height = "560px")),
      bslib::nav_panel(tr("table", lang), value = "table",
                       DT::DTOutput(ns("table"), fill = FALSE),
                       downloadButton(ns("download"),
                                      tr("download_csv", lang))),
      bslib::nav_panel("Flag counts", value = "counts",
                       DT::DTOutput(ns("counts"), fill = FALSE)))
  )
}

#' @rdname mod_phase1_ui
#' @export
mod_phase1_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    bundle <- reactive(.need_bundle(state, mode, lang))

    # keep the index across modes and levels
    observe({
      m <- mode()
      req(m)
      b <- state$bundles[[m]]
      ch <- index_choices(b, input$level %||% "region")
      cur <- isolate(input$index)
      sel <- .match_index(cur, m)
      if (is.null(sel) || is.na(sel) || !sel %in% ch)
        sel <- if (!length(ch)) NULL else
          unname(c(intersect(c("fgt0", "foster1"), ch), ch)[1])
      updateSelectInput(session, "index", choices = ch, selected = sel)
      pc <- profile_choices(b)
      cp <- isolate(input$profile)
      updateSelectInput(session, "profile", choices = pc,
                        selected = if (!is.null(cp) && cp %in% pc) cp else
                          utils::tail(setdiff(pc, "change"), 1))
    })
    sel <- reactive({
      b <- bundle()
      lev <- input$level %||% "region"
      ch <- index_choices(b, lev)
      validate(need(length(ch), paste(tr("no_component", lang),
                                      paste(lev, "signals"))))
      validate(need(input$index %in% ch && nzchar(input$profile %||% ""),
                    "Choose an index and a profile."))
      list(b = b, index = input$index, profile = input$profile, level = lev)
    })
    output$centre <- renderUI({
      s <- sel()
      ct <- phase1_centre(s$b, s$index, s$profile, s$level)
      cal <- isTRUE(attr(s$b$signals[[s$level]], "calibrated"))
      tagList(
        p(tags$b(tr("centre_line", lang), ": "),
          if (identical(s$profile, "change")) "0 (growth)" else
            formatC(ct, digits = 4, format = "fg")),
        if (!cal && identical(input$overlay, "calibrated"))
          .note("This bundle has no calibrated flags (legacy computation).",
                "warning"))
    })
    output$map <- leaflet::renderLeaflet({
      s <- sel()
      validate(need(!is.null(s$b$geometry), paste(tr("no_component", lang),
                                                  "geometry")))
      phase1_leaflet(s$b, s$index, s$profile, s$level, input$overlay)
    })
    output$chart <- renderPlot({
      s <- sel()
      RegionSPC::plot_control_chart(s$b$signals[[s$level]], s$index,
                                    s$profile)
    })
    output$funnel <- renderPlot({
      s <- sel()
      validate(need(s$level == "region",
                    "Funnel plots are drawn for regions."))
      validate(need(!identical(s$profile, "change"),
                    "Funnel plots are drawn for the levels of one profile."))
      tab <- .need_part(s$b$indices$region, "indices", lang)
      RegionSPC::plot_funnel(tab, s$index, as.integer(s$profile))
    })
    tab <- reactive({
      s <- sel()
      phase1_table(s$b, s$index, s$profile, s$level)
    })
    output$table <- DT::renderDT(.dt(tab()))
    output$download <- .csv_download(tab, function()
      paste0("phase1_", input$index, "_", input$profile, "_", input$level))
    output$counts <- DT::renderDT({
      s <- sel()
      .dt(flag_counts(s$b, s$level), page = 25)
    })
  })
}
