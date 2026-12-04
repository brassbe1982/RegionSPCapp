#' Reports module
#'
#' Renders the Quarto reports of RegionSPC (`RegionSPC::render_report()`):
#' type, language (English or French), format, country and region, then a
#' download. When Quarto is missing, the tab says so and the render button
#' is disabled.
#'
#' @inheritParams mod_data_ui
#' @param quarto The Quarto status, as returned by [quarto_status()].
#' @return A UI definition / a module server.
#' @export
mod_reports_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 330,
      uiOutput(ns("mode_ui")),
      selectInput(ns("type"), tr("report_type", lang), .report_types),
      radioButtons(ns("lang"), tr("language", lang), inline = TRUE,
                   c("English" = "en", "Fran\u00e7ais" = "fr"),
                   selected = lang),
      radioButtons(ns("format"), tr("format", lang), inline = TRUE,
                   c("HTML" = "html", "Word" = "docx", "PDF" = "pdf")),
      conditionalPanel(
        "input.type == 'national' || input.type == 'regional_brief'",
        ns = ns,
        selectInput(ns("country"), tr("country", lang), character())),
      conditionalPanel(
        "input.type == 'regional_brief'", ns = ns,
        selectInput(ns("region"), tr("region", lang), character())),
      actionButton(ns("render"), tr("render", lang), class = "btn-primary"),
      uiOutput(ns("download_ui"))),
    uiOutput(ns("quarto")),
    bslib::card(bslib::card_header("Report"), uiOutput(ns("message")),
                tableOutput(ns("history")))
  )
}

#' @rdname mod_reports_ui
#' @export
mod_reports_server <- function(id, state, lang = "en",
                               quarto = quarto_status()) {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    rv <- reactiveValues(file = NULL, message = "", history = NULL)
    output$quarto <- renderUI({
      if (!isTRUE(quarto$available))
        .note(paste(tr("quarto_missing", lang), quarto$message), "danger")
      else .note(quarto$message, "success")
    })
    observe({
      if (!isTRUE(quarto$available))
        updateActionButton(session, "render", disabled = TRUE)
    })
    observe({
      m <- mode()
      req(m)
      b <- state$bundles[[m]]
      updateSelectInput(session, "country", choices = bundle_countries(b))
    })
    observe({
      m <- mode()
      req(m)
      updateSelectInput(session, "region",
                        choices = bundle_regions(state$bundles[[m]],
                                                 input$country))
    })
    observeEvent(input$render, {
      m <- mode()
      if (is.null(m)) {
        rv$message <- tr("no_bundle", lang)
        return()
      }
      ty <- input$type
      why <- report_check(ty, state$bundles, m,
                          if (ty %in% c("national", "regional_brief"))
                            input$country %||% "" else "",
                          if (ty == "regional_brief") input$region %||% ""
                          else "")
      if (nzchar(why)) {
        rv$message <- why
        return()
      }
      if (!isTRUE(quarto$available)) {
        rv$message <- tr("quarto_missing", lang)
        return()
      }
      rv$message <- "Rendering..."
      f <- withProgress(message = "Rendering the report with Quarto", {
        tryCatch(make_report(
          ty, state$bundles, m, lang = input$lang, format = input$format,
          country = if (ty %in% c("national", "regional_brief"))
            input$country else "",
          region = if (ty == "regional_brief") input$region else ""),
          error = function(e) e)
      })
      if (inherits(f, "error")) {
        rv$file <- NULL
        rv$message <- paste("Rendering failed:", conditionMessage(f))
      } else {
        rv$file <- as.character(f)
        rv$message <- sprintf("Rendered %s in %.0f s.", basename(f),
                              attr(f, "seconds") %||% NA)
        rv$history <- rbind(rv$history, data.frame(
          file = basename(f), type = ty, language = input$lang,
          format = input$format, seconds = round(attr(f, "seconds") %||%
                                                   NA)))
      }
    })
    output$message <- renderUI({
      if (!nzchar(rv$message)) return(NULL)
      .note(rv$message, if (is.null(rv$file)) "warning" else "success")
    })
    output$history <- renderTable(rv$history)
    output$download_ui <- renderUI({
      req(rv$file)
      downloadButton(session$ns("download"), tr("download", lang),
                     class = "btn-success")
    })
    output$download <- downloadHandler(
      filename = function() basename(rv$file),
      content = function(file) file.copy(rv$file, file, overwrite = TRUE))
  })
}
