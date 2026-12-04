#' Errata module
#'
#' When both a legacy and a corrected bundle are loaded, shows
#' `RegionSPC::compare_legacy()`: the summary of changed numbers, the
#' changed index values and growth rates, signals, register entries,
#' cross-national tests, Phase II rows and link readings, and a scatter
#' plot of legacy against corrected values.
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_errata_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 300,
      selectInput(ns("component"), tr("component", lang),
                  c("Summary" = "summary", "Index values and growth" =
                      "indices", "Signals" = "signals",
                    "Register" = "register", "Cross-national tests" =
                      "anova", "Phase II" = "mplpms", "Link readings" =
                      "link")),
      radioButtons(ns("level"), tr("level", lang), inline = TRUE,
                   c("All" = "all", "Regions" = "region",
                     "Countries" = "country")),
      checkboxInput(ns("changed"), "Changed items only", TRUE),
      tags$hr(),
      selectInput(ns("s_index"), "Scatter: index", character()),
      selectInput(ns("s_year"), "Scatter: profile", character()),
      downloadButton(ns("download"), tr("download_csv", lang))),
    uiOutput(ns("headline")),
    bslib::navset_card_tab(
      bslib::nav_panel(tr("table", lang), DT::DTOutput(ns("table"), fill = FALSE)),
      bslib::nav_panel("Legacy vs corrected",
                       plotOutput(ns("scatter"), height = "560px")))
  )
}

#' @rdname mod_errata_ui
#' @export
mod_errata_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    er <- reactive({
      bb <- state$bundles
      validate(need(!is.null(bb$legacy) && !is.null(bb$corrected),
                    tr("errata_needs", lang)))
      errata_compare(bb$legacy, bb$corrected)
    })
    observe({
      e <- tryCatch(er(), error = function(e) NULL)
      req(e)
      ix <- unique(e$indices$index)
      updateSelectInput(session, "s_index",
                        choices = stats::setNames(ix, index_label(ix)),
                        selected = if ("fgt0" %in% ix) "fgt0" else ix[1])
      yr <- unique(e$indices$year)
      updateSelectInput(session, "s_year", choices = yr,
                        selected = setdiff(yr, "growth")[length(setdiff(
                          yr, "growth"))])
    })
    output$headline <- renderUI({
      e <- er()
      s <- e$summary
      reg <- e$register
      txt <- paste0(
        paste0(s$component, ": ", s$changed, " of ", s$compared,
               " changed", collapse = "; "),
        if (!is.null(reg)) paste0(". Register: ", sum(reg$status == "kept"),
                                  " kept, ", sum(reg$status == "dropped"),
                                  " dropped, ", sum(reg$status == "added"),
                                  " added"),
        if (length(e$dropped)) paste0(". Legacy indices without a ",
                                      "counterpart: ",
                                      paste(e$dropped, collapse = ", ")),
        ".")
      .note(txt, "warning")
    })
    tab <- reactive({
      e <- er()
      d <- errata_table(e, input$component %||% "summary",
                        input$level %||% "all", isTRUE(input$changed))
      .need_part(d, input$component, lang)
    })
    output$table <- DT::renderDT(.dt(tab()))
    output$scatter <- renderPlot({
      e <- er()
      req(input$s_index, input$s_year)
      errata_scatter(e, input$s_index, input$s_year)
    })
    output$download <- .csv_download(tab, function()
      paste0("errata_", input$component))
  })
}
