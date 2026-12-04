#' Register module
#'
#' The register of flagged regions (Table 9 of the article), by the rules
#' of the article or by the calibrated rules, with a priority and country
#' filter, a chart and a CSV export.
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_register_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 300,
      uiOutput(ns("mode_ui")),
      radioButtons(ns("which"), tr("register_kind", lang),
                   choices = stats::setNames(c("rule", "calibrated"),
                                             tr(c("reg_rule", "reg_cal"),
                                                lang))),
      checkboxGroupInput(ns("priority"), tr("priority", lang),
                         choices = c("3 (S2 and S3 on one index)" = 3,
                                     "2" = 2, "1" = 1),
                         selected = c(3, 2, 1)),
      selectInput(ns("country"), tr("country", lang), choices = "all",
                  multiple = TRUE, selected = "all"),
      downloadButton(ns("download"), tr("download_csv", lang))),
    uiOutput(ns("info")),
    bslib::navset_card_tab(
      bslib::nav_panel(tr("table", lang), DT::DTOutput(ns("table"), fill = FALSE)),
      bslib::nav_panel("Chart", plotOutput(ns("plot"), height = "640px")))
  )
}

#' @rdname mod_register_ui
#' @export
mod_register_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    observe({
      m <- mode()
      req(m)
      cc <- bundle_countries(state$bundles[[m]])
      updateSelectInput(session, "country",
                        choices = c(stats::setNames("all", tr("all", lang)),
                                    cc), selected = "all")
    })
    reg <- reactive({
      b <- .need_bundle(state, mode, lang)
      .need_part(b$register, "register", lang)
      w <- input$which %||% "rule"
      validate(need(!is.null(b$register[[w]]), paste(
        tr("no_component", lang), "calibrated register (legacy bundles",
        "have the rules of the article only)")))
      list(b = b, w = w)
    })
    tab <- reactive({
      r <- reg()
      register_table(r$b, r$w, priority = input$priority,
                     country = input$country)
    })
    output$info <- renderUI({
      r <- reg()
      n <- nrow(r$b$register[[r$w]])
      .note(paste0(n, " regions in the ", if (r$w == "rule")
        "register of the article's rules" else "calibrated register",
        " (top ", r$b$meta$settings$top_n %||% "?", " units per chart); ",
        nrow(tab()), " shown."), "info")
    })
    output$table <- DT::renderDT(.dt(tab()))
    output$plot <- renderPlot({
      r <- reg()
      validate(need(nrow(r$b$register[[r$w]]) > 0, "The register is empty."))
      RegionSPC::plot_register(r$b$register[[r$w]])
    })
    output$download <- .csv_download(tab, function()
      paste0("register_", input$which, "_", mode()))
  })
}
