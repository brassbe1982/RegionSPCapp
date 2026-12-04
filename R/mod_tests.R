#' Tests module
#'
#' The cross-national tests stored in the bundle: classical ANOVA with
#' Tukey HSD comparisons (as in the article), and Welch ANOVA with
#' Games-Howell comparisons, for the latest profile and for the growth
#' rates.
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_tests_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 300,
      uiOutput(ns("mode_ui")),
      selectInput(ns("set"), tr("test_set", lang), choices = character()),
      radioButtons(ns("method"), tr("method", lang),
                   choices = c("ANOVA (F test)" = "anova",
                               "Welch ANOVA" = "welch",
                               "Tukey HSD" = "tukey",
                               "Games-Howell" = "games_howell")),
      selectInput(ns("index"), tr("index", lang), choices = character()),
      checkboxInput(ns("sig_only"), "Significant rows only", FALSE)),
    bslib::card(
      bslib::card_header(textOutput(ns("title"))),
      DT::DTOutput(ns("table"), fill = FALSE),
      downloadButton(ns("download"), tr("download_csv", lang)))
  )
}

#' @rdname mod_tests_ui
#' @export
mod_tests_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    observe({
      m <- mode()
      req(m)
      b <- state$bundles[[m]]
      ts <- test_sets(b)
      updateSelectInput(session, "set", choices = ts,
                        selected = if (isTRUE(isolate(input$set) %in% ts))
                          isolate(input$set) else unname(ts[1]))
      ix <- as.character(unique(unlist(lapply(b$tests,
                                              function(t) t$anova$index))))
      updateSelectInput(session, "index",
                        choices = c(stats::setNames("all", tr("all", lang)),
                                    stats::setNames(ix, index_label(ix))),
                        selected = "all")
    })
    tab <- reactive({
      b <- .need_bundle(state, mode, lang)
      .need_part(b$tests, "tests", lang)
      validate(need(input$set %in% names(b$tests), "Choose a profile."))
      d <- test_table(b, input$set, input$method %||% "anova",
                      index = input$index %||% "all")
      validate(need(!is.null(d), paste(tr("no_component", lang),
                                       input$method)))
      if (isTRUE(input$sig_only) && "significant" %in% names(d))
        d <- d[d$significant %in% TRUE, , drop = FALSE]
      d
    })
    output$title <- renderText({
      lab <- c(anova = "Classical one-way ANOVA across countries",
               welch = "Welch ANOVA (unequal variances)",
               tukey = "Tukey HSD pairwise comparisons",
               games_howell = "Games-Howell pairwise comparisons")
      paste0(lab[[input$method %||% "anova"]], " - ",
             if (identical(input$set, "change")) "growth rates" else
               "levels of the latest profile")
    })
    output$table <- DT::renderDT(.dt(tab(), page = 20))
    output$download <- .csv_download(tab, function()
      paste0("tests_", input$set, "_", input$method))
  })
}
