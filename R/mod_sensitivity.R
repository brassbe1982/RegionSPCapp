#' Sensitivity module
#'
#' The limitation analyses of Sections 5.2 and 5.3 of the article: a
#' catalogue with the stored results found (files `p5_*` of a results
#' folder, or a `limitations` element of the bundle), a viewer of these
#' results, and light analyses run on demand (sensitivity of the flags to
#' the signal settings, funnel limits, average run lengths, neighbourhood
#' graphs and, with household data, nominal against real welfare).
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_sensitivity_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::navset_card_tab(
    id = ns("panels"),
    bslib::nav_panel(
      tr("stored_results", lang), value = "stored",
      uiOutput(ns("mode_ui")),
      bslib::layout_columns(
        col_widths = c(8, 4),
        textInput(ns("dir"), "Results folder (p5_* files)", width = "100%"),
        div(style = "padding-top: 1.9rem;",
            actionButton(ns("scan"), "Read the folder"))),
      DT::DTOutput(ns("catalog"), fill = FALSE),
      selectInput(ns("result"), "Stored result", choices = character(),
                  width = "100%"),
      uiOutput(ns("result_view"))),
    bslib::nav_panel(
      tr("light_runs", lang), value = "light",
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header("5.2.5 Flags under other signal settings"),
          actionButton(ns("run_rules"), tr("run", lang)),
          DT::DTOutput(ns("rules"), fill = FALSE)),
        bslib::card(
          bslib::card_header("5.2.5 Funnel limits"),
          bslib::layout_columns(
            selectInput(ns("f_index"), tr("index", lang), character()),
            selectInput(ns("f_profile"), tr("profile", lang), character())),
          DT::DTOutput(ns("funnel"), fill = FALSE)),
        bslib::card(
          bslib::card_header("5.2.5 Average run lengths (simulated)"),
          bslib::layout_columns(
            numericInput(ns("nsim"), "Simulated series", 200, 50, 2000, 50),
            div(style = "padding-top: 1.9rem;",
                actionButton(ns("run_arl"), tr("run", lang)))),
          DT::DTOutput(ns("arl"), fill = FALSE)),
        bslib::card(
          bslib::card_header("5.2.4 Neighbourhood graphs"),
          actionButton(ns("run_adj"), tr("run", lang)),
          tableOutput(ns("adjacency"))),
        bslib::card(
          bslib::card_header("5.2.6 Nominal against real welfare (household data)"),
          actionButton(ns("run_welfare"), tr("run", lang)),
          DT::DTOutput(ns("welfare"), fill = FALSE))))
  )
}

#' @rdname mod_sensitivity_ui
#' @export
mod_sensitivity_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    observe({
      updateTextInput(session, "dir", value = isolate(state$results_dir) %||%
                        "")
    })
    results <- reactiveVal(list())
    load_results <- function() {
      m <- mode()
      b <- if (is.null(m)) NULL else state$bundles[[m]]
      d <- input$dir
      if (is.null(d) || !nzchar(d)) d <- state$results_dir
      results(stored_results(d, b))
    }
    observeEvent(input$scan, load_results())
    observe({
      state$bundles
      state$results_dir
      isolate(load_results())
    })
    output$catalog <- DT::renderDT({
      .dt(limitation_status(results()), page = 10)
    })
    observe({
      nm <- names(results())
      updateSelectInput(session, "result", choices = nm,
                        selected = if (length(nm)) nm[1] else character())
    })
    output$result_view <- renderUI({
      r <- results()
      if (!length(r))
        return(.note(paste(
          "No stored limitation result was found. Give the folder of the",
          "p5_* result files (e.g. 05_Data-and-results/results) or set the",
          "environment variable REGIONSPC_RESULTS; the light analyses run",
          "on demand in the next panel."), "info"))
      x <- r[[input$result %||% names(r)[1]]]
      if (is.character(x)) return(tags$pre(paste(x, collapse = "\n")))
      DT::DTOutput(session$ns("result_table"), fill = FALSE)
    })
    output$result_table <- DT::renderDT({
      x <- results()[[input$result]]
      req(is.data.frame(x))
      .dt(.round_df(x))
    })

    # light analyses ---------------------------------------------------
    b <- reactive(.need_bundle(state, mode, lang))
    rules <- eventReactive(input$run_rules, {
      x <- b()
      .need_part(x$indices$region, "regional indices", lang)
      withProgress(message = "Recomputing the signals",
                   rule_sensitivity(x))
    })
    output$rules <- DT::renderDT(.dt(.need_part(rules(), "signals", lang),
                                     page = 10))
    observe({
      m <- mode()
      req(m)
      x <- state$bundles[[m]]
      ch <- index_choices(x)
      updateSelectInput(session, "f_index", choices = ch)
      yrs <- as.character(.bundle_years(x))
      updateSelectInput(session, "f_profile", choices = yrs,
                        selected = utils::tail(yrs, 1))
    })
    output$funnel <- DT::renderDT({
      x <- b()
      .need_part(x$indices$region, "regional indices", lang)
      req(input$f_index, input$f_profile)
      d <- tryCatch(funnel_table(x, input$f_index, input$f_profile),
                    error = function(e) {
                      validate(need(FALSE, conditionMessage(e)))
                    })
      .dt(d, page = 10)
    })
    arl <- eventReactive(input$run_arl, {
      withProgress(message = "Simulating run lengths",
                   arl_table(nsim = max(50, input$nsim %||% 200)))
    })
    output$arl <- DT::renderDT(.dt(arl(), page = 12))
    adj <- eventReactive(input$run_adj, {
      x <- b()
      .need_part(x$geometry, "geometry", lang)
      adjacency_summary(x$geometry)
    })
    output$adjacency <- renderTable(adj())
    welf <- eventReactive(input$run_welfare, {
      validate(need(!is.null(state$profile), tr("no_microdata", lang)))
      d <- welfare_sensitivity(state$profile)
      validate(need(!is.null(d), "The household data have no pcexp column."))
      d
    })
    output$welfare <- DT::renderDT(.dt(welf(), page = 10))
  })
}
