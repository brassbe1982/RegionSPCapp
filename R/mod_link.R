#' Link and policy module
#'
#' Table 8 (the link of Phase I signals and Phase II regional estimates for
#' each flagged region, with its reading) and Table 10 (the policy map:
#' instruments, lead actors and indicators for the flagged regions, and the
#' policy rules), with country and region filters.
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_link_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 300,
      uiOutput(ns("mode_ui")),
      selectInput(ns("country"), tr("country", lang), choices = "all",
                  multiple = TRUE, selected = "all"),
      selectInput(ns("region"), tr("region", lang), choices = "all",
                  multiple = TRUE, selected = "all"),
      radioButtons(ns("columns"), "Table 8 columns", inline = TRUE,
                   c("Main" = "summary", "All" = "all"))),
    bslib::navset_card_tab(
      id = ns("panels"),
      bslib::nav_panel(tr("table8", lang), value = "table8",
                       uiOutput(ns("readings")),
                       DT::DTOutput(ns("link"), fill = FALSE),
                       downloadButton(ns("dl_link"),
                                      tr("download_csv", lang))),
      bslib::nav_panel(tr("table10", lang), value = "table10",
                       DT::DTOutput(ns("policy"), fill = FALSE),
                       downloadButton(ns("dl_policy"),
                                      tr("download_csv", lang))),
      bslib::nav_panel(tr("rules", lang), value = "rules",
                       DT::DTOutput(ns("rules"), fill = FALSE)))
  )
}

#' @rdname mod_link_ui
#' @export
mod_link_server <- function(id, state, lang = "en") {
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
    observe({
      m <- mode()
      req(m)
      rr <- bundle_regions(state$bundles[[m]], input$country)
      updateSelectInput(session, "region",
                        choices = c(stats::setNames("all", tr("all", lang)),
                                    rr), selected = "all")
    })
    b <- reactive(.need_bundle(state, mode, lang))
    lk <- reactive({
      x <- b()
      .need_part(x$link, paste(
        "Table 8 (the link needs a Phase II extract; see the Phase II tab)"),
        lang)
      link_table(x, input$country, input$region, input$columns %||%
                   "summary")
    })
    output$readings <- renderUI({
      d <- lk()
      if (!nrow(d)) return(.note("No region matches the filters.", "info"))
      tb <- table(d$reading)
      .note(paste0(nrow(d), " flagged regions: ",
                   paste(names(tb), tb, sep = " ", collapse = ", "), "."),
            "info")
    })
    output$link <- DT::renderDT(.dt(lk()))
    output$dl_link <- .csv_download(lk, function()
      paste0("table8_link_", mode()))
    pol <- reactive({
      x <- b()
      .need_part(x$policy$units, "Table 10 (policy map)", lang)
      policy_table(x, "units", input$country, input$region)
    })
    output$policy <- DT::renderDT(.dt(pol()))
    output$dl_policy <- .csv_download(pol, function()
      paste0("table10_policy_", mode()))
    output$rules <- DT::renderDT({
      x <- b()
      .dt(.need_part(policy_table(x, "rules"), "policy rules", lang))
    })
  })
}
