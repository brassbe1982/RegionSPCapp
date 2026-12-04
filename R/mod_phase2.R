#' Phase II module
#'
#' Shows the stored Phase II (MPLPMS) extract of a bundle: its Table 7 row,
#' a map and table of a regional quantity (Kendall's tau, scales, regional
#' effects with confidence intervals), the percentage effects of the
#' covariates, the joint probabilities and the age smooths. An optional new
#' fit on the loaded household data runs in the background as a
#' `shiny::ExtendedTask` (with mirai), with a runtime warning; its result
#' can then be viewed like a stored extract.
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_phase2_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 330,
      uiOutput(ns("mode_ui")),
      radioButtons(ns("source"), NULL,
                   choices = stats::setNames(c("stored", "fit"),
                                             tr(c("stored_extract",
                                                  "new_fit"), lang))),
      selectInput(ns("param"), tr("param", lang), choices = character()),
      tags$hr(),
      h6(tr("new_fit", lang)),
      .note(tr("fit_warning", lang), "warning"),
      selectInput(ns("copula"), "Copula",
                  c("Gaussian" = "N", "Clayton" = "C0", "Joe" = "J0",
                    "Frank" = "F", "Student t" = "T")),
      radioButtons(ns("model"), "Model", inline = TRUE,
                   c("Light" = "light", "Published (full)" = "full")),
      numericInput(ns("n"), "Subsample (households; empty = all)",
                   value = 3000, min = 200, step = 500),
      numericInput(ns("iterlimsp"), "Smoothing-parameter iterations (limit)",
                   value = 5, min = 1, step = 1),
      bslib::input_task_button(ns("run"), tr("run_fit", lang),
                               label_busy = "Fitting in the background..."),
      uiOutput(ns("fit_status"))),
    uiOutput(ns("info")),
    bslib::navset_card_tab(
      id = ns("panels"),
      bslib::nav_panel(tr("map", lang), value = "map",
                       leaflet::leafletOutput(ns("map"), height = "540px")),
      bslib::nav_panel("Regional values", value = "regional",
                       DT::DTOutput(ns("regional"), fill = FALSE),
                       downloadButton(ns("download"),
                                      tr("download_csv", lang))),
      bslib::nav_panel("Table 7 row", value = "table7",
                       tableOutput(ns("table7"))),
      bslib::nav_panel("Covariate effects (%)", value = "percent",
                       DT::DTOutput(ns("percent"), fill = FALSE)),
      bslib::nav_panel("Joint probabilities", value = "probs",
                       radioButtons(ns("probs"), NULL, inline = TRUE,
                                    c("Below the bloc means" = "probs_mean",
                                      "Below the poverty line" = "probs_pl")),
                       DT::DTOutput(ns("probs_table"), fill = FALSE)),
      bslib::nav_panel("Age smooths", value = "smooths",
                       plotOutput(ns("smooths"), height = "480px")))
  )
}

#' @rdname mod_phase2_ui
#' @export
mod_phase2_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)

    task <- ExtendedTask$new(function(profile, copula, n, iterlimsp, model,
                                      geometry) {
      phase2_fit_async(profile, copula = copula, n = n,
                       iterlimsp = iterlimsp, model = model,
                       geometry = geometry)
    })
    bslib::bind_task_button(task, "run")
    observeEvent(input$run, {
      ready <- phase2_fit_ready(state$profile)
      if (!ready$ok) {
        showNotification(ready$reason, type = "warning")
        return()
      }
      m <- mode()
      g <- if (!is.null(m)) state$bundles[[m]]$geometry else NULL
      n <- input$n
      if (is.null(n) || is.na(n)) n <- NULL
      it <- input$iterlimsp
      if (is.null(it) || is.na(it)) it <- NULL
      state$fit_started <- Sys.time()
      task$invoke(state$profile, input$copula, n, it, input$model, g)
    })
    observe({
      if (identical(task$status(), "success")) {
        state$fit <- task$result()
        updateRadioButtons(session, "source", selected = "fit")
      }
    })
    output$fit_status <- renderUI({
      ready <- phase2_fit_ready(state$profile)
      st <- task$status()
      if (!ready$ok && st == "initial")
        return(.note(ready$reason, "secondary"))
      switch(st,
             initial = if (!is.null(state$fit))
               .note("A new fit is available.", "success") else NULL,
             running = .note(paste0(
               "Running since ", format(state$fit_started %||% Sys.time(),
                                        "%H:%M:%S"),
               ". You can use the other tabs meanwhile."), "info"),
             success = .note(sprintf("Fit done in %.1f minutes.",
                                     state$fit$time %||% NA), "success"),
             error = .note(paste("The fit failed:", tryCatch(
               task$result(), error = function(e) conditionMessage(e))),
               "danger"))
    })

    extract <- reactive({
      if (identical(input$source, "fit")) {
        validate(need(!is.null(state$fit),
                      "No new fit yet: run one with the button on the left."))
        return(state$fit)
      }
      b <- .need_bundle(state, mode, lang)
      .need_part(b$mplpms, paste(
        "Phase II extract (run_monitoring() was given no stored fit;",
        "household data allow a new fit)"), lang)
    })
    units <- reactive({
      m <- mode()
      if (is.null(m)) NULL else state$bundles[[m]]$units
    })
    observe({
      ex <- tryCatch(extract(), error = function(e) NULL)
      ch <- if (is.null(ex)) character() else phase2_choices(ex)
      cur <- isolate(input$param)
      updateSelectInput(session, "param", choices = ch,
                        selected = if (!is.null(cur) && cur %in% ch) cur else
                          if (length(ch)) unname(ch[1]))
    })
    param <- reactive({
      ex <- extract()
      ch <- phase2_choices(ex)
      validate(need(length(ch), paste(tr("no_component", lang),
                                      "regional results")))
      validate(need(input$param %in% ch, "Choose a parameter."))
      input$param
    })
    output$info <- renderUI({
      ex <- extract()
      t <- ex$table
      txt <- paste0("Extract '", ex$name %||% "?", "'",
                    if (!is.null(t$copula)) paste0(", copula ", t$copula[1]),
                    if (!is.null(t$n)) paste0(", n = ",
                                              format(t$n[1], big.mark = ",")),
                    if (!is.null(t$tau)) paste0(", tau = ",
                                                signif(t$tau[1], 3)),
                    if (!is.null(t$regular)) paste0(", regular fit: ",
                                                    t$regular[1]), ".")
      .note(txt, "info")
    })
    output$map <- leaflet::renderLeaflet({
      ex <- extract()
      p <- param()
      m <- mode()
      g <- if (!is.null(m)) state$bundles[[m]]$geometry else NULL
      w <- phase2_leaflet(ex, p, geometry = g, units = units())
      validate(need(!is.null(w), paste(tr("no_component", lang),
                                       "geometry")))
      w
    })
    reg <- reactive(.round_df(phase2_regional(extract(), param(), units())))
    output$regional <- DT::renderDT(.dt(reg()))
    output$download <- .csv_download(reg, function()
      paste0("phase2_", input$param))
    output$table7 <- renderTable({
      .need_part(phase2_table(extract()), "Table 7 row", lang)
    })
    output$percent <- DT::renderDT({
      .dt(.need_part(phase2_extra(extract(), "percent"),
                     "percentage effects", lang))
    })
    output$probs_table <- DT::renderDT({
      .dt(.need_part(phase2_extra(extract(), input$probs %||% "probs_mean"),
                     "joint probabilities", lang))
    })
    output$smooths <- renderPlot({
      .need_part(phase2_smooth_plot(extract()), "age smooths", lang)
    })
  })
}
