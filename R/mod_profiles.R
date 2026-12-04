#' Profiles module
#'
#' With household data: the descriptives of Table 3, histograms of food and
#' non-food consumption and Lorenz curves. With a bundle alone: what the
#' bundle records (households by country and year, poverty lines, regional
#' sample sizes).
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_profiles_ui <- function(id, lang = "en") {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 300,
      uiOutput(ns("mode_ui")),
      checkboxInput(ns("weighted"), "Weight by survey weights", FALSE),
      selectInput(ns("lorenz_by"), "Lorenz curves by",
                  c("Profile (year)" = "year", "Country and year" =
                      "country_year")),
      checkboxInput(ns("hist_log"), "Histograms of logged values", TRUE),
      sliderInput(ns("bins"), "Histogram bins", 10, 80, 40, step = 5)),
    uiOutput(ns("note")),
    bslib::navset_card_tab(
      id = ns("panels"),
      bslib::nav_panel("Table 3 descriptives", value = "table3",
                       DT::DTOutput(ns("table3"), fill = FALSE)),
      bslib::nav_panel("Histograms", value = "hist",
                       plotOutput(ns("hist"), height = "520px")),
      bslib::nav_panel("Lorenz curves", value = "lorenz",
                       plotOutput(ns("lorenz"), height = "520px")),
      bslib::nav_panel("Recorded in the bundle", value = "bundle",
                       h6("Households by country and profile"),
                       tableOutput(ns("households")),
                       h6("Poverty lines"), tableOutput(ns("lines")),
                       h6("Regions"), DT::DTOutput(ns("units"), fill = FALSE)))
  )
}

#' @rdname mod_profiles_ui
#' @export
mod_profiles_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    need_p <- function() {
      validate(need(!is.null(state$profile), paste(
        tr("no_microdata", lang),
        "See the 'Recorded in the bundle' panel.")))
      state$profile
    }
    output$note <- renderUI({
      if (is.null(state$profile))
        .note(paste(tr("no_microdata", lang),
                    "Histograms, Lorenz curves and Table 3 need household",
                    "data (Data tab)."), "info")
    })
    output$table3 <- DT::renderDT({
      p <- need_p()
      .dt(table3_descriptives(p, weighted = isTRUE(input$weighted)),
          page = 50)
    })
    output$hist <- renderPlot({
      p <- need_p()
      RegionSPC::plot_profile_hist(p, log = isTRUE(input$hist_log),
                                   bins = input$bins,
                                   weights = isTRUE(input$weighted))
    })
    output$lorenz <- renderPlot({
      p <- need_p()
      by <- if (identical(input$lorenz_by, "country_year"))
        c("country", "year") else "year"
      RegionSPC::plot_lorenz(p, by = by, weights = isTRUE(input$weighted))
    })
    output$households <- renderTable({
      b <- .need_bundle(state, mode, lang)
      .need_part(bundle_households(b), "households", lang)
    }, digits = 0)
    output$lines <- renderTable({
      b <- .need_bundle(state, mode, lang)
      .need_part(bundle_poverty_lines(b), "poverty lines", lang)
    }, digits = 1)
    output$units <- DT::renderDT({
      b <- .need_bundle(state, mode, lang)
      .dt(.round_df(.need_part(bundle_units(b), "units", lang)))
    })
  })
}
