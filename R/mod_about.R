#' About module
#'
#' Author, funder, the two anchor citations, repositories, licences and
#' versions.
#'
#' @inheritParams mod_data_ui
#' @return A UI definition / a module server.
#' @export
mod_about_ui <- function(id, lang = "en") {
  ns <- NS(id)
  a <- about_info()
  bslib::layout_columns(
    col_widths = c(7, 5),
    bslib::card(
      bslib::card_header(tr("tab_about", lang)),
      h4("RegionSPCapp"),
      p("A platform for the statistical process control of regional",
        "household consumption, companion of the R package RegionSPC.",
        "It is bloc-agnostic; the West African Economic and Monetary",
        "Union (WAEMU) is the built-in case study."),
      h5("Author"), p(a$author),
      h5("Funder"), p(a$funder),
      h5("Please cite"),
      tags$ol(lapply(seq_len(nrow(a$citations)), function(i)
        tags$li(a$citations$text[i],
                if (nzchar(a$citations$url[i]))
                  tags$a(href = a$citations$url[i], target = "_blank",
                         a$citations$url[i])))),
      h5("Repositories"),
      tags$ul(lapply(seq_len(nrow(a$repos)), function(i)
        tags$li(a$repos$package[i], ": ",
                tags$a(href = a$repos$url[i], target = "_blank",
                       a$repos$url[i]))))),
    bslib::card(
      bslib::card_header("Licences"),
      tags$ul(lapply(a$licences, tags$li)),
      h6("Versions"), tableOutput(ns("versions")))
  )
}

#' @rdname mod_about_ui
#' @export
mod_about_server <- function(id, state = NULL, lang = "en") {
  moduleServer(id, function(input, output, session) {
    output$versions <- renderTable(app_versions())
  })
}
