# Shared UI and server helpers of the modules.

# a short message box
.note <- function(text, type = c("info", "warning", "danger", "success",
                                 "secondary")) {
  type <- match.arg(type)
  div(class = paste0("alert alert-", type), role = "alert",
      style = "margin-bottom: 0.75rem;", text)
}

# DT table with the app defaults
.dt <- function(d, page = 15, ...) {
  DT::datatable(d, rownames = FALSE, filter = "top", extensions = character(),
                options = list(pageLength = page, scrollX = TRUE,
                               autoWidth = FALSE), ...)
}

# radio buttons of the computation mode, shown only when both bundles are
# loaded; returns a reactive with the selected mode
.use_mode <- function(input, output, session, state, lang, id = "mode") {
  output[[paste0(id, "_ui")]] <- renderUI({
    m <- bundle_modes(state$bundles)
    if (length(m) < 2) return(NULL)
    radioButtons(session$ns(id), tr("mode", lang),
                 choices = stats::setNames(m, tr(paste0("mode_", m), lang)),
                 selected = isolate(input[[id]]) %||% m[1], inline = TRUE)
  })
  reactive({
    m <- bundle_modes(state$bundles)
    if (!length(m)) return(NULL)
    sel <- input[[id]]
    if (is.null(sel) || !sel %in% m) sel <- m[1]
    sel
  })
}

# the bundle of the selected mode, with a validation message when absent
.need_bundle <- function(state, mode, lang) {
  m <- mode()
  validate(need(!is.null(m), tr("no_bundle", lang)))
  state$bundles[[m]]
}

.need_part <- function(x, part, lang) {
  validate(need(!is.null(x), paste(tr("no_component", lang), part)))
  x
}

# CSV download handler of a reactive data frame
.csv_download <- function(data, name) {
  downloadHandler(
    filename = function() paste0(name(), ".csv"),
    content = function(file) {
      d <- data()
      if (is.null(d)) d <- data.frame()
      utils::write.csv(d, file, row.names = FALSE, fileEncoding = "UTF-8")
    })
}
