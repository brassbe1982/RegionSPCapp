#' Data module
#'
#' Loads results bundles (saved rds files or the demonstration), household
#' data (a saved profile, a bloc CSV through `RegionSPC::as_profile()`, raw
#' EHCVM welfare files or the legacy RData), builds bundles from household
#' data, and shows the bundle summary, a validation report and the bloc
#' specification (viewer and editor).
#'
#' @param id Module id.
#' @param lang Interface language, `"en"` or `"fr"`.
#' @param state The shared `reactiveValues` of the app (see
#'   [app_state()]).
#' @return `mod_data_ui()`: a UI definition. `mod_data_server()`: called for
#'   its side effects on `state`.
#' @export
mod_data_ui <- function(id, lang = "en") {
  ns <- NS(id)
  src <- c("demo", "bundle", "profile", "csv", "ehcvm", "legacy")
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 360, title = tr("source", lang),
      radioButtons(ns("source"), NULL,
                   choices = stats::setNames(src, tr(paste0("src_", src),
                                                     lang)),
                   selected = "demo"),
      conditionalPanel(
        "input.source == 'demo'", ns = ns,
        helpText("Synthetic households with the structure of the WAEMU",
                 "surveys (RegionSPC::waemu_synthetic) and the two demo",
                 "bundles built from them. No real household record."),
        actionButton(ns("load_demo"), tr("load_demo", lang),
                     class = "btn-primary")),
      conditionalPanel(
        "input.source == 'bundle'", ns = ns,
        fileInput(ns("bundle_files"), "Bundle file(s) (.rds)",
                  multiple = TRUE, accept = ".rds"),
        textInput(ns("bundle_path"), tr("server_path", lang),
                  placeholder = "path1.rds; path2.rds"),
        actionButton(ns("load_bundle_path"), tr("load", lang))),
      conditionalPanel(
        "input.source == 'profile'", ns = ns,
        helpText("An spc_profile, a legacy WAEMU household table or an",
                 "EHCVM-layout data frame saved with saveRDS()."),
        fileInput(ns("profile_file"), "Profile (.rds)", accept = ".rds"),
        textInput(ns("profile_path"), tr("server_path", lang)),
        actionButton(ns("load_profile_path"), tr("load", lang))),
      conditionalPanel(
        "input.source == 'csv'", ns = ns,
        fileInput(ns("csv_file"), "Household CSV", accept = ".csv"),
        textInput(ns("csv_bloc"), "Bloc name", value = "bloc"),
        uiOutput(ns("csv_mapping")),
        actionButton(ns("csv_import"), tr("load", lang))),
      conditionalPanel(
        "input.source == 'ehcvm'", ns = ns,
        .note("Heavy: one welfare file per country and survey; they are harmonised with the bloc specification (Bloc specification tab).",
              "warning"),
        fileInput(ns("ehcvm_files"), "Welfare files (.csv, .dta, .sav)",
                  multiple = TRUE, accept = c(".csv", ".dta", ".sav")),
        actionButton(ns("ehcvm_import"), tr("load", lang))),
      conditionalPanel(
        "input.source == 'legacy'", ns = ns,
        .note("Heavy: the legacy WAEMU RData needs about 9 GB of memory and 20 s or more to load.",
              "warning"),
        fileInput(ns("legacy_file"), "Legacy RData", accept = ".RData"),
        textInput(ns("legacy_path"), tr("server_path", lang)),
        actionButton(ns("legacy_load"), tr("load", lang))),
      tags$hr(),
      checkboxGroupInput(ns("build_modes"), "Bundles built from household data",
                         choices = stats::setNames(
                           c("corrected", "legacy"),
                           tr(c("mode_corrected", "mode_legacy"), lang)),
                         selected = c("corrected", "legacy")),
      actionButton(ns("build"), tr("build", lang), class = "btn-success"),
      actionButton(ns("clear"), tr("clear", lang),
                   class = "btn-outline-danger")
    ),
    uiOutput(ns("status")),
    bslib::navset_card_tab(
      id = ns("panels"),
      bslib::nav_panel(tr("loaded", lang), value = "loaded",
                       uiOutput(ns("mode_ui")),
                       tableOutput(ns("summary")),
                       tableOutput(ns("parts"))),
      bslib::nav_panel(tr("validation", lang), value = "validation",
                       h5("Bundle"), DT::DTOutput(ns("validation"), fill = FALSE),
                       h5("Household data"),
                       DT::DTOutput(ns("validation_profile"), fill = FALSE)),
      bslib::nav_panel(
        tr("bloc_spec", lang), value = "spec",
        radioButtons(ns("spec_view"), NULL, inline = TRUE,
                     choices = c("Stored in the bundle" = "bundle",
                                 "Editor (used to build bundles)" = "edit")),
        conditionalPanel(
          "input.spec_view == 'bundle'", ns = ns,
          tableOutput(ns("spec_bundle_info")),
          h6("Countries"), tableOutput(ns("spec_bundle_countries")),
          h6("Poverty lines"), DT::DTOutput(ns("spec_bundle_lines"), fill = FALSE)),
        conditionalPanel(
          "input.spec_view == 'edit'", ns = ns,
          bslib::layout_columns(
            col_widths = c(4, 4, 4),
            fileInput(ns("spec_yaml"), "Read a specification (YAML)",
                      accept = c(".yml", ".yaml")),
            textInput(ns("spec_name"), "Bloc name", value = "WAEMU"),
            div(style = "padding-top: 1.9rem;",
                downloadButton(ns("spec_download"), "Save as YAML"),
                actionButton(ns("spec_reset"), "WAEMU default"))),
          textOutput(ns("spec_message")),
          helpText("Double-click a cell to edit it. Edits are checked by",
                   "RegionSPC::bloc_spec() and used when bundles are built."),
          h6("Countries"), DT::DTOutput(ns("spec_countries"), fill = FALSE),
          h6("Poverty lines"), DT::DTOutput(ns("spec_lines"), fill = FALSE),
          h6("Region crosswalk"), DT::DTOutput(ns("spec_regions"), fill = FALSE)))
    )
  )
}

#' @rdname mod_data_ui
#' @export
mod_data_server <- function(id, state, lang = "en") {
  moduleServer(id, function(input, output, session) {
    mode <- .use_mode(input, output, session, state, lang)
    notify <- function(msg, type = "message")
      showNotification(msg, type = type, duration = 6)
    safely <- function(expr, ok = NULL) {
      r <- tryCatch(expr, error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      if (!is.null(r) && !is.null(ok)) notify(ok)
      r
    }
    add_bundles <- function(paths) {
      for (p in paths) {
        b <- safely(read_bundle_file(p))
        if (!is.null(b)) {
          state$bundles <- add_bundle(state$bundles, b)
          notify(paste0("Loaded a ", b$meta$mode, " bundle (",
                        b$spec$name %||% "bloc", ")."))
        }
      }
    }
    set_profile <- function(p, src) {
      if (is.null(p)) return(invisible())
      state$profile <- p
      state$source <- src
      notify(paste0("Household data loaded: ",
                    format(nrow(p), big.mark = ","), " households."))
    }

    observeEvent(input$load_demo, {
      withProgress(message = "Loading the demonstration", {
        bb <- list(corrected = demo_bundle("corrected"),
                   legacy = demo_bundle("legacy"))
        state$bundles <- bb
        state$profile <- demo_profile()
        state$source <- "demo"
        state$fit <- NULL
      })
      notify("Demonstration loaded (synthetic WAEMU households).")
    })
    observeEvent(input$bundle_files, {
      add_bundles(input$bundle_files$datapath)
      state$source <- "bundle"
    })
    observeEvent(input$load_bundle_path, {
      p <- trimws(strsplit(input$bundle_path %||% "", ";")[[1]])
      p <- p[nzchar(p)]
      miss <- p[!file.exists(p)]
      if (length(miss)) notify(paste("File not found:",
                                     paste(miss, collapse = ", ")), "error")
      add_bundles(p[file.exists(p)])
      state$source <- "bundle"
    })
    observeEvent(input$profile_file, {
      set_profile(safely(read_profile_rds(input$profile_file$datapath)),
                  "profile")
    })
    observeEvent(input$load_profile_path, {
      p <- trimws(input$profile_path %||% "")
      if (!file.exists(p)) return(notify("File not found.", "error"))
      withProgress(message = "Reading household data",
                   set_profile(safely(read_profile_rds(p)), "profile"))
    })
    csv_cols <- reactive({
      req(input$csv_file)
      names(utils::read.csv(input$csv_file$datapath, nrows = 5,
                            check.names = FALSE))
    })
    output$csv_mapping <- renderUI({
      cols <- csv_cols()
      g <- guess_csv_mapping(cols)
      tagList(lapply(names(g), function(k)
        selectInput(session$ns(paste0("map_", k)), k,
                    choices = c("(none)" = "", cols), selected = g[[k]])))
    })
    observeEvent(input$csv_import, {
      req(input$csv_file)
      fields <- names(guess_csv_mapping(character()))
      mp <- vapply(fields, function(k) input[[paste0("map_", k)]] %||% "",
                   character(1))
      set_profile(safely(import_csv_profile(input$csv_file$datapath, mp,
                                            bloc = input$csv_bloc)), "csv")
    })
    observeEvent(input$ehcvm_files, {
      withProgress(message = "Reading and harmonising EHCVM files", {
        p <- safely(suppressWarnings(import_ehcvm_profile(
          input$ehcvm_files$datapath, spec = state$spec %||%
            RegionSPC::bloc_waemu())))
      })
      set_profile(p, "ehcvm")
    })
    legacy_import <- function(path) {
      withProgress(message = "Importing the legacy RData (heavy)", {
        p <- safely(import_legacy_profile(path))
      })
      set_profile(p, "legacy")
    }
    observeEvent(input$legacy_file, legacy_import(input$legacy_file$datapath))
    observeEvent(input$legacy_load, {
      p <- trimws(input$legacy_path %||% "")
      if (!file.exists(p)) return(notify("File not found.", "error"))
      legacy_import(p)
    })
    observeEvent(input$build, {
      p <- state$profile
      if (is.null(p))
        return(notify("Load household data first.", "warning"))
      sp <- state$spec
      bloc <- attr(p, "bloc")
      if (is.null(sp) || !identical(sp$name, bloc)) sp <- NULL
      modes <- input$build_modes
      if (is.null(sp) || !identical(sp$name, "WAEMU"))
        modes <- intersect(modes, "corrected")
      if (!length(modes)) return(notify("Choose a mode to build.", "warning"))
      withProgress(message = "Building the bundles", {
        bb <- safely(build_bundles(p, spec = sp, modes = modes))
      })
      for (b in bb) state$bundles <- add_bundle(state$bundles, b)
      if (length(bb)) notify(paste("Built:", paste(names(bb),
                                                   collapse = ", ")))
    })
    observeEvent(input$clear, {
      state$bundles <- list()
      state$profile <- NULL
      state$fit <- NULL
      state$source <- ""
      notify("Cleared.")
    })

    output$status <- renderUI({
      m <- bundle_modes(state$bundles)
      p <- state$profile
      ph2 <- any(vapply(state$bundles, function(b) !is.null(b$mplpms),
                        logical(1)))
      bslib::layout_columns(
        fill = FALSE,
        bslib::value_box(title = "Bundles",
                         value = if (length(m)) paste(m, collapse = " + ")
                         else "none",
                         theme = if (length(m)) "primary" else "secondary"),
        bslib::value_box(title = "Household data",
                         value = if (is.null(p)) "none" else
                           format(nrow(p), big.mark = ","),
                         theme = if (is.null(p)) "secondary" else "success"),
        bslib::value_box(title = "Phase II extract",
                         value = if (ph2) "stored" else "absent",
                         theme = if (ph2) "info" else "secondary"))
    })
    active <- reactive({
      m <- mode()
      if (is.null(m)) NULL else state$bundles[[m]]
    })
    output$summary <- renderTable({
      b <- .need_bundle(state, mode, lang)
      bundle_summary(b)
    }, colnames = FALSE)
    output$parts <- renderTable({
      bundle_parts(active(), state$profile)
    })
    output$validation <- DT::renderDT({
      b <- .need_bundle(state, mode, lang)
      .dt(validate_bundle(b), page = 25)
    })
    output$validation_profile <- DT::renderDT({
      validate(need(!is.null(state$profile), tr("no_microdata", lang)))
      .dt(validate_profile(state$profile), page = 25)
    })

    # bloc specification: viewer --------------------------------------
    output$spec_bundle_info <- renderTable({
      b <- .need_bundle(state, mode, lang)
      spec_tables(b$spec)$info
    }, colnames = FALSE)
    output$spec_bundle_countries <- renderTable({
      b <- .need_bundle(state, mode, lang)
      spec_tables(b$spec)$countries
    })
    output$spec_bundle_lines <- DT::renderDT({
      b <- .need_bundle(state, mode, lang)
      .dt(bundle_poverty_lines(b), page = 20)
    })

    # bloc specification: editor --------------------------------------
    edit <- reactiveValues(tables = NULL, message = "")
    observe({
      if (is.null(edit$tables))
        edit$tables <- spec_tables(state$spec %||% RegionSPC::bloc_waemu())
    })
    apply_tables <- function(tb) {
      sp <- tryCatch(spec_from_tables(tb, name = input$spec_name,
                                      base = state$spec),
                     error = function(e) e)
      if (inherits(sp, "error")) {
        edit$message <- paste("Not applied:", conditionMessage(sp))
      } else {
        edit$tables <- tb
        state$spec <- sp
        edit$message <- paste0("Specification '", sp$name, "' updated.")
      }
    }
    on_edit <- function(part, info) {
      tb <- edit$tables
      d <- tb[[part]]
      i <- info$row
      j <- info$col + 1
      d[i, j] <- .coerce_cell(d[[j]], info$value)
      tb[[part]] <- d
      apply_tables(tb)
    }
    output$spec_countries <- DT::renderDT({
      req(edit$tables)
      DT::datatable(edit$tables$countries, rownames = FALSE,
                    editable = "cell", options = list(pageLength = 10))
    })
    output$spec_lines <- DT::renderDT({
      req(edit$tables)
      DT::datatable(edit$tables$poverty_lines, rownames = FALSE,
                    editable = "cell", options = list(pageLength = 20))
    })
    output$spec_regions <- DT::renderDT({
      req(edit$tables)
      DT::datatable(edit$tables$regions, rownames = FALSE, editable = "cell",
                    filter = "top", options = list(pageLength = 10,
                                                   scrollX = TRUE))
    })
    observeEvent(input$spec_countries_cell_edit,
                 on_edit("countries", input$spec_countries_cell_edit))
    observeEvent(input$spec_lines_cell_edit,
                 on_edit("poverty_lines", input$spec_lines_cell_edit))
    observeEvent(input$spec_regions_cell_edit,
                 on_edit("regions", input$spec_regions_cell_edit))
    observeEvent(input$spec_yaml, {
      sp <- tryCatch(RegionSPC::read_bloc_spec(input$spec_yaml$datapath),
                     error = function(e) e)
      if (inherits(sp, "error")) {
        edit$message <- paste("Not read:", conditionMessage(sp))
      } else {
        state$spec <- sp
        edit$tables <- spec_tables(sp)
        updateTextInput(session, "spec_name", value = sp$name)
        edit$message <- paste0("Specification '", sp$name, "' read.")
      }
    })
    observeEvent(input$spec_reset, {
      sp <- RegionSPC::bloc_waemu()
      state$spec <- sp
      edit$tables <- spec_tables(sp)
      updateTextInput(session, "spec_name", value = sp$name)
      edit$message <- "WAEMU specification restored."
    })
    output$spec_message <- renderText(edit$message)
    output$spec_download <- downloadHandler(
      filename = function() paste0(.slug(state$spec$name %||% "bloc"),
                                   "_spec.yml"),
      content = function(file) {
        RegionSPC::write_bloc_spec(state$spec %||% RegionSPC::bloc_waemu(),
                                   file)
      })
  })
}

.slug <- function(x) gsub("[^A-Za-z0-9]+", "_", x)
