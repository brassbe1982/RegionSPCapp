#' Shared state of the app
#'
#' Creates the `reactiveValues` shared by the modules: the loaded bundles
#' (`bundles`, a list with `corrected` and `legacy`), the household data
#' (`profile`), the bloc specification used to build bundles (`spec`), the
#' folder of stored limitation results (`results_dir`), the result of a new
#' Phase II fit (`fit`) and the data source (`source`).
#'
#' @param bundles Optional list of `spc_bundle`s (or paths) to preload.
#' @param profile Optional `spc_profile` to preload.
#' @param results_dir Folder of stored limitation results.
#' @return A `reactiveValues` object.
#' @export
#' @examples
#' s <- app_state(list(demo_bundle()))
#' shiny::isolate(bundle_modes(s$bundles))
app_state <- function(bundles = NULL, profile = NULL, results_dir = "") {
  bb <- list()
  for (b in bundles) {
    if (is.character(b)) b <- read_bundle_file(b)
    bb <- add_bundle(bb, b)
  }
  reactiveValues(bundles = bb, profile = profile,
                 spec = RegionSPC::bloc_waemu(), results_dir = results_dir,
                 fit = NULL, fit_started = NULL,
                 source = if (length(bb)) "bundle" else "")
}

#' User interface of the app
#'
#' @param lang Interface language, `"en"` or `"fr"`.
#' @return A `bslib::page_navbar()`.
#' @export
#' @examples
#' ui <- regionspc_ui()
regionspc_ui <- function(lang = "en") {
  bslib::page_navbar(
    title = tr("app_title", lang),
    id = "nav",
    theme = bslib::bs_theme(version = 5, preset = "flatly"),
    fillable = FALSE,
    bslib::nav_panel(tr("tab_data", lang), value = "data",
                     mod_data_ui("data", lang)),
    bslib::nav_panel(tr("tab_profiles", lang), value = "profiles",
                     mod_profiles_ui("profiles", lang)),
    bslib::nav_panel(tr("tab_phase1", lang), value = "phase1",
                     mod_phase1_ui("phase1", lang)),
    bslib::nav_panel(tr("tab_tests", lang), value = "tests",
                     mod_tests_ui("tests", lang)),
    bslib::nav_panel(tr("tab_register", lang), value = "register",
                     mod_register_ui("register", lang)),
    bslib::nav_panel(tr("tab_phase2", lang), value = "phase2",
                     mod_phase2_ui("phase2", lang)),
    bslib::nav_panel(tr("tab_link", lang), value = "link",
                     mod_link_ui("link", lang)),
    bslib::nav_panel(tr("tab_sensitivity", lang), value = "sensitivity",
                     mod_sensitivity_ui("sensitivity", lang)),
    bslib::nav_panel(tr("tab_reports", lang), value = "reports",
                     mod_reports_ui("reports", lang)),
    bslib::nav_panel(tr("tab_errata", lang), value = "errata",
                     mod_errata_ui("errata", lang)),
    bslib::nav_panel(tr("tab_about", lang), value = "about",
                     mod_about_ui("about", lang))
  )
}

#' Server of the app
#'
#' @inheritParams app_state
#' @param lang Interface language.
#' @param demo Load the demonstration at start-up when no bundle is given.
#' @return A server function.
#' @export
#' @examples
#' srv <- regionspc_server()
regionspc_server <- function(bundles = NULL, profile = NULL,
                             results_dir = "", lang = "en", demo = FALSE) {
  function(input, output, session) {
    state <- app_state(bundles, profile, results_dir)
    if (demo && !length(bundles)) {
      state$bundles <- list(corrected = demo_bundle("corrected"),
                            legacy = demo_bundle("legacy"))
      state$profile <- profile %||% demo_profile()
      state$source <- "demo"
    }
    mod_data_server("data", state, lang)
    mod_profiles_server("profiles", state, lang)
    mod_phase1_server("phase1", state, lang)
    mod_tests_server("tests", state, lang)
    mod_register_server("register", state, lang)
    mod_phase2_server("phase2", state, lang)
    mod_link_server("link", state, lang)
    mod_sensitivity_server("sensitivity", state, lang)
    mod_reports_server("reports", state, lang)
    mod_errata_server("errata", state, lang)
    mod_about_server("about", state, lang)
  }
}

#' The RegionSPC platform
#'
#' `regionspc_app()` builds the Shiny app object (used by
#' `inst/app/app.R` for Posit Connect); `run_regionspc_app()` runs it.
#' Every tab works with a results bundle alone and says what it needs when
#' household data or Phase II results are absent.
#'
#' Settings can also come from environment variables (used by
#' `inst/app/app.R`): `REGIONSPC_BUNDLES` (paths of bundles separated by
#' `;`), `REGIONSPC_PROFILE` (an rds profile), `REGIONSPC_RESULTS` (folder
#' of stored limitation results), `REGIONSPC_LANG` (`en` or `fr`) and
#' `REGIONSPC_DEMO` (`true` to load the demonstration).
#'
#' @param bundles Bundles to preload: `spc_bundle` objects or paths.
#' @param profile Household data to preload: an `spc_profile` or the path
#'   of an rds file (see [read_profile_rds()]).
#' @param results_dir Folder of the stored limitation results (`p5_*`).
#' @param lang Interface language, `"en"` or `"fr"`.
#' @param demo Load the demonstration when no bundle is given.
#' @param max_upload_mb Largest upload accepted, in MB (the legacy WAEMU
#'   RData is about 2.1 GB).
#' @param ... Further arguments to [shiny::runApp()] (e.g. `port`,
#'   `launch.browser`).
#' @return `regionspc_app()`: a `shiny.appobj`. `run_regionspc_app()`: runs
#'   the app.
#' @export
#' @examples
#' app <- regionspc_app(demo = TRUE)
#' if (interactive()) run_regionspc_app(demo = TRUE)
regionspc_app <- function(bundles = NULL, profile = NULL, results_dir = NULL,
                          lang = NULL, demo = NULL, max_upload_mb = 3000) {
  env <- function(k) Sys.getenv(k, "")
  if (is.null(bundles) && nzchar(env("REGIONSPC_BUNDLES"))) {
    bundles <- trimws(strsplit(env("REGIONSPC_BUNDLES"), ";")[[1]])
    bundles <- as.list(bundles[nzchar(bundles)])
  }
  if (is.null(profile) && nzchar(env("REGIONSPC_PROFILE")))
    profile <- env("REGIONSPC_PROFILE")
  if (is.character(profile)) profile <- read_profile_rds(profile)
  results_dir <- results_dir %||% env("REGIONSPC_RESULTS")
  lang <- lang %||% if (nzchar(env("REGIONSPC_LANG")))
    env("REGIONSPC_LANG") else "en"
  lang <- if (identical(lang, "fr")) "fr" else "en"
  demo <- demo %||% identical(tolower(env("REGIONSPC_DEMO")), "true")
  if (is.character(bundles)) bundles <- as.list(bundles)
  if (.is_bundle(bundles)) bundles <- list(bundles)
  bundles <- lapply(bundles, function(b)
    if (is.character(b)) read_bundle_file(b) else b)
  options(shiny.maxRequestSize = max_upload_mb * 1024^2)
  shinyApp(regionspc_ui(lang),
           regionspc_server(bundles, profile, results_dir, lang, demo))
}

#' @rdname regionspc_app
#' @export
run_regionspc_app <- function(bundles = NULL, profile = NULL,
                              results_dir = NULL, lang = NULL, demo = NULL,
                              max_upload_mb = 3000, ...) {
  runApp(regionspc_app(bundles, profile, results_dir, lang, demo,
                       max_upload_mb), ...)
}
