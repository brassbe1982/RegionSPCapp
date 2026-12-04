#' RegionSPCapp: Shiny platform for regional consumption process monitoring
#'
#' The Shiny companion of the RegionSPC package. Launch it with
#' [run_regionspc_app()]. The modules (`mod_*_ui()` / `mod_*_server()`)
#' share an [app_state()]; their logic is in plain functions that can be
#' used outside the app (e.g. [phase1_data()], [register_table()],
#' [table3_descriptives()], [errata_compare()]).
#'
#' @keywords internal
#' @import shiny
#' @importFrom ggplot2 .data
"_PACKAGE"

# 'libs' is an argument of the mirai worker in phase2_fit_async()
utils::globalVariables("libs")
