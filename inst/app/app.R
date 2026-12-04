# Entry point for Posit Connect (and shiny::runApp() on this folder).
# Settings come from environment variables: REGIONSPC_BUNDLES (bundle rds
# paths separated by ";"), REGIONSPC_PROFILE, REGIONSPC_RESULTS,
# REGIONSPC_LANG ("en" or "fr") and REGIONSPC_DEMO ("true" loads the
# synthetic demonstration). Without any, the app starts with the
# demonstration loaded.
library(RegionSPCapp)
if (!nzchar(Sys.getenv("REGIONSPC_BUNDLES")) &&
    !nzchar(Sys.getenv("REGIONSPC_DEMO")))
  Sys.setenv(REGIONSPC_DEMO = "true")
regionspc_app()
