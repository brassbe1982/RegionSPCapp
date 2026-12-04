# One end-to-end smoke test in a headless browser.
test_that("the app starts, loads the demonstration and draws the tabs", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("chromote")
  app_dir <- tempfile("regionspc_app_")
  dir.create(app_dir)
  writeLines(c("library(RegionSPCapp)",
               "regionspc_app(demo = TRUE)"),
             file.path(app_dir, "app.R"))
  app <- shinytest2::AppDriver$new(app_dir, name = "smoke",
                                   load_timeout = 60 * 1000,
                                   timeout = 30 * 1000,
                                   height = 900, width = 1400)
  on.exit(app$stop(), add = TRUE)
  app$wait_for_idle()
  expect_match(app$get_text("title"), "RegionSPC")
  app$set_inputs(nav = "phase1")
  app$set_inputs(`phase1-index` = "fgt0", `phase1-profile` = "2021")
  app$wait_for_idle()
  html <- app$get_html("#phase1-map")
  expect_match(html, "leaflet")
  app$set_inputs(nav = "register")
  app$wait_for_idle()
  expect_match(app$get_text("#register-info"), "regions in the register")
  app$set_inputs(nav = "errata")
  app$wait_for_idle()
  expect_match(app$get_text("#errata-headline"), "Register")
})
