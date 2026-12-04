# testServer() for every module, with a full state (both bundles and
# household data), a bundle alone, and nothing loaded.

out_ok <- function(x) {
  expect_false(is.null(x))
  invisible(x)
}

test_that("every module UI builds", {
  for (f in c("mod_data_ui", "mod_profiles_ui", "mod_phase1_ui",
              "mod_tests_ui", "mod_register_ui", "mod_phase2_ui",
              "mod_link_ui", "mod_sensitivity_ui", "mod_reports_ui",
              "mod_errata_ui", "mod_about_ui")) {
    for (l in c("en", "fr")) {
      ui <- get(f)("x", l)
      expect_true(inherits(ui, c("shiny.tag", "shiny.tag.list")))
    }
  }
  expect_true(inherits(regionspc_ui("fr"), c("shiny.tag", "shiny.tag.list")))
  expect_s3_class(regionspc_app(demo = TRUE), "shiny.appobj")
  f1 <- tempfile(fileext = ".rds")
  f2 <- tempfile(fileext = ".rds")
  saveRDS(demo_c(), f1)
  saveRDS(demo_l(), f2)
  fp <- tempfile(fileext = ".rds")
  saveRDS(demo_profile(), fp)
  expect_s3_class(regionspc_app(bundles = c(f1, f2), profile = fp,
                                lang = "fr"), "shiny.appobj")
  expect_s3_class(regionspc_app(bundles = demo_c()), "shiny.appobj")
  withr::with_envvar(c(REGIONSPC_BUNDLES = paste(f1, f2, sep = ";"),
                       REGIONSPC_LANG = "fr"), {
    expect_s3_class(regionspc_app(), "shiny.appobj")
  })
})

test_that("mod_data loads the demonstration, bundles and household data", {
  st <- app_state()
  testServer(mod_data_server, args = list(state = st), {
    expect_error(output$summary, "No results bundle")
    expect_error(output$validation_profile, "No household data")
    session$setInputs(load_demo = 1)
    expect_equal(bundle_modes(st$bundles), c("corrected", "legacy"))
    expect_s3_class(st$profile, "spc_profile")
    session$setInputs(mode = "legacy")
    expect_match(output$summary, "legacy")
    out_ok(output$validation)
    out_ok(output$validation_profile)
    out_ok(output$status)
    expect_match(output$parts, "microdata")
    # bundle viewer of the specification
    expect_match(output$spec_bundle_info, "WAEMU")
    out_ok(output$spec_bundle_lines)
    # clear, then load a bundle from a server path
    session$setInputs(clear = 1)
    expect_length(bundle_modes(st$bundles), 0)
    f <- tempfile(fileext = ".rds")
    saveRDS(demo_l(), f)
    session$setInputs(bundle_path = paste(f, "; missing.rds"),
                      load_bundle_path = 1)
    expect_equal(bundle_modes(st$bundles), "legacy")
    session$setInputs(bundle_files = data.frame(name = "b.rds", size = 1,
                                                type = "", datapath = f))
    expect_equal(bundle_modes(st$bundles), "legacy")
    # household data from an rds profile, then build bundles
    fp <- tempfile(fileext = ".rds")
    saveRDS(demo_profile(), fp)
    session$setInputs(profile_path = fp, load_profile_path = 1)
    expect_s3_class(st$profile, "spc_profile")
    session$setInputs(profile_file = data.frame(name = "p.rds", size = 1,
                                                type = "", datapath = fp))
    session$setInputs(build_modes = "corrected", build = 1)
    expect_equal(bundle_modes(st$bundles), c("corrected", "legacy"))
  })
})

test_that("mod_data imports CSV, EHCVM and legacy files", {
  st <- app_state()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(RegionSPC::waemu_synthetic, f, row.names = FALSE)
  testServer(mod_data_server, args = list(state = st), {
    session$setInputs(csv_file = data.frame(name = "x.csv", size = 1,
                                            type = "", datapath = f))
    expect_match(as.character(output$csv_mapping$html), "hhweight")
    m <- guess_csv_mapping(names(RegionSPC::waemu_synthetic))
    do.call(session$setInputs, stats::setNames(as.list(m),
                                               paste0("map_", names(m))))
    session$setInputs(csv_bloc = "Toy", csv_import = 1)
    expect_equal(attr(st$profile, "bloc"), "Toy")
    # a non-WAEMU bloc builds the corrected bundle only, without spec
    session$setInputs(build_modes = c("corrected", "legacy"), build = 1)
    expect_equal(bundle_modes(st$bundles), "corrected")
    expect_null(st$bundles$corrected$policy)
    st$profile <- NULL
    session$setInputs(ehcvm_files = data.frame(name = "w.csv", size = 1,
                                               type = "", datapath = f))
    expect_equal(nrow(st$profile), nrow(RegionSPC::waemu_synthetic))
    session$setInputs(legacy_path = "no/such/file.RData", legacy_load = 1)
    session$setInputs(clear = 1)
    session$setInputs(build = 2)
    expect_length(bundle_modes(st$bundles), 0)
  })
})

test_that("mod_data edits the bloc specification", {
  st <- app_state()
  testServer(mod_data_server, args = list(state = st), {
    session$setInputs(spec_name = "WAEMU")
    session$flushReact()
    out_ok(output$spec_lines)
    out_ok(output$spec_countries)
    out_ok(output$spec_regions)
    session$setInputs(spec_lines_cell_edit = list(row = 1, col = 2,
                                                  value = "250000"))
    expect_equal(st$spec$poverty_lines$poverty_line[1], 250000)
    expect_match(output$spec_message, "updated")
    session$setInputs(spec_lines_cell_edit = list(row = 1, col = 2,
                                                  value = "-5"))
    expect_match(output$spec_message, "Not applied")
    expect_equal(st$spec$poverty_lines$poverty_line[1], 250000)
    session$setInputs(spec_countries_cell_edit = list(row = 1, col = 1,
                                                      value = "Benin (B)"))
    expect_equal(st$spec$countries$name[1], "Benin (B)")
    session$setInputs(spec_regions_cell_edit = list(row = 1, col = 2,
                                                    value = "Renamed"))
    expect_true("Renamed" %in% st$spec$regions$region)
    session$setInputs(spec_reset = 1)
    expect_false("Renamed" %in% st$spec$regions$region)
    y <- tempfile(fileext = ".yml")
    sp <- RegionSPC::bloc_waemu()
    sp$name <- "WAEMU2"
    RegionSPC::write_bloc_spec(sp, y)
    session$setInputs(spec_yaml = data.frame(name = "s.yml", size = 1,
                                             type = "", datapath = y))
    expect_equal(st$spec$name, "WAEMU2")
    bad <- tempfile(fileext = ".yml")
    writeLines("name: [", bad)
    session$setInputs(spec_yaml = data.frame(name = "b.yml", size = 1,
                                             type = "", datapath = bad))
    expect_match(output$spec_message, "Not read")
    expect_true(file.exists(output$spec_download))
  })
})

test_that("mod_profiles with and without household data", {
  st <- demo_state()
  testServer(mod_profiles_server, args = list(state = st), {
    session$setInputs(weighted = FALSE, lorenz_by = "country_year",
                      hist_log = TRUE, bins = 30)
    out_ok(output$table3)
    out_ok(output$hist)
    out_ok(output$lorenz)
    expect_match(output$households, "Total")
    out_ok(output$lines)
    out_ok(output$units)
    expect_null(output$note)
  })
  st2 <- demo_state(profile = FALSE)
  testServer(mod_profiles_server, args = list(state = st2), {
    session$setInputs(weighted = TRUE, bins = 30)
    expect_error(output$table3, "No household data")
    expect_error(output$hist, "No household data")
    expect_match(output$households, "Total")
    expect_match(as.character(output$note$html), "No household data")
  })
  testServer(mod_profiles_server, args = list(state = app_state()), {
    expect_error(output$households, "No results bundle")
  })
})

test_that("mod_phase1 maps, charts, tables and the legacy toggle", {
  st <- demo_state()
  testServer(mod_phase1_server, args = list(state = st), {
    session$setInputs(mode = "corrected", level = "region", index = "fgt0",
                      profile = "2021", overlay = "calibrated")
    out_ok(output$map)
    out_ok(output$chart)
    out_ok(output$funnel)
    out_ok(output$table)
    out_ok(output$counts)
    expect_match(as.character(output$centre$html), "Centre line")
    expect_true(file.exists(output$download))
    session$setInputs(profile = "change")
    out_ok(output$map)
    expect_error(output$funnel, "levels of one profile")
    session$setInputs(level = "country", profile = "2018")
    out_ok(output$map)
    expect_error(output$funnel, "drawn for regions")
    session$setInputs(mode = "legacy", level = "region", index = "foster1",
                      profile = "2021", overlay = "calibrated")
    out_ok(output$map)
    expect_match(as.character(output$centre$html), "no calibrated flags")
    session$setInputs(index = "fgt0")
    expect_error(output$map, "Choose an index")
  })
  b <- demo_c()
  b$geometry <- NULL
  testServer(mod_phase1_server, args = list(state = app_state(list(b))), {
    session$setInputs(level = "region", index = "gini", profile = "2018",
                      overlay = "rule")
    expect_error(output$map, "geometry")
    out_ok(output$chart)
  })
  testServer(mod_phase1_server, args = list(state = app_state()), {
    session$setInputs(level = "region")
    expect_error(output$map, "No results bundle")
    expect_null(output$mode_ui)
  })
})

test_that("mod_tests shows the stored tests", {
  st <- demo_state()
  testServer(mod_tests_server, args = list(state = st), {
    session$setInputs(mode = "corrected", set = "change", method = "anova",
                      index = "all", sig_only = FALSE)
    out_ok(output$table)
    expect_match(output$title, "growth rates")
    for (m in c("welch", "tukey", "games_howell")) {
      session$setInputs(method = m)
      out_ok(output$table)
    }
    session$setInputs(sig_only = TRUE, index = "gini")
    out_ok(output$table)
    expect_true(file.exists(output$download))
    session$setInputs(set = "level")
    expect_match(output$title, "latest profile")
  })
  testServer(mod_tests_server, args = list(state = app_state(
    list(bare_bundle()))), {
    session$setInputs(set = "level", method = "anova")
    expect_error(output$table, "does not hold")
  })
})

test_that("mod_register filters and exports", {
  st <- demo_state()
  testServer(mod_register_server, args = list(state = st), {
    session$setInputs(mode = "corrected", which = "rule",
                      priority = c("3", "2", "1"), country = "all")
    out_ok(output$table)
    out_ok(output$plot)
    expect_match(as.character(output$info$html), "regions in the register")
    f <- output$download
    d <- utils::read.csv(f)
    expect_equal(nrow(d), nrow(register_table(demo_c())))
    session$setInputs(priority = "3")
    d3 <- utils::read.csv(output$download)
    expect_true(all(d3$priority == 3))
    session$setInputs(mode = "legacy", which = "calibrated")
    expect_error(output$table, "calibrated register")
  })
})

test_that("mod_phase2 shows the stored extract and degrades", {
  st <- demo_state()
  testServer(mod_phase2_server, args = list(state = st), {
    session$setInputs(mode = "corrected", source = "stored", param = "tau",
                      probs = "probs_mean")
    out_ok(output$map)
    out_ok(output$regional)
    expect_match(output$table7, "AIC")
    out_ok(output$percent)
    out_ok(output$probs_table)
    expect_error(output$smooths, "age smooths")
    expect_match(as.character(output$info$html), "demo_light_N")
    expect_true(file.exists(output$download))
    session$setInputs(param = "effect_mu1")
    out_ok(output$map)
    session$setInputs(probs = "probs_pl")
    expect_error(output$probs_table, "joint probabilities")
    # the legacy demo bundle has no Phase II extract
    session$setInputs(mode = "legacy")
    expect_error(output$table7, "Phase II extract")
    # a new fit (as returned by phase2_fit) is shown like a stored extract
    session$setInputs(source = "fit")
    expect_error(output$table7, "No new fit yet")
    st$fit <- demo_c()$mplpms
    session$setInputs(mode = "corrected", param = "tau")
    expect_match(output$table7, "AIC")
    out_ok(output$fit_status)
  })
  st2 <- demo_state(profile = FALSE)
  testServer(mod_phase2_server, args = list(state = st2), {
    expect_match(as.character(output$fit_status$html), "household data")
    session$setInputs(run = 1)
    expect_null(st2$fit)
  })
})

test_that("mod_link filters Tables 8 and 10", {
  st <- demo_state()
  testServer(mod_link_server, args = list(state = st), {
    session$setInputs(mode = "corrected", country = "all", region = "all",
                      columns = "summary")
    out_ok(output$link)
    out_ok(output$policy)
    out_ok(output$rules)
    expect_match(as.character(output$readings$html), "flagged regions")
    lk <- link_table(demo_c())
    session$setInputs(country = lk$country[1], region = lk$region[1],
                      columns = "all")
    d <- utils::read.csv(output$dl_link)
    expect_equal(nrow(d), 1)
    p <- utils::read.csv(output$dl_policy)
    expect_true(all(p$region == lk$region[1]))
    session$setInputs(country = "all", region = "NoSuchRegion")
    expect_match(as.character(output$readings$html), "No region matches")
    session$setInputs(mode = "legacy")
    expect_error(output$link, "Table 8")
    out_ok(output$policy)
  })
})

test_that("mod_sensitivity reads stored results and runs light analyses", {
  d <- tempfile()
  dir.create(d)
  utils::write.csv(data.frame(region = "A", tau = 0.3),
                   file.path(d, "p5_local_copula_region.csv"),
                   row.names = FALSE)
  writeLines("Summary of the limits", file.path(d, "p5_summary_limits.txt"))
  st <- demo_state()
  testServer(mod_sensitivity_server, args = list(state = st), {
    session$setInputs(mode = "corrected", dir = "")
    expect_match(as.character(output$result_view$html), "No stored")
    out_ok(output$catalog)
    session$setInputs(dir = d, scan = 1)
    session$setInputs(result = "p5_local_copula_region")
    out_ok(output$result_table)
    session$setInputs(result = "p5_summary_limits")
    expect_match(as.character(output$result_view$html),
                 "Summary of the limits")
    session$setInputs(run_rules = 1)
    out_ok(output$rules)
    session$setInputs(f_index = "fgt0", f_profile = "2021")
    out_ok(output$funnel)
    session$setInputs(nsim = 50, run_arl = 1)
    out_ok(output$arl)
    session$setInputs(run_adj = 1)
    expect_match(output$adjacency, "queen")
    session$setInputs(run_welfare = 1)
    out_ok(output$welfare)
  })
  st2 <- demo_state(profile = FALSE)
  testServer(mod_sensitivity_server, args = list(state = st2), {
    session$setInputs(run_welfare = 1)
    expect_error(output$welfare, "No household data")
  })
})

test_that("mod_reports checks inputs and handles a missing Quarto", {
  st <- demo_state()
  noq <- list(available = FALSE, path = NA, message = "not found")
  testServer(mod_reports_server, args = list(state = st, quarto = noq), {
    expect_match(as.character(output$quarto$html), "Quarto")
    session$setInputs(mode = "corrected", type = "bloc", lang = "en",
                      format = "html", render = 1)
    expect_match(as.character(output$message$html), "Quarto")
    session$setInputs(type = "national", country = "", render = 2)
    expect_match(as.character(output$message$html), "Choose a country")
  })
  testServer(mod_reports_server, args = list(state = app_state(),
                                             quarto = noq), {
    session$setInputs(type = "bloc", render = 1)
    expect_match(as.character(output$message$html), "No results bundle")
  })
  q <- quarto_status()
  skip_if_not(q$available, "Quarto is not installed")
  testServer(mod_reports_server, args = list(state = st, quarto = q), {
    session$setInputs(mode = "corrected", type = "technical", lang = "en",
                      format = "html", render = 1)
    expect_match(as.character(output$message$html), "Rendered")
    expect_true(file.exists(output$download))
    expect_match(output$history, "technical")
  })
})

test_that("mod_errata compares the two bundles", {
  st <- demo_state()
  testServer(mod_errata_server, args = list(state = st), {
    session$setInputs(component = "summary", level = "all", changed = TRUE,
                      s_index = "fgt0", s_year = "2021")
    out_ok(output$table)
    expect_match(as.character(output$headline$html), "Register")
    out_ok(output$scatter)
    for (k in c("indices", "signals", "register", "anova")) {
      session$setInputs(component = k)
      out_ok(output$table)
    }
    session$setInputs(component = "link")
    expect_error(output$table, "link")
    session$setInputs(component = "mplpms")
    expect_error(output$table, "mplpms")
    session$setInputs(component = "indices", level = "country")
    expect_true(file.exists(output$download))
  })
  testServer(mod_errata_server, args = list(state = demo_state(
    legacy = FALSE)), {
    session$setInputs(component = "summary")
    expect_error(output$table, "load both")
  })
})

test_that("mod_about shows versions", {
  testServer(mod_about_server, args = list(state = app_state()), {
    expect_match(output$versions, "RegionSPCapp")
  })
})

test_that("the app server wires every module", {
  testServer(regionspc_server(demo = TRUE), {
    session$flushReact()
    expect_true(TRUE)
  })
})
