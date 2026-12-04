test_that("Table 3 descriptives and bundle records", {
  t3 <- table3_descriptives(demo_profile())
  expect_true(all(c("variable", "statistic", "2018", "2021") %in% names(t3)))
  expect_equal(t3$variable[1], "Households")
  expect_true("Head's highest diploma" %in% t3$variable)
  expect_true(any(grepl("mean", t3$statistic)))
  t3w <- table3_descriptives(demo_profile(), weighted = TRUE)
  expect_equal(dim(t3w), dim(t3))
  expect_error(table3_descriptives(demo_profile(), by = "nope"), "not found")
  b <- demo_c()
  hh <- bundle_households(b)
  expect_equal(hh$country[nrow(hh)], "Total")
  expect_equal(sum(hh$n_2018[-nrow(hh)]), hh$n_2018[nrow(hh)])
  pl <- bundle_poverty_lines(demo_l())
  expect_true("line_used_legacy" %in% names(pl))
  expect_false("line_used_legacy" %in% names(bundle_poverty_lines(b)))
  expect_equal(nrow(bundle_units(b)), nrow(b$units))
  b$meta$profile$households <- NULL
  expect_null(bundle_households(b))
})

test_that("index labels and naming across modes", {
  expect_equal(index_label(c("fgt0", "xyz")), c("FGT(0) headcount", "xyz"))
  expect_equal(RegionSPCapp:::.match_index("foster1", "corrected"), "fgt0")
  expect_equal(RegionSPCapp:::.match_index("fgt0", "legacy"), "foster1")
  expect_equal(RegionSPCapp:::.match_index("gini", "legacy"), "Gini")
  expect_true(is.na(RegionSPCapp:::.match_index("foster0", "corrected")))
  expect_null(RegionSPCapp:::.match_index(NULL, "legacy"))
})

test_that("Phase I data, centre lines, tables and maps", {
  b <- demo_c()
  expect_true("fgt0" %in% index_choices(b))
  expect_equal(unname(utils::tail(profile_choices(b), 1)), "change")
  expect_length(index_choices(bare_bundle(), "nolevel"), 0)
  d <- phase1_data(b, "fgt0", "2021")
  expect_true(all(c("value", "se", "centre", "flag_rule", "flag_cal") %in%
                    names(d)))
  expect_equal(d$flag_rule, d$value > d$centre)
  g <- phase1_data(b, "gini", "change")
  expect_true(all(g$centre == 0))
  expect_equal(phase1_centre(b, "gini", "change"), 0)
  expect_equal(phase1_centre(b, "fgt0", "2021"), d$centre[1])
  # legacy bundles have no calibrated flags
  dl <- phase1_data(demo_l(), "foster1", "2018")
  expect_true(all(is.na(dl$flag_cal)))
  expect_error(phase1_data(b, "nope", "2021"), "not in the bundle")
  expect_error(phase1_data(b, "fgt0", "1999"), "not in the bundle")
  expect_error(phase1_data(b, "fgt0", "2021", "nolevel"), "no nolevel")
  n <- phase1_data(b, "fgt0", "2021", "country")
  expect_false("region" %in% names(n))
  tab <- phase1_table(b, "fgt0", "2021")
  expect_false(is.unsorted(rev(tab$value), na.rm = TRUE))
  for (ov in c("rule", "calibrated", "none")) {
    m <- phase1_leaflet(b, "fgt0", "2021", overlay = ov)
    expect_s3_class(m, "leaflet")
  }
  expect_s3_class(phase1_leaflet(b, "gini", "change", "country"), "leaflet")
  gn <- phase1_geometry(b, "country")
  expect_equal(nrow(gn), length(unique(b$geometry$country)))
  b2 <- b
  b2$geometry <- NULL
  expect_null(phase1_leaflet(b2, "fgt0", "2021"))
  expect_null(phase1_geometry(b2))
  fc <- flag_counts(b)
  expect_equal(nrow(fc), length(index_choices(b)) * length(profile_choices(b)))
  expect_true(all(is.na(flag_counts(demo_l())$flagged_calibrated)))
})

test_that("test, register, link and policy tables", {
  b <- demo_c()
  ts <- test_sets(b)
  expect_setequal(unname(ts), c("level", "change"))
  expect_length(test_sets(bare_bundle()), 0)
  a <- test_table(b, "change", "anova")
  expect_true(all(c("F", "p") %in% names(a)))
  expect_equal(unique(test_table(b, "level", "tukey", index = "gini")$index),
               "gini")
  expect_null(test_table(bare_bundle(), "level", "anova"))
  r <- register_table(b)
  expect_gt(nrow(r), 0)
  r3 <- register_table(b, priority = 3)
  expect_true(all(r3$priority == 3))
  cc <- r$country[1]
  expect_true(all(register_table(b, country = cc)$country == cc))
  expect_null(register_table(demo_l(), "calibrated"))
  expect_null(register_table(bare_bundle()))
  expect_true(length(bundle_countries(b)) >= 2)
  expect_true(all(bundle_regions(b, cc) %in%
                    b$units$region[b$units$country == cc]))
  lk <- link_table(b)
  expect_true(all(c("country", "region", "reading") %in% names(lk)))
  expect_gt(ncol(link_table(b, columns = "all")), ncol(lk))
  expect_true(all(link_table(b, country = lk$country[1])$country ==
                    lk$country[1]))
  expect_null(link_table(bare_bundle()))
  pu <- policy_table(b, "units")
  expect_true("instrument" %in% names(pu))
  expect_gt(nrow(policy_table(b, "rules")), 0)
  expect_null(policy_table(bare_bundle()))
})

test_that("Phase II extracts", {
  b <- demo_c()
  ex <- b$mplpms
  ch <- phase2_choices(ex)
  expect_true(all(c("tau", "effect_mu1") %in% ch))
  expect_length(phase2_choices(list()), 0)
  t7 <- phase2_table(ex)
  expect_true(all(c("AIC", "tau") %in% t7$statistic))
  expect_null(phase2_table(list()))
  r <- phase2_regional(ex, "tau", b$units)
  expect_false(anyNA(r$country))
  e <- phase2_regional(ex, "effect_mu1", b$units)
  expect_true(all(c("lower", "upper", "significant") %in% names(e)))
  expect_error(phase2_regional(ex, "nope"), "No regional parameter")
  expect_error(phase2_regional(ex, "effect_zz"), "No regional effect")
  expect_error(phase2_regional(list(), "tau"), "no regional results")
  # effects map the identified regional total when the extract has totals
  # (RegionSPC 0.1.0), and fall back to the raw MRF term otherwise
  tx <- ex
  tx$regional$totals <- data.frame(
    parameter = "mu1", region_id = as.character(b$units$region_id),
    total = 1, total_se = 0.1, total_lower = 0.8, total_upper = 1.2,
    within = -1, within_se = 0.1, within_lower = -1.2, within_upper = -0.8)
  expect_true(all(phase2_regional(tx, "effect_mu1")$value == 1))
  expect_true(all(phase2_regional(tx, "effect_mu1",
                                  effect = "within")$value == -1))
  expect_equal(phase2_regional(tx, "effect_mu1", effect = "mrf")$value,
               e$value[match(phase2_regional(tx, "effect_mu1",
                                             effect = "mrf")$region_id,
                             e$region_id)])
  expect_match(names(phase2_choices(tx))[phase2_choices(tx) == "effect_mu1"],
               "total")
  expect_s3_class(phase2_leaflet(ex, "tau", b$geometry, b$units), "leaflet")
  expect_s3_class(phase2_leaflet(ex, "effect_mu2", b$geometry), "leaflet")
  expect_null(phase2_leaflet(ex, "tau", NULL))
  expect_false(is.null(phase2_extra(ex, "percent")))
  # intercepts are log levels: no percentage effect, also for bundles saved
  # before RegionSPC 0.1.0 (which stored 100 (exp(b) - 1), about 4e7 %)
  pc <- phase2_extra(ex, "percent")
  ic <- pc$term == "(Intercept)"
  expect_true(any(ic))
  expect_true(all(is.na(as.matrix(pc[ic, c("percent", "percent_lower",
                                           "percent_upper")]))))
  expect_true(all(is.finite(pc$percent[!ic])))
  expect_true(all(is.finite(pc$estimate[ic])))
  old <- ex
  old$regional$percent$percent[old$regional$percent$term ==
                                 "(Intercept)"] <- 4.4e7
  po <- phase2_extra(old, "percent")
  expect_true(all(is.na(po$percent[po$term == "(Intercept)"])))
  expect_equal(po$percent[po$term != "(Intercept)"], pc$percent[!ic])
  expect_false(is.null(phase2_extra(ex, "probs_mean")))
  expect_null(phase2_extra(ex, "probs_pl"))
  expect_null(phase2_smooth_plot(ex))
  sm <- list(smooths = list(age = data.frame(
    parameter = "mu1", age = 20:30, estimate = 0, lower = -1, upper = 1)))
  expect_s3_class(phase2_smooth_plot(sm), "ggplot")
  expect_false(phase2_fit_ready(NULL)$ok)
  expect_true(phase2_fit_ready(demo_profile())$ok)
})

test_that("a background Phase II fit returns an extract", {
  skip_on_cran()
  # a small simulated bloc: 2 countries x 3 regions
  sim <- RegionSPC::simulate_bloc(n_countries = 2, regions_per_country = 3,
                                  ea_per_region = 5, hh_per_ea = 6,
                                  population_seed = 1, seed = 2,
                                  truth = FALSE)
  p <- RegionSPC::as_profile(sim, region_id = "region_id", strata = "strata")
  g <- attr(sim, "truth")$geometry
  m <- phase2_fit_async(p, n = NULL, iterlimsp = 3, geometry = g)
  res <- mirai::call_mirai(m)$data
  expect_false(mirai::is_error_value(res))
  expect_true(all(c("table", "regional", "settings") %in% names(res)))
  expect_s3_class(res$regional, "mplpms_regional")
  expect_true("tau" %in% phase2_choices(res))
})

test_that("sensitivity helpers", {
  cat <- limitation_catalog()
  expect_equal(nrow(cat), 8)
  d <- tempfile()
  dir.create(d)
  utils::write.csv(data.frame(region = "A", tau = 0.3),
                   file.path(d, "p5_local_copula_region.csv"),
                   row.names = FALSE)
  writeLines("summary text", file.path(d, "p5_summary_limits.txt"))
  sr <- stored_results(d)
  expect_named(sr, c("p5_local_copula_region", "p5_summary_limits"))
  b <- demo_c()
  b$limitations <- list(extra = data.frame(x = 1))
  expect_true("bundle: extra" %in% names(stored_results("", b)))
  expect_length(stored_results(NULL), 0)
  st <- limitation_status(sr)
  expect_match(st$stored_files[st$section == "5.2.3"], "local_copula")
  expect_equal(st$stored_files[st$section == "5.2.2"], "none")
  rs <- rule_sensitivity(demo_c(), centres = "mean", alphas = c(0.05, 0.1))
  expect_true(all(c("S2_2021", "S2cal_2021", "S3", "S3_calibrated") %in%
                    names(rs)))
  rl <- rule_sensitivity(demo_l(), centres = "median", alphas = 0.05)
  expect_true(all(is.na(rl$S3_calibrated)))
  expect_error(rule_sensitivity(bare_bundle()[setdiff(
    names(bare_bundle()), "indices")]), "no regional indices")
  ft <- funnel_table(demo_c(), "fgt0", "2021")
  expect_true("outside" %in% names(ft))
  at <- arl_table(methods = "shewhart", shifts = c(0, 3), nsim = 50)
  expect_equal(nrow(at), 2)
  expect_gt(at$arl[1], at$arl[2])
  ad <- adjacency_summary(demo_c()$geometry, types = c("queen", "knn"))
  expect_equal(ad$type, c("queen", "knn"))
  expect_null(adjacency_summary(NULL))
  ws <- welfare_sensitivity(demo_profile())
  expect_true(all(c("value_nominal", "value_real") %in% names(ws)))
  p0 <- demo_profile()
  p0$pcexp <- NA_real_
  expect_null(welfare_sensitivity(p0))
})

test_that("reports and errata helpers", {
  q <- quarto_status()
  expect_type(q$available, "logical")
  bb <- list(corrected = demo_c())
  expect_match(report_check("bloc", list(), "corrected"), "No bundle")
  expect_match(report_check("errata", bb), "both")
  expect_match(report_check("national", bb), "country")
  expect_match(report_check("regional_brief", bb, country = "BFA"), "region")
  expect_equal(report_check("bloc", bb), "")
  expect_error(make_report("errata", bb), "both")
  withr::with_envvar(c(QUARTO_PATH = "", PATH = ""), {
    expect_type(quarto_status()$message, "character")
  })
  er <- errata_compare(demo_l(), demo_c())
  expect_s3_class(er, "spc_errata")
  s <- errata_table(er, "summary")
  expect_true("changed" %in% names(s))
  ri <- errata_table(er, "indices", level = "region", changed_only = TRUE)
  expect_true(all(ri$level == "region"))
  rg <- errata_table(er, "register", changed_only = TRUE)
  expect_false(any(rg$status == "kept"))
  sg <- errata_table(er, "signals", changed_only = TRUE)
  expect_true(all(sg$changed))
  expect_null(errata_table(er, "mplpms"))
  expect_s3_class(errata_scatter(er, "fgt0", "2021"), "ggplot")
  expect_s3_class(errata_scatter(er, "gini", "growth"), "ggplot")
})

test_that("a report renders when Quarto is available", {
  skip_on_cran()
  q <- quarto_status()
  skip_if_not(q$available, "Quarto is not installed")
  f <- make_report("bloc", list(corrected = demo_c()), lang = "fr",
                   format = "html")
  expect_true(file.exists(f))
  expect_match(basename(f), "bloc_fr\\.html$")
})

test_that("about information", {
  a <- about_info()
  expect_match(a$citations$text[1], "10.1109/GCET68529.2025.11450624")
  expect_match(a$citations$text[2], "under review")
  expect_match(a$funder, "RCCM BF-OUA-01-2026-B13-02466")
  expect_true(any(grepl("ODbL", a$licences)))
  v <- app_versions()
  expect_equal(v$component[1], "RegionSPCapp")
})
