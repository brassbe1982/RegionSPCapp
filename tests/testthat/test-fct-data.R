test_that("strings translate and fall back", {
  expect_equal(tr("tab_register", "fr"), "Registre")
  expect_equal(tr("tab_register"), "Register")
  expect_equal(tr("no_such_key", "fr"), "no_such_key")
  st <- RegionSPCapp:::.app_strings()
  expect_false(anyDuplicated(st$key) > 0)
  expect_true(all(nzchar(st$en)) && all(nzchar(st$fr)))
})

test_that("demonstration bundles and profile load", {
  b <- demo_c()
  expect_s3_class(b, "spc_bundle")
  expect_equal(b$meta$mode, "corrected")
  expect_equal(demo_l()$meta$mode, "legacy")
  p <- demo_profile()
  expect_s3_class(p, "spc_profile")
  expect_gt(nrow(p), 1000)
  # aggregates only
  v <- validate_bundle(b)
  expect_equal(v$status[v$check == "aggregates only"], "ok")
})

test_that("bundles are held by mode", {
  bb <- add_bundle(list(), demo_l())
  expect_equal(bundle_modes(bb), "legacy")
  bb <- add_bundle(bb, demo_c())
  expect_equal(bundle_modes(bb), c("corrected", "legacy"))
  expect_error(add_bundle(bb, list()), "Not an spc_bundle")
})

test_that("bundle files are read with readable errors", {
  f <- tempfile(fileext = ".rds")
  saveRDS(demo_c(), f)
  expect_s3_class(read_bundle_file(f), "spc_bundle")
  saveRDS(data.frame(a = 1), f)
  expect_error(read_bundle_file(f), "does not hold an spc_bundle")
  writeLines("not rds", f)
  expect_error(read_bundle_file(f), "could not be read")
})

test_that("bundle summary, parts and validation", {
  b <- demo_c()
  s <- bundle_summary(b)
  expect_equal(s$value[s$item == "Mode"], "corrected")
  expect_equal(nrow(bundle_summary(NULL)), 0)
  pa <- bundle_parts(b)
  expect_false(pa$available[pa$part == "microdata"])
  expect_true(pa$available[pa$part == "microdata"] ==
                FALSE)
  expect_true(bundle_parts(b, demo_profile())$available[9])
  v <- validate_bundle(b)
  expect_true(all(c("check", "status", "detail") %in% names(v)))
  expect_false(any(v$status == "problem"))
  expect_equal(validate_bundle(list())$status, "problem")
  b2 <- bare_bundle()
  b2$geometry <- NULL
  v2 <- validate_bundle(b2)
  expect_equal(v2$status[v2$check == "geometry"], "note")
  expect_equal(v2$status[v2$check == "part: mplpms"], "note")
})

test_that("profile validation", {
  v <- validate_profile(demo_profile())
  expect_equal(v$status[v$check == "profiles (years)"], "ok")
  expect_equal(validate_profile(data.frame())$status, "problem")
})

test_that("profiles are read from rds files", {
  f <- tempfile(fileext = ".rds")
  saveRDS(demo_profile(), f)
  expect_s3_class(read_profile_rds(f), "spc_profile")
  saveRDS(as.data.frame(RegionSPC::waemu_synthetic), f)
  expect_s3_class(read_profile_rds(f), "spc_profile")
  saveRDS(1:3, f)
  expect_error(read_profile_rds(f), "data frame")
})

test_that("CSV mapping and import", {
  d <- RegionSPC::waemu_synthetic
  m <- guess_csv_mapping(names(d))
  expect_equal(m[["weight"]], "hhweight")
  expect_equal(m[["food"]], "dali")
  expect_equal(m[["strata"]], "")
  f <- tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  p <- import_csv_profile(f, m, bloc = "Toy")
  expect_s3_class(p, "spc_profile")
  expect_equal(attr(p, "bloc"), "Toy")
  m2 <- m
  m2[["weight"]] <- ""
  expect_error(import_csv_profile(f, m2), "weight")
})

test_that("raw EHCVM files are harmonised", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(RegionSPC::waemu_synthetic, f, row.names = FALSE)
  p <- suppressWarnings(import_ehcvm_profile(f))
  expect_s3_class(p, "spc_profile")
  expect_equal(nrow(p), nrow(RegionSPC::waemu_synthetic))
})

test_that("the legacy RData import wraps the core", {
  sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0),
    c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
  WAEMUDatPanl <- data.frame(NAME_2 = rep(c("A", "B"), each = 3),
    GID_0 = "BFA", region_2 = rep(c("1", "2"), each = 3), year = 2018,
    hhweight = 1, grappe = 1:6, milieu = 1, vague = 1, dali = 2e5,
    dnal = 1e5, dtot = 3e5, hhsize = 2, zref = 194628.8, pcexp = 1.4e5)
  WAEMUDatPanl$geometry <- sf::st_sfc(rep(list(sq(0), sq(1)), each = 3))
  f <- tempfile(fileext = ".RData")
  save(WAEMUDatPanl, file = f)
  p <- import_legacy_profile(f)
  expect_s3_class(p, "spc_profile")
  expect_equal(nrow(p), 6)
})

test_that("bundles are built from household data", {
  bb <- build_bundles(demo_profile())
  expect_equal(sort(names(bb)), c("corrected", "legacy"))
  expect_equal(bb$legacy$meta$mode, "legacy")
  expect_false(is.null(bb$corrected$policy))
  b0 <- build_bundles(demo_profile(), spec = NULL, modes = "corrected")
  expect_null(b0$corrected$policy)
})

test_that("bloc specifications round-trip through tables", {
  sp <- RegionSPC::bloc_waemu()
  st <- spec_tables(sp)
  expect_named(st, c("info", "countries", "regions", "poverty_lines"))
  s2 <- spec_from_tables(st, base = sp)
  expect_s3_class(s2, "bloc_spec")
  expect_equal(s2$poverty_lines, sp$poverty_lines)
  st$poverty_lines$poverty_line[1] <- -1
  expect_error(spec_from_tables(st), "positive")
  bs <- spec_tables(demo_c()$spec)
  expect_null(bs$regions)
  expect_error(spec_from_tables(bs), "crosswalk")
  expect_null(spec_tables(NULL))
  expect_identical(RegionSPCapp:::.coerce_cell(1L, "4"), 4L)
  expect_identical(RegionSPCapp:::.coerce_cell(1.5, "4.5"), 4.5)
  expect_identical(RegionSPCapp:::.coerce_cell("a", 3), "3")
})
