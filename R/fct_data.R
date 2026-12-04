# Data loading, validation and the bloc specification (pure functions).

#' Demonstration bundles and profile
#'
#' The demonstration uses `RegionSPC::waemu_synthetic`, simulated
#' households with the structure of the WAEMU surveys (no real household
#' record). `demo_bundle()` reads the small results bundles shipped in
#' `inst/extdata` (built from these synthetic households by
#' `data-raw/demo_bundles.R`); `demo_profile()` harmonises the synthetic
#' households into an `spc_profile`.
#'
#' @param mode `"corrected"` or `"legacy"`.
#' @return `demo_bundle()`: an `spc_bundle`. `demo_profile()`: an
#'   `spc_profile`.
#' @export
#' @examples
#' b <- demo_bundle()
#' b$meta$mode
#' nrow(demo_profile())
demo_bundle <- function(mode = c("corrected", "legacy")) {
  mode <- match.arg(mode)
  f <- system.file("extdata", paste0("demo_bundle_", mode, ".rds"),
                   package = "RegionSPCapp")
  if (!nzchar(f)) stop("Demonstration bundle not found.", call. = FALSE)
  RegionSPC::read_bundle(f)
}

#' @rdname demo_bundle
#' @export
demo_profile <- function() {
  suppressWarnings(RegionSPC::harmonise_profiles(
    RegionSPC::read_ehcvm_welfare_df(RegionSPC::waemu_synthetic)))
}

#' Hold bundles by computation mode
#'
#' The app holds at most one corrected and one legacy bundle. `add_bundle()`
#' puts a bundle in the slot of its mode (`b$meta$mode`), replacing any
#' bundle of the same mode; `bundle_modes()` lists the filled slots.
#'
#' @param bundles A list with elements `corrected` and `legacy` (either may
#'   be `NULL`).
#' @param b An `spc_bundle`.
#' @return `add_bundle()`: the updated list. `bundle_modes()`: a character
#'   vector, corrected first.
#' @export
#' @examples
#' bb <- add_bundle(list(), demo_bundle("legacy"))
#' bundle_modes(bb)
add_bundle <- function(bundles, b) {
  if (!.is_bundle(b)) stop("Not an spc_bundle.", call. = FALSE)
  mode <- if (identical(b$meta$mode, "legacy")) "legacy" else "corrected"
  bundles[[mode]] <- b
  bundles
}

#' @rdname add_bundle
#' @export
bundle_modes <- function(bundles) {
  m <- c("corrected", "legacy")
  m[vapply(m, function(k) !is.null(bundles[[k]]), logical(1))]
}

#' Read a saved bundle with a readable error
#'
#' @param path Path of an rds file written by `RegionSPC::save_bundle()`.
#' @return An `spc_bundle`; an error with a short message otherwise.
#' @export
#' @examples
#' f <- system.file("extdata", "demo_bundle_corrected.rds",
#'                  package = "RegionSPCapp")
#' read_bundle_file(f)$meta$mode
read_bundle_file <- function(path) {
  b <- tryCatch(readRDS(path), error = function(e)
    stop("The file could not be read as an rds file.", call. = FALSE))
  if (!.is_bundle(b))
    stop("The file does not hold an spc_bundle (see RegionSPC::save_bundle()).",
         call. = FALSE)
  b
}

#' Summary of a results bundle
#'
#' @param b An `spc_bundle`.
#' @return A data frame with columns `item` and `value`.
#' @export
#' @examples
#' bundle_summary(demo_bundle())
bundle_summary <- function(b) {
  if (!.is_bundle(b)) return(data.frame(item = character(),
                                        value = character()))
  m <- b$meta
  yrs <- .bundle_years(b)
  hh <- m$profile$households
  v <- c(
    Bloc = b$spec$name %||% "bloc",
    Mode = m$mode %||% "?",
    Profiles = paste(yrs, collapse = ", "),
    Countries = if (!is.null(b$units)) length(unique(b$units$country)) else
      NA,
    Regions = if (!is.null(b$units)) nrow(b$units) else NA,
    Households = if (!is.null(hh)) format(sum(hh$n), big.mark = ",") else
      "not recorded",
    Indices = paste(unique(as.data.frame(b$signals$region %||%
                                           b$signals$country)$index),
                    collapse = ", "),
    Steps = paste(m$steps, collapse = ", "),
    Skipped = if (length(m$skipped)) paste(m$skipped, collapse = "; ") else
      "none",
    `Phase II` = if (!is.null(b$mplpms)) b$mplpms$name %||% "extract" else
      "absent",
    Created = m$created %||% "?",
    `RegionSPC version` = unname(m$versions["RegionSPC"]) %||% "?")
  data.frame(item = names(v), value = as.character(v),
             stringsAsFactors = FALSE)
}

#' Parts available in a bundle (and household data)
#'
#' Lists the parts of a bundle that the tabs of the app use, so that every
#' tab can say what it can show.
#'
#' @param b An `spc_bundle` or `NULL`.
#' @param profile An optional `spc_profile` (household data).
#' @return A data frame with columns `part`, `available` and `used_by`.
#' @export
#' @examples
#' bundle_parts(demo_bundle())
bundle_parts <- function(b, profile = NULL) {
  has <- function(x) !is.null(x)
  parts <- data.frame(
    part = c("indices", "signals", "register", "tests", "mplpms", "link",
             "policy", "geometry", "microdata"),
    used_by = c("Phase I charts, Sensitivity", "Phase I charts, Errata",
                "Register", "Tests", "Phase II", "Link and policy",
                "Link and policy", "Maps", "Profiles, Phase II fit, Sensitivity"),
    stringsAsFactors = FALSE)
  parts$available <- c(
    has(b$indices$region), has(b$signals$region), has(b$register$rule),
    has(b$tests), has(b$mplpms$regional), has(b$link), has(b$policy),
    has(b$geometry), has(profile))
  parts[, c("part", "available", "used_by")]
}

# largest number of rows of any data frame inside an object
.max_rows <- function(x, depth = 0) {
  if (depth > 6) return(0)
  if (is.data.frame(x)) return(nrow(x))
  if (is.list(x)) {
    if (!length(x)) return(0)
    return(max(vapply(x, .max_rows, numeric(1), depth = depth + 1), 0))
  }
  0
}

#' Validation report of a bundle
#'
#' Checks that a bundle can be shown by the app: its class and mode, its
#' parts, the consistency of the geometry with the regions, and that it
#' holds aggregates only.
#'
#' @param b An `spc_bundle`.
#' @return A data frame with columns `check`, `status` (`"ok"`, `"note"`,
#'   `"problem"`) and `detail`.
#' @export
#' @examples
#' validate_bundle(demo_bundle())
validate_bundle <- function(b) {
  out <- list()
  add <- function(check, status, detail)
    out[[length(out) + 1]] <<- data.frame(check = check, status = status,
                                          detail = detail,
                                          stringsAsFactors = FALSE)
  if (!.is_bundle(b)) {
    add("class", "problem", "not an spc_bundle")
    return(do.call(rbind, out))
  }
  add("class", "ok", "spc_bundle")
  add("mode", if (b$meta$mode %in% c("corrected", "legacy")) "ok" else
    "problem", b$meta$mode %||% "missing")
  yrs <- .bundle_years(b)
  add("profiles", if (length(yrs) >= 2) "ok" else "note",
      paste(yrs, collapse = ", "))
  for (p in c("indices", "signals", "register", "tests", "mplpms", "link",
              "policy")) {
    there <- !is.null(b[[p]])
    add(paste("part:", p), if (there) "ok" else "note",
        if (there) "present" else "absent; the tabs that use it say so")
  }
  if (is.null(b$geometry)) {
    add("geometry", "note", "absent: maps are not drawn")
  } else {
    g <- b$geometry
    crs <- sf::st_crs(g)
    add("geometry CRS", if (is.na(crs)) "problem" else "ok",
        if (is.na(crs)) "no CRS" else crs$input %||% "set")
    if (!is.null(b$signals$region)) {
      s <- unique(as.data.frame(b$signals$region)[, c("country", "region")])
      miss <- setdiff(paste(s$country, s$region),
                      paste(g$country, g$region))
      add("regions in geometry", if (length(miss)) "problem" else "ok",
          if (length(miss)) paste("not in the geometry:",
                                  paste(utils::head(miss, 5), collapse = ", "))
          else paste(nrow(s), "regions matched"))
    }
  }
  hh <- b$meta$profile$households
  nhh <- if (!is.null(hh)) sum(hh$n) else NA
  mr <- .max_rows(b[setdiff(names(b), "geometry")])
  agg <- is.na(nhh) || mr < max(5000, nhh / 10)
  add("aggregates only", if (agg) "ok" else "problem",
      paste0("largest table: ", mr, " rows",
             if (!is.na(nhh)) paste0(" (", format(nhh, big.mark = ","),
                                     " households summarised)")))
  ver <- b$meta$versions["RegionSPC"]
  add("RegionSPC version", "ok", as.character(ver %||% "?"))
  do.call(rbind, out)
}

#' Validation report of household data
#'
#' @param p An `spc_profile` (see `RegionSPC::as_profile()`).
#' @return A data frame with columns `check`, `status` and `detail`.
#' @export
#' @examples
#' validate_profile(demo_profile())
validate_profile <- function(p) {
  out <- list()
  add <- function(check, status, detail)
    out[[length(out) + 1]] <<- data.frame(check = check, status = status,
                                          detail = detail,
                                          stringsAsFactors = FALSE)
  if (!inherits(p, "spc_profile")) {
    add("class", "problem", "not an spc_profile")
    return(do.call(rbind, out))
  }
  d <- as.data.frame(p)
  add("households", "ok", format(nrow(d), big.mark = ","))
  yrs <- sort(unique(d$year))
  add("profiles (years)", if (length(yrs) >= 2) "ok" else "problem",
      paste0(paste(yrs, collapse = ", "),
             if (length(yrs) < 2) " (two profiles are needed)"))
  add("countries", "ok", paste(sort(unique(d$country)), collapse = ", "))
  add("regions", "ok", length(unique(paste(d$country, d$region))))
  nc <- stats::aggregate(list(clusters = d$cluster),
                         list(country = d$country, region = d$region,
                              year = d$year),
                         function(x) length(unique(x)))
  few <- nc[nc$clusters < 2, ]
  add("clusters per region and year",
      if (nrow(few)) "note" else "ok",
      if (nrow(few)) paste(nrow(few), "region-years with a single cluster",
                           "(design standard errors are approximate)") else
        paste("minimum", min(nc$clusters)))
  w0 <- sum(d$weight <= 0)
  add("weights", if (w0) "note" else "ok",
      if (w0) paste(w0, "zero weights") else "all positive")
  t0 <- sum(d$total <= 0)
  add("total consumption", if (t0) "note" else "ok",
      if (t0) paste(t0, "households with zero or negative consumption") else
        "all positive")
  pl <- unique(d[, c("country", "year", "poverty_line")])
  dup <- pl[duplicated(pl[, c("country", "year")]), ]
  add("poverty lines", if (nrow(dup)) "note" else "ok",
      if (nrow(dup)) "several lines within a country and year" else
        paste(nrow(pl), "country-year lines"))
  opt <- c("pcexp", "eqadu1", "def_spa", "def_temp")
  has <- opt[vapply(opt, function(k) k %in% names(d) && any(!is.na(d[[k]])),
                    logical(1))]
  add("optional columns", "ok",
      if (length(has)) paste(has, collapse = ", ") else "none")
  do.call(rbind, out)
}

#' Read household data saved as an rds file
#'
#' Accepts an `spc_profile`, a legacy WAEMU household table (columns
#' `GID_0` and `NAME_2`, e.g. the geometry-free legacy file) or a data frame
#' in the default EHCVM layout read by `RegionSPC::as_profile()`.
#'
#' @param path Path of the rds file.
#' @return An `spc_profile`.
#' @export
#' @examples
#' f <- tempfile(fileext = ".rds")
#' saveRDS(demo_profile(), f)
#' nrow(read_profile_rds(f))
read_profile_rds <- function(path) {
  d <- readRDS(path)
  if (inherits(d, "spc_profile")) return(d)
  if (!is.data.frame(d))
    stop("The rds file does not hold a data frame.", call. = FALSE)
  if (all(c("GID_0", "NAME_2") %in% names(d)))
    return(RegionSPC::legacy_profile(d))
  RegionSPC::as_profile(d)
}

#' Column mapping of a bloc CSV
#'
#' `guess_csv_mapping()` proposes, for each column of the profile schema of
#' `RegionSPC::as_profile()`, a column of the file; `import_csv_profile()`
#' reads the file and builds the profile.
#'
#' @param columns Column names of the file.
#' @return `guess_csv_mapping()`: a named character vector (schema field ->
#'   file column, `""` when none was found).
#' @export
#' @examples
#' guess_csv_mapping(c("country", "region", "year", "hhweight", "grappe",
#'                     "hhsize", "zref", "dali", "dnal", "dtot"))
guess_csv_mapping <- function(columns) {
  cand <- list(
    country = c("country", "pays", "gid_0", "iso3"),
    region = c("region", "name_2", "admin1", "province"),
    year = c("year", "annee", "survey_year"),
    weight = c("hhweight", "weight", "poids", "hhweight2021"),
    cluster = c("grappe", "cluster", "psu", "ea"),
    hhsize = c("hhsize", "household_size", "taille"),
    poverty_line = c("zref", "poverty_line", "line"),
    food = c("dali", "food", "food_exp"),
    nonfood = c("dnal", "nonfood", "nonfood_exp"),
    total = c("dtot", "total", "total_exp"),
    strata = c("strata", "strate", "stratum"),
    region_id = c("region_id"))
  low <- tolower(columns)
  vapply(cand, function(cc) {
    k <- match(cc, low)
    k <- k[!is.na(k)]
    if (length(k)) columns[k[1]] else ""
  }, character(1))
}

.csv_required <- c("country", "region", "year", "weight", "cluster",
                   "hhsize", "poverty_line", "food", "nonfood")

#' @rdname guess_csv_mapping
#' @param path Path of the CSV file.
#' @param mapping Named character vector from `guess_csv_mapping()`, edited
#'   as needed.
#' @param bloc Name of the bloc.
#' @return `import_csv_profile()`: an `spc_profile`.
#' @export
import_csv_profile <- function(path, mapping, bloc = "bloc") {
  d <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  mapping <- mapping[nzchar(mapping)]
  miss <- setdiff(.csv_required, names(mapping))
  if (length(miss))
    stop("Map the required field(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  args <- c(list(data = d), as.list(mapping), list(bloc = bloc))
  if (!"total" %in% names(mapping)) args["total"] <- list(NULL)
  if (!"strata" %in% names(mapping)) args["strata"] <- list(NULL)
  do.call(RegionSPC::as_profile, args)
}

#' Import raw EHCVM welfare files or the legacy RData
#'
#' Thin wrappers of `RegionSPC::read_ehcvm_welfare()` +
#' `RegionSPC::harmonise_profiles()` and of
#' `RegionSPC::import_legacy_rdata()`. Both are heavy on full survey files
#' (the legacy WAEMU RData needs about 9 GB of memory).
#'
#' @param paths Paths of the welfare files (csv, dta or sav), one per
#'   country and survey.
#' @param spec A `RegionSPC::bloc_spec()`.
#' @return An `spc_profile`.
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' utils::write.csv(RegionSPC::waemu_synthetic, f, row.names = FALSE)
#' nrow(suppressWarnings(import_ehcvm_profile(f)))
import_ehcvm_profile <- function(paths, spec = RegionSPC::bloc_waemu()) {
  dl <- lapply(paths, RegionSPC::read_ehcvm_welfare)
  RegionSPC::harmonise_profiles(dl, spec = spec)
}

#' @rdname import_ehcvm_profile
#' @param path Path of the legacy RData file.
#' @export
import_legacy_profile <- function(path) {
  RegionSPC::import_legacy_rdata(path, polys = NULL)$profile
}

#' Build results bundles from household data
#'
#' Runs `RegionSPC::run_monitoring()` on a profile, in the corrected mode
#' and (for WAEMU) in the legacy mode. Phase II is not fitted (see the
#' Phase II tab).
#'
#' @param profile An `spc_profile`.
#' @param spec A `RegionSPC::bloc_spec()` or `NULL` (the bloc is then
#'   described by the profile only and no map is drawn unless `geometry` is
#'   given).
#' @param modes Modes to build; `"legacy"` is only meaningful for WAEMU.
#' @param geometry Optional `sf` region layer.
#' @return A list with elements `corrected` and/or `legacy`.
#' @export
#' @examples
#' bb <- build_bundles(demo_profile(), modes = "corrected")
#' bb$corrected
build_bundles <- function(profile, spec = RegionSPC::bloc_waemu(),
                          modes = c("corrected", "legacy"),
                          geometry = NULL) {
  modes <- match.arg(modes, several.ok = TRUE)
  steps <- c("indices", "signals", "register", "anova")
  if (!is.null(spec) && identical(spec$name, "WAEMU") &&
      requireNamespace("yaml", quietly = TRUE))
    steps <- c(steps, "policy")
  out <- list()
  for (m in modes) {
    out[[m]] <- suppressWarnings(RegionSPC::run_monitoring(
      spec = spec, profiles = profile, steps = steps,
      legacy = identical(m, "legacy"), geometry = geometry))
  }
  out
}

#' Tables of a bloc specification
#'
#' `spec_tables()` splits a `RegionSPC::bloc_spec()` (or the reduced
#' specification stored in a bundle) into data frames for viewing and
#' editing; `spec_from_tables()` rebuilds and validates a specification.
#'
#' @param spec A `bloc_spec` or the `spec` element of a bundle.
#' @return `spec_tables()`: a list with `info`, `countries`, `regions`
#'   (`NULL` for a bundle) and `poverty_lines`.
#' @export
#' @examples
#' st <- spec_tables(RegionSPC::bloc_waemu())
#' names(st)
#' s2 <- spec_from_tables(st)
#' class(s2)
spec_tables <- function(spec) {
  if (is.null(spec)) return(NULL)
  info <- data.frame(item = c("name", "currency"),
                     value = c(spec$name %||% "", spec$currency %||% ""),
                     stringsAsFactors = FALSE)
  list(info = info, countries = .plain(spec$countries),
       regions = .plain(spec$regions),
       poverty_lines = .plain(spec$poverty_lines))
}

#' @rdname spec_tables
#' @param tables A list as returned by `spec_tables()` (with `regions`).
#' @param name,currency Optional new name and currency.
#' @param base Optional `bloc_spec` whose deflators, legacy settings and
#'   notes are kept.
#' @return `spec_from_tables()`: a `bloc_spec`.
#' @export
spec_from_tables <- function(tables, name = NULL, currency = NULL,
                             base = NULL) {
  if (is.null(tables$regions))
    stop("The region crosswalk is needed to build a specification.",
         call. = FALSE)
  inf <- tables$info
  nm <- name %||% inf$value[inf$item == "name"]
  cu <- currency %||% inf$value[inf$item == "currency"]
  RegionSPC::bloc_spec(name = nm, countries = tables$countries,
                       regions = tables$regions,
                       poverty_lines = tables$poverty_lines, currency = cu,
                       deflators = base$deflators, legacy = base$legacy,
                       notes = base$notes)
}

# coerce an edited cell to the type of the column
.coerce_cell <- function(old, value) {
  if (is.integer(old)) return(as.integer(value))
  if (is.numeric(old)) return(as.numeric(value))
  as.character(value)
}
