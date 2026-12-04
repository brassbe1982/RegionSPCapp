# Sensitivity: the limitation closers of RegionSPC (Sections 5.2 and 5.3
# of the companion article). Heavy analyses are shown from stored results;
# light ones run on demand.

#' Catalogue of the limitation analyses
#'
#' @return A data frame with one row per limitation of Sections 5.2 and
#'   5.3 of the companion article: the section, the limitation, the
#'   RegionSPC function(s), the cost and the pattern of the stored result
#'   files written by the WAEMU scripts (`p5_*.csv`).
#' @export
#' @examples
#' limitation_catalog()[, 1:3]
limitation_catalog <- function() {
  data.frame(
    section = c("5.2.1", "5.2.2", "5.2.3", "5.2.4", "5.2.5", "5.2.6",
                "5.2.6", "5.3"),
    limitation = c(
      "Log-normal margins checked on the pooled sample only",
      "Endogeneity of education and participation",
      "One copula family for all regions; no lower-tail dependence",
      "The MRF neighbourhood graph is a modelling choice",
      "Economic, not probabilistic, reference values",
      "Clustering and stratification ignored by the MPLPMS",
      "Nominal welfare (no price deflation)",
      "Region-level tests of the joint readings of Table 8"),
    functions = c(
      "margin_diagnostics(), margin_select_subgroup()",
      "endog_check()",
      "local_copula()",
      "adjacency_sensitivity(), region_adjacency()",
      "spc_signals(calibrated = TRUE), spc_limits_funnel(), spc_arl()",
      "design_bootstrap()",
      "welfare_measure()",
      "dependence_shift(), spc_link()"),
    cost = c("heavy", "heavy", "heavy", "heavy (light: graph summary)",
             "light", "heavy", "light (household data)", "heavy"),
    stored = c("p5_margin_", "p5_endog", "p5_local_copula", "p5_adjacency",
               "p5_calibrated|p5_funnel", "p5_design", "p5_welfare",
               "p5_dependence_shift"),
    stringsAsFactors = FALSE)
}

#' Stored limitation results
#'
#' Reads the result files of the limitation analyses (`p5_*.csv` and
#' `p5_summary_*.txt`, as written by the WAEMU scripts) from a folder, and
#' any `limitations` element of a bundle (a named list of data frames).
#'
#' @param dir A folder, or `NULL`/`""` for none.
#' @param b Optional `spc_bundle`.
#' @return A named list of data frames (csv files and bundle elements) and
#'   character vectors (text summaries).
#' @export
#' @examples
#' d <- tempfile()
#' dir.create(d)
#' utils::write.csv(data.frame(region = "A", tau = 0.3),
#'                  file.path(d, "p5_local_copula_region.csv"),
#'                  row.names = FALSE)
#' names(stored_results(d))
stored_results <- function(dir = NULL, b = NULL) {
  out <- list()
  if (!is.null(b$limitations) && is.list(b$limitations))
    for (k in names(b$limitations)) out[[paste0("bundle: ", k)]] <-
        b$limitations[[k]]
  if (is.null(dir) || !nzchar(dir) || !dir.exists(dir)) return(out)
  fc <- list.files(dir, pattern = "^p5_.*\\.csv$", full.names = TRUE)
  for (f in fc) out[[sub("\\.csv$", "", basename(f))]] <-
      utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
  ft <- list.files(dir, pattern = "^p5_summary_.*\\.txt$", full.names = TRUE)
  for (f in ft) out[[sub("\\.txt$", "", basename(f))]] <-
      readLines(f, warn = FALSE, encoding = "UTF-8")
  out
}

#' Catalogue with the stored results found
#'
#' @param results A list from [stored_results()].
#' @return [limitation_catalog()] with a column `stored_files`.
#' @export
#' @examples
#' limitation_status(list())$stored_files
limitation_status <- function(results) {
  cat <- limitation_catalog()
  nm <- names(results)
  cat$stored_files <- vapply(cat$stored, function(p) {
    k <- grep(p, nm, value = TRUE)
    if (length(k)) paste(k, collapse = ", ") else "none"
  }, character(1))
  cat$stored <- NULL
  cat
}

#' Sensitivity of the regional flags to the signal settings
#'
#' Recomputes the signals of the regional indices of a bundle with
#' `RegionSPC::spc_signals()` for several centre lines and significance
#' levels, and counts the regions flagged by the rules of the article
#' (S2 in the latest profile, S3) and by their calibrated versions.
#' Light: it uses the stored index table only.
#'
#' @param b An `spc_bundle` with regional indices.
#' @param centres Centre lines (`"mean"`, `"weighted"`, `"median"`).
#' @param alphas Significance levels of the calibrated rules.
#' @return A data frame: one row per setting and index.
#' @export
#' @examples
#' head(rule_sensitivity(demo_bundle(), alphas = 0.05))
rule_sensitivity <- function(b, centres = c("mean", "median"),
                             alphas = c(0.01, 0.05, 0.10)) {
  tab <- b$indices$region
  if (is.null(tab)) stop("The bundle has no regional indices.", call. = FALSE)
  yrs <- as.character(.bundle_years(b))
  last <- utils::tail(yrs, 1)
  out <- list()
  for (ce in centres) for (al in alphas) {
    s <- tryCatch(suppressWarnings(suppressMessages(
      RegionSPC::spc_signals(tab, centre = ce, alpha = al))),
      error = function(e) NULL)
    if (is.null(s)) next
    d <- as.data.frame(s)
    cal <- isTRUE(attr(s, "calibrated"))
    for (i in unique(d$index)) {
      x <- d[d$index == i, ]
      out[[length(out) + 1]] <- data.frame(
        centre = ce, alpha = al, index = i,
        S2 = sum(x[[paste0("S2_", last)]] %in% TRUE),
        S2_calibrated = if (cal) sum(x[[paste0("S2cal_", last)]] %in% TRUE)
          else NA_integer_,
        S3 = sum(x$S3 %in% TRUE),
        S3_calibrated = if (cal) sum(x$S3cal %in% TRUE) else NA_integer_,
        stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(NULL)
  out <- do.call(rbind, out)
  names(out)[names(out) == "S2"] <- paste0("S2_", last)
  names(out)[names(out) == "S2_calibrated"] <- paste0("S2cal_", last)
  out
}

#' Funnel limits of one index
#'
#' @inheritParams phase1_data
#' @param z Multipliers of the funnel limits.
#' @return A data frame of units with value, effective sample size and
#'   position against the funnel (`RegionSPC::spc_limits_funnel()`).
#' @export
#' @examples
#' head(funnel_table(demo_bundle(), "fgt0", "2021"))
funnel_table <- function(b, index, profile, z = c(1.96, 3.09)) {
  tab <- b$indices$region
  if (is.null(tab)) stop("The bundle has no regional indices.", call. = FALSE)
  f <- RegionSPC::spc_limits_funnel(tab, index, as.integer(profile), z = z)
  d <- .plain(f)
  d <- d[order(d$outside != "within", decreasing = TRUE), , drop = FALSE]
  .round_df(d)
}

#' Average run lengths of sequential charts
#'
#' Simulates the in-control and out-of-control average run lengths of
#' Shewhart, EWMA and CUSUM charts on standardised series
#' (`RegionSPC::spc_arl()`).
#'
#' @param methods Chart types.
#' @param shifts Shifts in standard deviations.
#' @param nsim Number of simulated series.
#' @param seed Random seed.
#' @param max_run Longest simulated run; longer runs are censored (their
#'   share is the column `censored`, and `arl` is then a lower bound).
#' @return A data frame with `method`, `shift` and the ARL summary.
#' @export
#' @examples
#' arl_table(shifts = c(0, 2), nsim = 50)
arl_table <- function(methods = c("shewhart", "ewma", "cusum"),
                      shifts = c(0, 0.5, 1, 2), nsim = 200, seed = 1,
                      max_run = 2000) {
  out <- lapply(methods, function(m) {
    # censored runs are reported in the 'censored' column
    a <- withCallingHandlers(
      RegionSPC::spc_arl(method = m, shift = shifts, nsim = nsim,
                         seed = seed, max_run = max_run),
      warning = function(w) if (grepl("max_run", conditionMessage(w)))
        invokeRestart("muffleWarning"))
    a <- .plain(a)
    a$method <- m
    a[, c("method", setdiff(names(a), "method"))]
  })
  .round_df(do.call(rbind, out))
}

#' Neighbourhood graphs of the region layer
#'
#' Counts the links, islands and mean number of neighbours of the
#' adjacency types offered by `RegionSPC::region_adjacency()` on the region
#' layer of a bundle (Section 5.2.4 compares the MPLPMS regional effects
#' across these graphs; that comparison is heavy and is shown from stored
#' results).
#'
#' @param geometry An `sf` region layer with `region_id`.
#' @param types Adjacency types.
#' @return A data frame.
#' @export
#' @examples
#' adjacency_summary(demo_bundle()$geometry, types = "queen")
adjacency_summary <- function(geometry,
                              types = c("queen", "rook", "within_country",
                                        "knn")) {
  if (is.null(geometry)) return(NULL)
  out <- lapply(types, function(t) {
    a <- tryCatch(suppressMessages(suppressWarnings(
      RegionSPC::region_adjacency(geometry, type = t))),
      error = function(e) NULL)
    if (is.null(a)) return(NULL)
    nb <- a$nb
    k <- lengths(lapply(nb, function(v) v[v != 0]))
    data.frame(type = t, regions = length(nb), links = sum(k) / 2,
               islands = sum(k == 0), mean_neighbours = round(mean(k), 2),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Nominal against real welfare (Section 5.2.6)
#'
#' Computes national headcount ratios with nominal per-capita consumption
#' (the article) and with the real per-capita consumption of the survey
#' (`pcexp`), when the household data hold it.
#'
#' @param profile An `spc_profile`.
#' @param index Index to compare.
#' @return A data frame by country and year, or `NULL` without `pcexp`.
#' @export
#' @examples
#' welfare_sensitivity(demo_profile())
welfare_sensitivity <- function(profile, index = "fgt0") {
  d <- as.data.frame(profile)
  if (!"pcexp" %in% names(d) || all(is.na(d$pcexp))) return(NULL)
  nom <- RegionSPC::spc_indices(profile, by = "country", indices = index,
                                se = "none")
  pr <- RegionSPC::welfare_measure(profile, concept = "pcexp",
                                   name = "welfare_real")
  real <- RegionSPC::spc_indices(pr, by = "country", indices = index,
                                 se = "none", welfare = "welfare_real")
  ln <- attr(nom, "long")
  lr <- attr(real, "long")
  m <- merge(ln[, c("country", "year", "value")],
             lr[, c("country", "year", "value")],
             by = c("country", "year"), suffixes = c("_nominal", "_real"))
  m$difference <- m$value_real - m$value_nominal
  m$index <- index
  .round_df(m[, c("country", "year", "index", "value_nominal", "value_real",
                  "difference")])
}
