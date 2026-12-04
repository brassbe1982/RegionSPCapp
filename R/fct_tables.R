# Tables of the Tests, Register and Link and policy tabs.

#' Cross-national test tables stored in a bundle
#'
#' @param b An `spc_bundle`.
#' @param set `"level"` (latest profile) or `"change"` (growth rates).
#' @param method `"anova"`, `"welch"`, `"tukey"` or `"games_howell"`.
#' @param index Optional index filter.
#' @return A data frame, or `NULL` when the bundle has no such table.
#' @export
#' @examples
#' b <- demo_bundle()
#' test_sets(b)
#' test_table(b, "change", "anova")
test_table <- function(b, set = "level",
                       method = c("anova", "welch", "tukey",
                                  "games_howell"),
                       index = NULL) {
  method <- match.arg(method)
  d <- b$tests[[set]][[method]]
  if (is.null(d)) return(NULL)
  d <- .plain(d)
  if (!is.null(index) && length(index) && !identical(index, "all"))
    d <- d[d$index %in% index, , drop = FALSE]
  .round_df(d)
}

#' @rdname test_table
#' @export
test_sets <- function(b) {
  s <- names(b$tests)
  if (is.null(s)) return(character())
  lab <- ifelse(s == "change", "Growth rates",
                ifelse(s == "level", paste("Levels", utils::tail(
                  .bundle_years(b), 1)), s))
  stats::setNames(s, lab)
}

#' Register of flagged regions (Table 9)
#'
#' @param b An `spc_bundle`.
#' @param which `"rule"` (the rules of the article) or `"calibrated"`.
#' @param priority Priorities kept (1 to 3); `NULL` keeps all.
#' @param country Optional country filter.
#' @return A data frame (empty when the register is absent).
#' @export
#' @examples
#' register_table(demo_bundle(), priority = 3)
register_table <- function(b, which = c("rule", "calibrated"),
                           priority = NULL, country = NULL) {
  which <- match.arg(which)
  r <- b$register[[which]]
  if (is.null(r)) return(NULL)
  d <- .plain(r)
  if (length(priority)) d <- d[d$priority %in% as.integer(priority), ,
                               drop = FALSE]
  if (length(country) && !"all" %in% country)
    d <- d[d$country %in% country, , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' Link of the two phases (Table 8) and policy map (Table 10)
#'
#' @param b An `spc_bundle`.
#' @param country,region Optional filters (`"all"` or `NULL` keeps all).
#' @param columns `"summary"` (the main columns) or `"all"`.
#' @return A data frame or `NULL` when the bundle has no such part.
#' @export
#' @examples
#' b <- demo_bundle()
#' link_table(b)
#' head(policy_table(b, "rules"))
link_table <- function(b, country = NULL, region = NULL,
                       columns = c("summary", "all")) {
  columns <- match.arg(columns)
  if (is.null(b$link)) return(NULL)
  d <- .filter_cr(.plain(b$link), country, region)
  if (columns == "summary") {
    keep <- c("country", "region", "priority", "reading", "reading_effects",
              "tau", "tau_quartile", "sigma_quartile", "mu1_pct", "mu2_pct",
              grep("_growth$", names(d), value = TRUE))
    d <- d[, intersect(keep, names(d)), drop = FALSE]
  }
  .round_df(d)
}

#' @rdname link_table
#' @param which `"units"` (instruments for the flagged regions) or
#'   `"rules"` (the policy rules of the YAML map).
#' @export
policy_table <- function(b, which = c("units", "rules"), country = NULL,
                         region = NULL) {
  which <- match.arg(which)
  d <- b$policy[[which]]
  if (is.null(d)) return(NULL)
  d <- .plain(d)
  if (which == "units") d <- .filter_cr(d, country, region)
  d
}

.filter_cr <- function(d, country = NULL, region = NULL) {
  if (length(country) && !"all" %in% country && "country" %in% names(d))
    d <- d[d$country %in% country, , drop = FALSE]
  if (length(region) && !"all" %in% region && "region" %in% names(d))
    d <- d[d$region %in% region, , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' Countries and regions of a bundle
#'
#' @param b An `spc_bundle`.
#' @param country Optional country filter for the regions.
#' @return `bundle_countries()`: country codes. `bundle_regions()`: region
#'   names.
#' @export
#' @examples
#' bundle_countries(demo_bundle())
bundle_countries <- function(b) {
  u <- b$units %||% unique(as.data.frame(b$signals$region)[, c("country",
                                                               "region")])
  sort(unique(u$country))
}

#' @rdname bundle_countries
#' @export
bundle_regions <- function(b, country = NULL) {
  u <- b$units %||% unique(as.data.frame(b$signals$region)[, c("country",
                                                               "region")])
  if (length(country) && !"all" %in% country)
    u <- u[u$country %in% country, , drop = FALSE]
  sort(unique(u$region))
}
