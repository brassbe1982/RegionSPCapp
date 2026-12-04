# Phase II: stored MPLPMS extracts and an optional new fit.

.phase2_params <- c(tau = "Kendall's tau (dependence)",
                    theta = "Copula parameter theta",
                    sigma1 = "Food scale sigma1", sigma2 = "Non-food scale sigma2",
                    mu1 = "Food log-mean mu1", mu2 = "Non-food log-mean mu2")

#' Quantities of a Phase II extract
#'
#' @param ex A Phase II extract (the `mplpms` element of a bundle, or the
#'   result of [phase2_fit()]).
#' @return A named character vector (label = quantity): the regional
#'   parameters (`tau`, `theta`, `sigma1`, ...) and the regional effects
#'   (`effect_mu1`, ...).
#' @export
#' @examples
#' ex <- list(regional = structure(list(
#'   parameters = data.frame(region_id = "1", tau = 0.3),
#'   effects = data.frame(parameter = "mu1", region_id = "1",
#'                        estimate = 0.1, se = 0.05, lower = 0, upper = 0.2)),
#'   class = "mplpms_regional"))
#' phase2_choices(ex)
phase2_choices <- function(ex) {
  r <- ex$regional
  if (is.null(r)) return(character())
  p <- intersect(names(.phase2_params), names(r$parameters))
  e <- unique(r$effects$parameter)
  what <- if (is.null(r$totals)) "Regional MRF effect on " else
    "Regional total effect on "
  c(stats::setNames(p, .phase2_params[p]),
    stats::setNames(paste0("effect_", e),
                    paste0(what, e, " (with CI)")))
}

#' Table 7 row of a Phase II extract
#'
#' @inheritParams phase2_choices
#' @return A data frame with columns `statistic` and `value` (`NULL` when
#'   the extract has no table).
#' @export
#' @examples
#' phase2_table(list(table = data.frame(model = "N", AIC = 100, tau = 0.3)))
phase2_table <- function(ex) {
  t <- ex$table
  if (is.null(t)) return(NULL)
  t <- .plain(t)[1, , drop = FALSE]
  v <- vapply(t, function(z) {
    if (is.numeric(z)) formatC(z, digits = 6, format = "fg", big.mark = ",")
    else as.character(z)
  }, character(1))
  data.frame(statistic = names(t), value = unname(v),
             stringsAsFactors = FALSE)
}

#' Regional values of a Phase II quantity
#'
#' @inheritParams phase2_choices
#' @param param A quantity from [phase2_choices()].
#' @param units Optional data frame of regions (`region_id`, `country`,
#'   `region`), e.g. the `units` of a bundle, to add the names.
#' @param effect For `param = "effect_*"`: `"total"` (default; the
#'   identified regional total, country random effect + MRF effect, as in
#'   [RegionSPC::plot_mplpms_map()]), `"within"` (the within-country MRF
#'   contrast) or `"mrf"` (the raw MRF term). Extracts saved before
#'   RegionSPC 0.1.0 have no totals and give the raw MRF term.
#' @return A data frame with `region_id`, `country`, `region`, `value` and,
#'   for effects, `se`, `lower`, `upper` and `significant`.
#' @export
#' @examples
#' ex <- list(regional = structure(list(
#'   parameters = data.frame(region_id = c("1", "2"), tau = c(0.3, 0.4)),
#'   effects = data.frame(parameter = "mu1", region_id = c("1", "2"),
#'                        estimate = c(0.1, -0.2), se = 0.05,
#'                        lower = c(0, -0.3), upper = c(0.2, -0.1))),
#'   class = "mplpms_regional"))
#' phase2_regional(ex, "tau")
#' phase2_regional(ex, "effect_mu1")
phase2_regional <- function(ex, param = "tau", units = NULL,
                            effect = c("total", "within", "mrf")) {
  effect <- match.arg(effect)
  r <- ex$regional
  if (is.null(r)) stop("The extract has no regional results.", call. = FALSE)
  if (grepl("^effect_", param)) {
    p <- sub("^effect_", "", param)
    if (effect != "mrf" && !is.null(r$totals)) {
      e <- .plain(r$totals)
      e <- e[e$parameter == p, , drop = FALSE]
      if (!nrow(e)) stop("No regional effect for '", p, "'.", call. = FALSE)
      v <- function(k) e[[paste0(effect, k)]]
      d <- data.frame(region_id = as.character(e$region_id),
                      value = v(""), se = v("_se"), lower = v("_lower"),
                      upper = v("_upper"), stringsAsFactors = FALSE)
    } else {
      e <- .plain(r$effects)
      e <- e[e$parameter == p, , drop = FALSE]
      if (!nrow(e)) stop("No regional effect for '", p, "'.", call. = FALSE)
      d <- data.frame(region_id = as.character(e$region_id),
                      value = e$estimate, se = e$se, lower = e$lower,
                      upper = e$upper, stringsAsFactors = FALSE)
    }
    d$significant <- d$lower > 0 | d$upper < 0
    nm <- e$region_name
  } else {
    pr <- .plain(r$parameters)
    if (!param %in% names(pr))
      stop("No regional parameter '", param, "'.", call. = FALSE)
    d <- data.frame(region_id = as.character(pr$region_id),
                    value = pr[[param]], stringsAsFactors = FALSE)
    nm <- pr$region_name
  }
  d$region <- nm %||% NA_character_
  d$country <- NA_character_
  if (!is.null(units)) {
    k <- match(d$region_id, as.character(units$region_id))
    d$country <- units$country[k]
    d$region[!is.na(k)] <- units$region[k[!is.na(k)]]
  }
  d <- d[, c("region_id", "country", "region",
             setdiff(names(d), c("region_id", "country", "region")))]
  d <- d[order(-d$value), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' Interactive map of a Phase II quantity
#'
#' @inheritParams phase2_regional
#' @param geometry An `sf` region layer with a `region_id` column.
#' @return A `leaflet` htmlwidget, or `NULL` without geometry.
#' @export
#' @examples
#' b <- demo_bundle()
#' ex <- list(regional = structure(list(
#'   parameters = data.frame(region_id = as.character(b$geometry$region_id),
#'                           tau = seq(0.2, 0.5,
#'                                     length.out = nrow(b$geometry)))),
#'   class = "mplpms_regional"))
#' phase2_leaflet(ex, "tau", b$geometry)
phase2_leaflet <- function(ex, param = "tau", geometry = NULL, units = NULL) {
  g <- geometry %||% ex$regional$geometry
  if (is.null(g) || !"region_id" %in% names(g)) return(NULL)
  if (!is.na(sf::st_crs(g))) g <- sf::st_transform(g, 4326)
  d <- phase2_regional(ex, param, units)
  k <- match(as.character(g$region_id), d$region_id)
  g$value <- d$value[k]
  eff <- grepl("^effect_", param)
  g$flag <- if (eff) d$significant[k] %in% TRUE else FALSE
  v <- g$value
  pal <- if (eff) {
    lim <- max(abs(v), na.rm = TRUE)
    if (!is.finite(lim) || lim == 0) lim <- 1
    leaflet::colorNumeric(c("#2166AC", "#F7F7F7", "#B2182B"),
                          domain = c(-lim, lim), na.color = "#CCCCCC")
  } else {
    rg <- range(v, na.rm = TRUE)
    if (!all(is.finite(rg))) rg <- c(0, 1)
    leaflet::colorNumeric("viridis", domain = rg, na.color = "#CCCCCC")
  }
  nm <- if ("region" %in% names(g)) paste0(g$region, " (", g$country, ")")
    else g$region_id
  lab <- phase2_choices(ex)
  ttl <- names(lab)[match(param, lab)] %||% param
  pop <- paste0("<b>", .html_escape(nm), "</b><br/>", .html_escape(ttl),
                ": ", ifelse(is.finite(v), formatC(v, digits = 4,
                                                   format = "fg"), "n/a"),
                if (eff) paste0("<br/>CI excludes 0: ",
                                ifelse(g$flag, "yes", "no")) else "")
  m <- leaflet::leaflet(g)
  m <- leaflet::addTiles(m)
  m <- leaflet::addPolygons(m, fillColor = pal(v), fillOpacity = 0.85,
                            color = ifelse(g$flag, "#000000", "#666666"),
                            weight = ifelse(g$flag, 2.5, 0.5), popup = pop,
                            label = nm)
  leaflet::addLegend(m, pal = pal, values = v, opacity = 0.85,
                     title = paste0(ttl, if (eff)
                       "<br/>Outlined: CI excludes 0" else ""))
}

#' Other stored Phase II results
#'
#' @inheritParams phase2_choices
#' @param which `"percent"` (coefficients as percentage effects; the
#'   intercepts are log levels, so their percentages are `NA`, also for
#'   bundles saved by RegionSPC versions that still computed them),
#'   `"probs_mean"` (joint and independence probabilities of spending below
#'   the bloc means, by region) or `"probs_pl"` (below the poverty line).
#' @return A data frame or `NULL`.
#' @export
#' @examples
#' phase2_extra(list(), "percent")
phase2_extra <- function(ex, which = c("percent", "probs_mean", "probs_pl")) {
  which <- match.arg(which)
  d <- switch(which,
              percent = ex$regional$percent,
              probs_mean = ex$probs_mean$regional,
              probs_pl = ex$probs_pl$regional)
  if (is.null(d)) return(NULL)
  d <- .plain(d)
  if (which == "percent" && "term" %in% names(d)) {
    i <- d$term %in% "(Intercept)"
    for (k in intersect(c("percent", "percent_lower", "percent_upper"),
                        names(d)))
      d[[k]][i] <- NA_real_
  }
  .round_df(d)
}

#' Age smooths of a Phase II extract
#'
#' @inheritParams phase2_choices
#' @return A `ggplot` (one panel per equation) or `NULL`.
#' @export
#' @examples
#' ex <- list(smooths = list(age = data.frame(
#'   parameter = "mu1", age = 20:60, estimate = sin((20:60) / 10),
#'   lower = sin((20:60) / 10) - 0.1, upper = sin((20:60) / 10) + 0.1)))
#' phase2_smooth_plot(ex)
phase2_smooth_plot <- function(ex) {
  a <- ex$smooths$age
  if (is.null(a) || !nrow(a)) return(NULL)
  ggplot2::ggplot(a, ggplot2::aes(x = .data$age, y = .data$estimate)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lower,
                                      ymax = .data$upper),
                         fill = "grey80") +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                        colour = "grey40") +
    ggplot2::facet_wrap(ggplot2::vars(.data$parameter), scales = "free_y") +
    ggplot2::labs(x = "Age of the household head", y = "Smooth effect",
                  title = "Age smooths of the MPLPMS equations") +
    ggplot2::theme_minimal(base_size = 11)
}

#' Fit the MPLPMS on household data (for a background task)
#'
#' Fits `RegionSPC::mplpms()` on a profile, optionally on a stratified
#' cluster subsample (`RegionSPC::subsample_profile()`) and with an
#' iteration limit of the smoothing-parameter loop, and returns a Phase II
#' extract (table row and regional results) that the Phase II tab can show
#' like a stored one. The MRF neighbourhood is the queen contiguity of the
#' regions present in the data. A full fit of a bloc can take hours.
#'
#' @param profile An `spc_profile` with the covariates of the model.
#' @param copula Copula family (GJRM code, e.g. `"N"`, `"C0"`, `"J0"`,
#'   `"F"`).
#' @param n Optional subsample size (households); `NULL` uses all.
#' @param iterlimsp Optional iteration limit of the smoothing-parameter
#'   loop of `GJRM::gjrm()`.
#' @param model `"light"` (year, wave, milieu and household size in the
#'   means, year in the scales and dependence, plus the country random
#'   effect and the MRF smoother) or `"full"` (the published specification
#'   of `RegionSPC::mplpms_formula()`).
#' @param geometry `sf` region layer with `region_id` (default the
#'   bundled WAEMU layer of `RegionSPC::bloc_geometry()`).
#' @param seed Seed of the subsample.
#' @return A list with `name`, `table`, `regional`, `settings` and `time`
#'   (minutes).
#' @export
#' @examples
#' \dontrun{
#' ex <- phase2_fit(demo_profile(), n = 1500, iterlimsp = 5)
#' phase2_table(ex)
#' }
phase2_fit <- function(profile, copula = "N", n = NULL, iterlimsp = NULL,
                       model = c("light", "full"), geometry = NULL,
                       seed = 1) {
  model <- match.arg(model)
  for (p in c("GJRM", "mgcv"))
    if (!requireNamespace(p, quietly = TRUE))
      stop("Package '", p, "' is needed for a Phase II fit.", call. = FALSE)
  t0 <- Sys.time()
  if (!is.null(n) && is.finite(n) && n < nrow(profile))
    profile <- RegionSPC::subsample_profile(profile, n = n, seed = seed)
  g <- geometry %||% RegionSPC::bloc_geometry()
  ids <- unique(profile$region_id)
  g <- g[g$region_id %in% ids, ]
  adj <- RegionSPC::mplpms_adjacency(g)
  form <- if (model == "light") {
    suppressMessages(RegionSPC::mplpms_formula(
      profile, mean_covariates = c("year", "wave", "milieu", "hhsize"),
      disp_covariates = "year", age_smooth = FALSE,
      factors = c("year", "wave", "milieu"), xt = adj))
  } else {
    suppressMessages(RegionSPC::mplpms_formula(profile, xt = adj))
  }
  dots <- list()
  if (!is.null(iterlimsp) && is.finite(iterlimsp))
    dots$iterlimsp <- as.integer(iterlimsp)
  fit <- suppressMessages(do.call(RegionSPC::mplpms,
                                  c(list(profile, formula = form,
                                         copula = copula), dots)))
  ex <- list(name = paste0("app_fit_", copula))
  ex$table <- tryCatch({
    tb <- RegionSPC::mplpms_table(list(fit), n.sim = 100)
    tb$model <- ex$name
    tb
  }, error = function(e) NULL)
  ex$regional <- RegionSPC::mplpms_regional(fit)
  ex$regional$geometry <- NULL
  ex$probs_mean <- tryCatch({
    pm <- RegionSPC::mplpms_probs(fit, "bloc_mean")
    pm$households <- NULL
    pm
  }, error = function(e) NULL)
  ex$smooths <- tryCatch(RegionSPC::mplpms_smooths(fit),
                         error = function(e) NULL)
  ex$settings <- list(copula = copula, model = model, n = nrow(profile),
                      iterlimsp = iterlimsp, seed = seed)
  ex$time <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  ex
}

#' Can a Phase II fit run here?
#'
#' @param profile An `spc_profile` or `NULL`.
#' @return A list with `ok` (logical) and `reason` (character).
#' @export
#' @examples
#' phase2_fit_ready(NULL)
phase2_fit_ready <- function(profile) {
  if (is.null(profile))
    return(list(ok = FALSE, reason = "Load household data (Data tab) first."))
  miss <- c("GJRM", "mgcv", "mirai")[!vapply(
    c("GJRM", "mgcv", "mirai"), requireNamespace, logical(1),
    quietly = TRUE)]
  if (length(miss))
    return(list(ok = FALSE, reason = paste("Install the package(s):",
                                           paste(miss, collapse = ", "))))
  list(ok = TRUE, reason = "")
}

#' Start a Phase II fit in a background process
#'
#' Runs [phase2_fit()] in a separate R process with `mirai::mirai()`, so
#' that the app stays responsive (used by the `ExtendedTask` of the Phase II
#' tab). The library paths of the current session are passed on, so that a
#' private library holding RegionSPC is found.
#'
#' @inheritParams phase2_fit
#' @return A `mirai` object (a promise-compatible handle).
#' @export
#' @examples
#' \dontrun{
#' m <- phase2_fit_async(demo_profile(), n = 1000, iterlimsp = 3)
#' mirai::call_mirai(m)$data
#' }
phase2_fit_async <- function(profile, copula = "N", n = NULL,
                             iterlimsp = NULL, model = "light",
                             geometry = NULL) {
  if (!requireNamespace("mirai", quietly = TRUE))
    stop("Package 'mirai' is needed for a background fit.", call. = FALSE)
  # a copy of phase2_fit() that does not need RegionSPCapp in the worker
  env <- new.env(parent = globalenv())
  env[["%||%"]] <- eval(quote(function(x, y) if (is.null(x)) y else x),
                        baseenv())
  fun <- phase2_fit
  environment(fun) <- env
  mirai::mirai({
    .libPaths(libs)
    loadNamespace("sf")
    loadNamespace("RegionSPC")
    fun(profile, copula = copula, n = n, iterlimsp = iterlimsp,
        model = model, geometry = geometry)
  }, fun = fun, libs = .libPaths(), profile = profile, copula = copula,
  n = n, iterlimsp = iterlimsp, model = model, geometry = geometry)
}
