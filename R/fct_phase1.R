# Phase I: index values, centre lines, signal flags and maps.

#' Choices of the Phase I controls
#'
#' @param b An `spc_bundle`.
#' @param level `"region"` or `"country"`.
#' @return `index_choices()`: a named character vector (label = index).
#'   `profile_choices()`: the profile years and `"change"`.
#' @export
#' @examples
#' b <- demo_bundle()
#' index_choices(b)
#' profile_choices(b)
index_choices <- function(b, level = "region") {
  s <- b$signals[[level]]
  if (is.null(s)) return(character())
  ix <- unique(as.data.frame(s)$index)
  stats::setNames(ix, index_label(ix))
}

#' @rdname index_choices
#' @export
profile_choices <- function(b) {
  yrs <- as.character(.bundle_years(b))
  c(stats::setNames(yrs, yrs), c("Growth (change)" = "change"))
}

#' Phase I values and flags of one index and profile
#'
#' Extracts from the signals of a bundle, for one index and one profile (a
#' year or `"change"`), the value of each unit with its standard error, the
#' centre line (0 for growth rates), the flag of the rule of the companion
#' article (S2 for levels, S3 for growth) and the calibrated flag (S2* /
#' S3*, `NA` when the bundle has none).
#'
#' @param b An `spc_bundle`.
#' @param index Index name.
#' @param profile A year or `"change"`.
#' @param level `"region"` or `"country"`.
#' @return A data frame with columns `country`, `region` (regional level),
#'   `value`, `se`, `centre`, `flag_rule`, `flag_cal` and `priority`.
#' @export
#' @examples
#' head(phase1_data(demo_bundle(), "fgt0", "2021"))
phase1_data <- function(b, index, profile, level = "region") {
  s <- b$signals[[level]]
  if (is.null(s)) stop("The bundle has no ", level, " signals.", call. = FALSE)
  d <- as.data.frame(s)
  d <- d[d$index == index, , drop = FALSE]
  if (!nrow(d)) stop("Index '", index, "' not in the bundle.", call. = FALSE)
  keys <- intersect(c("country", "region"), names(d))
  out <- d[, keys, drop = FALSE]
  col <- function(k) if (k %in% names(d)) d[[k]] else rep(NA, nrow(d))
  if (identical(as.character(profile), "change")) {
    out$value <- col("growth")
    out$se <- col("growth_se")
    out$centre <- 0
    out$flag_rule <- col("S3") %in% TRUE
    out$flag_cal <- if ("S3cal" %in% names(d)) d$S3cal %in% TRUE else NA
  } else {
    y <- as.character(profile)
    if (!paste0("value_", y) %in% names(d))
      stop("Profile '", y, "' not in the bundle.", call. = FALSE)
    out$value <- col(paste0("value_", y))
    out$se <- col(paste0("se_", y))
    out$centre <- col(paste0("centre_", y))
    out$flag_rule <- col(paste0("S2_", y)) %in% TRUE
    out$flag_cal <- if (paste0("S2cal_", y) %in% names(d))
      d[[paste0("S2cal_", y)]] %in% TRUE else NA
  }
  out$priority <- col("priority")
  rownames(out) <- NULL
  out
}

#' Centre line of one index and profile
#'
#' @inheritParams phase1_data
#' @return The centre line (0 for growth rates; `NA` when unknown).
#' @export
#' @examples
#' phase1_centre(demo_bundle(), "gini", "2018")
phase1_centre <- function(b, index, profile, level = "region") {
  if (identical(as.character(profile), "change")) return(0)
  d <- phase1_data(b, index, profile, level)
  v <- unique(d$centre[is.finite(d$centre)])
  if (length(v)) v[1] else NA_real_
}

#' Region or country geometry of a bundle
#'
#' @param b An `spc_bundle`.
#' @param level `"region"` or `"country"` (the regions are dissolved by
#'   country).
#' @return An `sf` object (WGS 84) or `NULL` when the bundle has no
#'   geometry.
#' @export
#' @examples
#' nrow(phase1_geometry(demo_bundle(), "country"))
phase1_geometry <- function(b, level = "region") {
  g <- b$geometry
  if (is.null(g)) return(NULL)
  if (!is.na(sf::st_crs(g))) g <- sf::st_transform(g, 4326)
  if (level == "region") return(g)
  n <- tryCatch(suppressMessages(suppressWarnings(
    RegionSPC::bloc_geometry_national(geometry = g))),
    error = function(e) NULL)
  if (is.null(n)) {
    old <- suppressMessages(sf::sf_use_s2(FALSE))
    on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
    parts <- split(seq_len(nrow(g)), g$country)
    geo <- do.call(c, lapply(parts, function(i)
      suppressMessages(sf::st_union(sf::st_geometry(g)[i]))))
    n <- sf::st_sf(country = names(parts), geometry = geo)
  }
  n
}

#' Interactive Phase I map
#'
#' Draws one index and profile as a leaflet choropleth (viridis for levels,
#' blue-white-red centred on 0 for growth rates), with the centre line in
#' the legend title and the flagged units outlined: by the rule of the
#' article (S2 / S3), by the calibrated rule (S2* / S3*) or not at all.
#'
#' @inheritParams phase1_data
#' @param overlay `"rule"`, `"calibrated"` or `"none"`.
#' @return A `leaflet` htmlwidget, or `NULL` when the bundle has no
#'   geometry.
#' @export
#' @examples
#' phase1_leaflet(demo_bundle(), "fgt0", "2021")
phase1_leaflet <- function(b, index, profile, level = "region",
                           overlay = c("rule", "calibrated", "none")) {
  overlay <- match.arg(overlay)
  g <- phase1_geometry(b, level)
  if (is.null(g)) return(NULL)
  d <- phase1_data(b, index, profile, level)
  key <- function(x) if (level == "region") paste(x$country, x$region) else
    x$country
  i <- match(key(g), key(d))
  g$value <- d$value[i]
  g$se <- d$se[i]
  g$centre <- d$centre[i]
  g$flag <- if (overlay == "rule") d$flag_rule[i] else
    if (overlay == "calibrated") d$flag_cal[i] else FALSE
  g$flag[is.na(g$flag)] <- FALSE
  change <- identical(as.character(profile), "change")
  v <- g$value
  v[!is.finite(v)] <- NA
  pal <- if (change) {
    lim <- max(abs(v), na.rm = TRUE)
    if (!is.finite(lim) || lim == 0) lim <- 1
    leaflet::colorNumeric(c("#2166AC", "#F7F7F7", "#B2182B"),
                          domain = c(-lim, lim), na.color = "#CCCCCC")
  } else {
    rg <- range(v, na.rm = TRUE)
    if (!all(is.finite(rg))) rg <- c(0, 1)
    leaflet::colorNumeric("viridis", domain = rg, reverse = TRUE,
                          na.color = "#CCCCCC")
  }
  f <- function(z) ifelse(is.finite(z), formatC(z, digits = 4,
                                                 format = "fg"), "n/a")
  nm <- if (level == "region") paste0(g$region, " (", g$country, ")") else
    g$country
  rule_name <- if (change) "S3" else "S2"
  pop <- paste0("<b>", .html_escape(nm), "</b><br/>",
                .html_escape(index_label(index)), " ",
                if (change) "growth (%)" else profile, ": ", f(g$value),
                "<br/>SE: ", f(g$se),
                if (!change) paste0("<br/>Centre line: ", f(g$centre)) else "",
                "<br/>", rule_name, if (overlay == "calibrated") "*" else "",
                " flag: ", ifelse(g$flag, "yes", "no"))
  ct <- if (change) "0 (no change)" else f(phase1_centre(b, index, profile,
                                                         level))
  m <- leaflet::leaflet(g)
  m <- leaflet::addTiles(m)
  m <- leaflet::addPolygons(
    m, fillColor = pal(v), fillOpacity = 0.85,
    color = ifelse(g$flag, "#000000", "#666666"),
    weight = ifelse(g$flag, 3, 0.5), popup = pop, label = nm,
    highlightOptions = leaflet::highlightOptions(weight = 3,
                                                 bringToFront = TRUE))
  leaflet::addLegend(
    m, pal = pal, values = v, opacity = 0.85,
    title = paste0(index_label(index), if (change) " growth (%)" else
      paste0(" ", profile), "<br/>Centre line: ", ct,
      if (overlay != "none") paste0("<br/>Outlined: ", rule_name,
                                     if (overlay == "calibrated") "*",
                                     " flag")))
}

.html_escape <- function(s) {
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  gsub(">", "&gt;", s, fixed = TRUE)
}

#' Phase I table of one index and profile
#'
#' @inheritParams phase1_data
#' @return A data frame sorted by value (descending), with the flags.
#' @export
#' @examples
#' head(phase1_table(demo_bundle(), "gini", "change"))
phase1_table <- function(b, index, profile, level = "region") {
  d <- phase1_data(b, index, profile, level)
  d <- d[order(-d$value), , drop = FALSE]
  rownames(d) <- NULL
  .round_df(d)
}

#' Number of flagged units by index under the two rules
#'
#' @param b An `spc_bundle`.
#' @param level `"region"` or `"country"`.
#' @return A data frame with one row per index and profile: units, flags
#'   of the article's rule and calibrated flags.
#' @export
#' @examples
#' flag_counts(demo_bundle())
flag_counts <- function(b, level = "region") {
  ix <- index_choices(b, level)
  pr <- profile_choices(b)
  out <- list()
  for (i in ix) for (p in pr) {
    d <- phase1_data(b, i, p, level)
    out[[length(out) + 1]] <- data.frame(
      index = i, profile = p, units = nrow(d),
      flagged_rule = sum(d$flag_rule),
      flagged_calibrated = if (all(is.na(d$flag_cal))) NA_integer_ else
        sum(d$flag_cal, na.rm = TRUE),
      stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}
