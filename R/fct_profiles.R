# Household profiles: descriptives (Table 3) and what a bundle records.

#' Descriptive statistics of the household profiles (Table 3)
#'
#' Summarises household data by profile (survey year), in the layout of
#' Table 3 of the companion article: the number and share of households in
#' each category of the household-head characteristics, and the mean and
#' standard deviation of household size, head's age and annual consumption.
#' Categories come from the EHCVM dictionary (`RegionSPC::recode_ehcvm()`),
#' not from the positional recodes of the legacy script (audit finding A7).
#'
#' @param profile An `spc_profile`.
#' @param by Grouping column, default `"year"`.
#' @param weighted Use survey weights for the shares and means.
#' @return A data frame with columns `variable`, `statistic` and one column
#'   per group.
#' @export
#' @examples
#' head(table3_descriptives(demo_profile()))
table3_descriptives <- function(profile, by = "year", weighted = FALSE) {
  d <- as.data.frame(profile)
  if (!by %in% names(d)) stop("Column '", by, "' not found.", call. = FALSE)
  cats <- intersect(c("milieu", "hgender", "hmstat", "heduc", "hdiploma",
                      "hhandig"), names(d))
  if (length(cats))
    d <- suppressWarnings(RegionSPC::recode_ehcvm(d, vars = cats,
                                                  warn = FALSE))
  w <- if (weighted && "weight" %in% names(d)) d$weight else rep(1, nrow(d))
  g <- as.character(d[[by]])
  lv <- sort(unique(g))
  labs <- c(milieu = "Residency", hgender = "Head's gender",
            hmstat = "Head's marital status", heduc = "Head's education",
            hdiploma = "Head's highest diploma", hhandig = "Head's handicap",
            hhsize = "Household size", hage = "Head's age (years)",
            food = "Food consumption", nonfood = "Non-food consumption",
            total = "Total consumption", pcexp = "Real per-capita consumption")
  rows <- list()
  # households
  r <- data.frame(variable = "Households", statistic = "n",
                  stringsAsFactors = FALSE)
  for (k in lv) r[[k]] <- format(sum(g == k), big.mark = ",")
  rows[[length(rows) + 1]] <- r
  for (v in cats) {
    x <- d[[paste0(v, "_grp")]]
    if (is.null(x)) next
    x <- as.character(x)
    x[is.na(x)] <- "missing"
    for (cat in sort(unique(x))) {
      r <- data.frame(variable = labs[[v]], statistic = cat,
                      stringsAsFactors = FALSE)
      for (k in lv) {
        s <- g == k
        n <- sum(x[s] == cat)
        pc <- 100 * sum(w[s][x[s] == cat]) / sum(w[s])
        r[[k]] <- sprintf("%s (%.1f%%)", format(n, big.mark = ","), pc)
      }
      rows[[length(rows) + 1]] <- r
    }
  }
  nums <- intersect(c("hhsize", "hage", "food", "nonfood", "total", "pcexp"),
                    names(d))
  for (v in nums) {
    x <- suppressWarnings(as.numeric(d[[v]]))
    if (all(is.na(x))) next
    r <- data.frame(variable = labs[[v]], statistic = "mean (sd)",
                    stringsAsFactors = FALSE)
    for (k in lv) {
      s <- g == k & is.finite(x)
      m <- sum(w[s] * x[s]) / sum(w[s])
      sdv <- sqrt(sum(w[s] * (x[s] - m)^2) / sum(w[s]))
      r[[k]] <- paste0(formatC(m, format = "f", digits = 1, big.mark = ","),
                       " (", formatC(sdv, format = "f", digits = 1,
                                     big.mark = ","), ")")
    }
    rows[[length(rows) + 1]] <- r
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' What a bundle records about the household profiles
#'
#' A bundle holds no household record, but it keeps the number of
#' households by country and year, the poverty lines and the regional
#' sample sizes. These tables are what the Profiles tab shows when no
#' household data is loaded.
#'
#' @param b An `spc_bundle`.
#' @return `bundle_households()`: households by country (rows) and year
#'   (columns). `bundle_poverty_lines()`: poverty lines by country and year.
#'   `bundle_units()`: regions with their sample sizes.
#' @export
#' @examples
#' b <- demo_bundle()
#' bundle_households(b)
#' bundle_poverty_lines(b)
#' head(bundle_units(b))
bundle_households <- function(b) {
  hh <- b$meta$profile$households
  if (is.null(hh)) return(NULL)
  w <- stats::reshape(hh[, c("country", "year", "n")], idvar = "country",
                      timevar = "year", direction = "wide")
  names(w) <- sub("^n\\.", "n_", names(w))
  w <- w[order(w$country), ]
  tot <- data.frame(country = "Total", t(colSums(w[, -1, drop = FALSE])),
                    check.names = FALSE)
  out <- rbind(w, tot)
  rownames(out) <- NULL
  out
}

#' @rdname bundle_households
#' @export
bundle_poverty_lines <- function(b) {
  pl <- b$meta$profile$poverty_lines %||% b$spec$poverty_lines
  if (is.null(pl)) return(NULL)
  pl <- .plain(pl)
  pl <- pl[order(pl$country, pl$year), c("country", "year", "poverty_line")]
  rownames(pl) <- NULL
  if (identical(b$meta$mode, "legacy") && !is.null(b$spec$legacy)) {
    ll <- b$spec$legacy$poverty_lines
    if (!is.null(ll))
      pl$line_used_legacy <- ll$poverty_line[match(pl$year, ll$year)]
  }
  pl
}

#' @rdname bundle_households
#' @export
bundle_units <- function(b) .plain(b$units)
