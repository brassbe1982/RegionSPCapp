`%||%` <- function(x, y) if (is.null(x)) y else x

# legacy (published) index name -> corrected name (as RegionSPC)
.legacy_to_corrected <- c(Atkinson = "atkinson", Gini = "gini",
                          watts = "watts", sen = "sen", foster1 = "fgt0",
                          foster0 = NA_character_)

#' Readable index labels
#'
#' @param index Index names as stored in a bundle (corrected or legacy).
#' @return A character vector of labels.
#' @export
#' @examples
#' index_label(c("gini", "fgt0", "foster1"))
index_label <- function(index) {
  lab <- c(atkinson = "Atkinson", gini = "Gini", watts = "Watts",
           sen = "Sen", sst = "Sen-Shorrocks-Thon",
           fgt0 = "FGT(0) headcount", fgt1 = "FGT(1) poverty gap",
           fgt2 = "FGT(2) severity", ge0 = "GE(0) mean log deviation",
           ge1 = "GE(1) Theil", ge2 = "GE(2)",
           Atkinson = "Atkinson (legacy)", Gini = "Gini (legacy)",
           foster1 = "foster1 = headcount (legacy)",
           foster0 = "foster0 (not a poverty measure; legacy)")
  out <- unname(lab[index])
  out[is.na(out)] <- index[is.na(out)]
  out
}

# map an index name between the legacy and corrected naming
.match_index <- function(index, to_mode) {
  if (is.null(index) || !length(index)) return(NULL)
  if (identical(to_mode, "corrected")) {
    if (index %in% names(.legacy_to_corrected))
      return(unname(.legacy_to_corrected[index]))
    return(index)
  }
  k <- match(index, .legacy_to_corrected)
  if (!is.na(k)) names(.legacy_to_corrected)[k] else index
}

# round the numeric columns of a data frame for display
.round_df <- function(d, digits = 4) {
  if (is.null(d)) return(NULL)
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  for (k in names(d)) if (is.numeric(d[[k]]) && !is.integer(d[[k]]))
    d[[k]] <- signif(d[[k]], digits)
  rownames(d) <- NULL
  d
}

# drop sf geometry and classes for tables
.plain <- function(d) {
  if (is.null(d)) return(NULL)
  if (inherits(d, "sf")) d <- sf::st_drop_geometry(d)
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  class(d) <- "data.frame"
  rownames(d) <- NULL
  d
}

.is_bundle <- function(x) inherits(x, "spc_bundle")

.bundle_years <- function(b) {
  b$meta$settings$years %||% attr(b$indices$region %||% b$signals$region,
                                  "years")
}
