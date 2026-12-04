# Reports (RegionSPC::render_report) and errata (RegionSPC::compare_legacy).

#' Find the Quarto command-line tool
#'
#' Looks in `QUARTO_PATH`, then asks the quarto R package, then the `PATH`,
#' then the copy of Quarto bundled with RStudio (as
#' `RegionSPC::render_report()` does).
#'
#' @return A list with `available` (logical), `path` and `message`.
#' @export
#' @examples
#' quarto_status()$available
quarto_status <- function() {
  ok <- function(p) length(p) == 1 && !is.na(p) && nzchar(p) &&
    file.exists(p)
  pkgs <- c("quarto", "yaml", "knitr", "rmarkdown")
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss))
    return(list(available = FALSE, path = NA_character_,
                message = paste("Install the R package(s):",
                                paste(miss, collapse = ", "))))
  cand <- c(Sys.getenv("QUARTO_PATH"),
            tryCatch(quarto::quarto_path(), error = function(e) ""),
            Sys.which("quarto"))
  if (.Platform$OS.type == "windows") {
    for (pf in unique(c(Sys.getenv("ProgramFiles"), "C:/Program Files",
                        file.path(Sys.getenv("LOCALAPPDATA"), "Programs"))))
      if (nzchar(pf))
        cand <- c(cand, file.path(pf, "RStudio", "resources", "app", "bin",
                                  "quarto", "bin", "quarto.exe"),
                  file.path(pf, "Quarto", "bin", "quarto.exe"))
  } else {
    cand <- c(cand,
              "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
              "/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto",
              "/usr/local/bin/quarto", "/opt/quarto/bin/quarto")
  }
  for (p in cand) if (!is.null(p) && ok(p))
    return(list(available = TRUE, path = normalizePath(p, winslash = "/"),
                message = paste("Quarto found:", normalizePath(p,
                                                              winslash = "/"))))
  list(available = FALSE, path = NA_character_,
       message = "The Quarto command-line tool was not found.")
}

.report_types <- c("Regional executive report" = "bloc",
                   "National report" = "national",
                   "Regional brief" = "regional_brief",
                   "Errata (legacy vs corrected)" = "errata",
                   "Technical appendix" = "technical")

#' Check the inputs of a report
#'
#' @param type Report type (`"bloc"`, `"national"`, `"regional_brief"`,
#'   `"errata"`, `"technical"`).
#' @param bundles List with the `corrected` and `legacy` bundles.
#' @param mode Mode of the bundle to report on.
#' @param country,region Country and region (for national reports and
#'   regional briefs).
#' @return A character string: `""` when the report can be rendered, else
#'   the reason.
#' @export
#' @examples
#' report_check("national", list(corrected = demo_bundle()), "corrected")
report_check <- function(type, bundles, mode = "corrected", country = "",
                         region = "") {
  if (is.null(bundles[[mode]])) return("No bundle of this mode is loaded.")
  if (type == "errata" && (is.null(bundles$legacy) ||
                           is.null(bundles$corrected)))
    return("The errata need both a legacy and a corrected bundle.")
  if (type == "national" && !nzchar(country %||% ""))
    return("Choose a country.")
  if (type == "regional_brief" && !nzchar(region %||% ""))
    return("Choose a region.")
  ""
}

#' Render a report from the app
#'
#' Wraps `RegionSPC::render_report()`; for the errata the corrected bundle
#' is the main bundle and the legacy bundle is passed as `legacy_bundle`.
#'
#' @inheritParams report_check
#' @param lang `"en"` or `"fr"`.
#' @param format `"html"`, `"pdf"` or `"docx"`.
#' @param output_dir Output folder.
#' @return The path of the rendered file.
#' @export
#' @examples
#' \dontrun{
#' f <- make_report("bloc", list(corrected = demo_bundle()), lang = "fr")
#' }
make_report <- function(type, bundles, mode = "corrected", lang = "en",
                        format = "html", country = "", region = "",
                        output_dir = tempfile("regionspc_app_report_")) {
  why <- report_check(type, bundles, mode, country, region)
  if (nzchar(why)) stop(why, call. = FALSE)
  q <- quarto_status()
  if (!q$available) stop(q$message, call. = FALSE)
  # the R process started by Quarto must find the same RegionSPC (e.g. a
  # private library), so the library paths of this session are passed on
  env <- c(QUARTO_PATH = q$path,
           R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  old <- Sys.getenv(names(env), unset = NA)
  do.call(Sys.setenv, as.list(env))
  on.exit(for (k in names(old)) {
    if (is.na(old[[k]])) Sys.unsetenv(k) else
      do.call(Sys.setenv, stats::setNames(list(old[[k]]), k))
  }, add = TRUE)
  params <- list()
  if (nzchar(country %||% "")) params$country <- country
  if (nzchar(region %||% "")) params$region <- region
  main <- if (type == "errata") bundles$corrected else bundles[[mode]]
  RegionSPC::render_report(
    main, type = type, lang = lang, format = format,
    output_dir = output_dir, params = params,
    legacy_bundle = if (type == "errata") bundles$legacy else NULL)
}

#' Errata: compare the legacy and corrected bundles
#'
#' @param legacy,corrected `spc_bundle`s of the two modes.
#' @return An `spc_errata` object (`RegionSPC::compare_legacy()`).
#' @export
#' @examples
#' er <- errata_compare(demo_bundle("legacy"), demo_bundle("corrected"))
#' er$summary
errata_compare <- function(legacy, corrected) {
  suppressWarnings(RegionSPC::compare_legacy(legacy, corrected))
}

#' One component of the errata as a table
#'
#' @param er An `spc_errata` object.
#' @param component `"summary"`, `"indices"`, `"signals"`, `"register"`,
#'   `"anova"`, `"mplpms"` or `"link"`.
#' @param level For indices and signals: `"region"`, `"country"` or `"all"`.
#' @param changed_only Keep changed rows only (indices: relative difference
#'   above 0.01%; growth: sign change; signals: `changed`; register: not
#'   kept; anova: `changed`).
#' @return A data frame or `NULL`.
#' @export
#' @examples
#' er <- errata_compare(demo_bundle("legacy"), demo_bundle("corrected"))
#' head(errata_table(er, "register"))
errata_table <- function(er, component = "summary", level = "all",
                         changed_only = FALSE) {
  d <- er[[component]]
  if (is.null(d)) return(NULL)
  d <- .plain(d)
  if (level != "all" && "level" %in% names(d))
    d <- d[d$level == level, , drop = FALSE]
  if (changed_only) {
    if (component == "indices") {
      g <- d$year == "growth"
      keep <- ifelse(g, d$sign_change %in% TRUE,
                     abs(d$rel_diff_pct) > 0.01)
      d <- d[keep %in% TRUE, , drop = FALSE]
    } else if (component %in% c("signals", "anova")) {
      d <- d[d$changed %in% TRUE, , drop = FALSE]
    } else if (component == "register") {
      d <- d[d$status != "kept", , drop = FALSE]
    }
  }
  .round_df(d)
}

#' Scatter plot of legacy against corrected values
#'
#' @param er An `spc_errata` object.
#' @param index Corrected index name.
#' @param year A profile year or `"growth"`.
#' @return A `ggplot`.
#' @export
#' @examples
#' er <- errata_compare(demo_bundle("legacy"), demo_bundle("corrected"))
#' errata_scatter(er, "fgt0", "2021")
errata_scatter <- function(er, index, year) {
  d <- er$indices
  d <- d[d$index == index & d$year == as.character(year) &
           d$level == "region", , drop = FALSE]
  ggplot2::ggplot(d, ggplot2::aes(x = .data$legacy, y = .data$corrected,
                                  colour = .data$country)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                         colour = "grey40") +
    ggplot2::geom_point(size = 2, alpha = 0.8) +
    ggplot2::labs(x = "Legacy (published)", y = "Corrected",
                  colour = "Country",
                  title = paste0(index_label(index), ", ",
                                 if (year == "growth") "growth rate (%)" else
                                   year),
                  subtitle = "Regions; the dashed line is legacy = corrected") +
    ggplot2::theme_minimal(base_size = 11)
}
