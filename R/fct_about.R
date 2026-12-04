# About: authorship, funding, citations and licences.

#' Citations, authorship and licences of the platform
#'
#' @return A list with `author`, `funder`, `citations` (a data frame with
#'   `key`, `text` and `url`), `repos` (a data frame) and `licences`
#'   (character).
#' @export
#' @examples
#' about_info()$citations$text
about_info <- function() {
  list(
    author = "Ibrahim Niankara (author and maintainer), Ibrahim.niankara@aau.ac.ae",
    funder = paste0("BRASS Digital Lab (funder): LLC registered in Burkina ",
                    "Faso, RCCM BF-OUA-01-2026-B13-02466; ",
                    "https://brassbe1982-bdlweb.share.connect.posit.cloud/"),
    citations = data.frame(
      key = c("Niankara2025GCET", "Niankara2026SPC"),
      text = c(paste0(
        "Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. ",
        "and Alghool, S. (2025). The Impact of Artificial Intelligence on ",
        "Fresh Graduate Labor Demand: A Theoretical and Empirical Analysis ",
        "with Industry and Firm Heterogeneity. 2025 Global Congress on ",
        "Emerging Technologies (GCET), Lyon, France. IEEE. ",
        "doi:10.1109/GCET68529.2025.11450624"),
        paste0(
          "Niankara, I. (under review). Application of Advanced Statistical ",
          "Process Control methodologies to Regional Consumption Process ",
          "Monitoring: Evidence from the WAEMU bloc.")),
      url = c("https://doi.org/10.1109/GCET68529.2025.11450624", ""),
      stringsAsFactors = FALSE),
    repos = data.frame(
      package = c("RegionSPC (core)", "RegionSPCapp (this platform)"),
      url = c("https://github.com/brassbe1982/RegionSPC",
              "https://github.com/brassbe1982/RegionSPCapp"),
      stringsAsFactors = FALSE),
    licences = c(
      "Code of RegionSPC and RegionSPCapp: MIT licence (c) 2026 Ibrahim Niankara.",
      paste0("WAEMU region boundaries (RegionSPC::waemu_regions): built from ",
             "geoBoundaries (Runfola et al. 2020, CC BY 4.0, CC BY 3.0 IGO, ",
             "public domain or ODbL 1.0 by country) and Natural Earth ",
             "(public domain); the layer as a whole is licensed under the ",
             "Open Database License (ODbL) 1.0, with OpenStreetMap ",
             "contributors credited. See ",
             "system.file('COPYRIGHTS', package = 'RegionSPC')."),
      paste0("Survey data: EHCVM 2018/19 and 2021/22 (World Bank Microdata ",
             "Library) are not redistributed; the platform ships synthetic ",
             "households and aggregate results only."),
      "Map tiles: OpenStreetMap, (c) OpenStreetMap contributors (ODbL)."))
}

#' Versions of the platform and its core
#'
#' @return A data frame with `component` and `version`.
#' @export
#' @examples
#' app_versions()
app_versions <- function() {
  v <- function(p) tryCatch(as.character(utils::packageVersion(p)),
                            error = function(e) "not installed")
  data.frame(component = c("RegionSPCapp", "RegionSPC", "shiny", "bslib",
                           "R"),
             version = c(v("RegionSPCapp"), v("RegionSPC"), v("shiny"),
                         v("bslib"), paste(R.version$major, R.version$minor,
                                           sep = ".")),
             stringsAsFactors = FALSE)
}
