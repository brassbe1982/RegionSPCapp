# User-interface strings in English and French. The table is kept in code
# (ASCII only, with \u escapes) so that the package needs no data file.

.app_strings <- function() {
  s <- c(
    # key | English | French
    "app_title", "RegionSPC platform", "Plateforme RegionSPC",
    "tab_data", "Data", "Donn\u00e9es",
    "tab_profiles", "Profiles", "Profils",
    "tab_phase1", "Phase I charts", "Cartes de phase I",
    "tab_tests", "Tests", "Tests",
    "tab_register", "Register", "Registre",
    "tab_phase2", "Phase II", "Phase II",
    "tab_link", "Link and policy", "Lien et politiques",
    "tab_sensitivity", "Sensitivity", "Sensibilit\u00e9",
    "tab_reports", "Reports", "Rapports",
    "tab_errata", "Errata", "Errata",
    "tab_about", "About", "\u00c0 propos",
    "mode", "Computation", "Calcul",
    "mode_corrected", "Corrected", "Corrig\u00e9",
    "mode_legacy", "Legacy (published)", "Historique (publi\u00e9)",
    "no_bundle", "No results bundle is loaded. Open the Data tab and load a saved bundle or the demonstration.",
      "Aucun r\u00e9sultat n'est charg\u00e9. Ouvrez l'onglet Donn\u00e9es et chargez un fichier de r\u00e9sultats ou la d\u00e9monstration.",
    "no_component", "The loaded bundle does not hold this part:", "Le fichier de r\u00e9sultats charg\u00e9 ne contient pas cette partie :",
    "no_microdata", "No household data is loaded; only what the bundle holds is shown.",
      "Aucune donn\u00e9e de m\u00e9nage n'est charg\u00e9e ; seul le contenu du fichier de r\u00e9sultats est affich\u00e9.",
    "source", "Source", "Source",
    "src_bundle", "Saved bundle (rds)", "R\u00e9sultats sauvegard\u00e9s (rds)",
    "src_demo", "Demonstration (synthetic WAEMU)", "D\u00e9monstration (UEMOA synth\u00e9tique)",
    "src_profile", "Household profile (rds)", "Profil des m\u00e9nages (rds)",
    "src_legacy", "Legacy RData (heavy)", "RData historique (lourd)",
    "src_ehcvm", "Raw EHCVM welfare files (heavy)", "Fichiers bien-\u00eatre EHCVM bruts (lourd)",
    "src_csv", "Bloc CSV (any bloc)", "CSV d'un bloc (tout bloc)",
    "load", "Load", "Charger",
    "load_demo", "Load the demonstration", "Charger la d\u00e9monstration",
    "build", "Build the bundles", "Construire les r\u00e9sultats",
    "clear", "Clear everything", "Tout effacer",
    "server_path", "or a path on the server", "ou un chemin sur le serveur",
    "loaded", "Loaded", "Charg\u00e9",
    "validation", "Validation", "Validation",
    "bloc_spec", "Bloc specification", "Sp\u00e9cification du bloc",
    "region", "Region", "R\u00e9gion",
    "country", "Country", "Pays",
    "level", "Level", "Niveau",
    "index", "Index", "Indice",
    "profile", "Profile", "Profil",
    "growth", "Growth (change)", "Croissance (variation)",
    "overlay", "Signal overlay", "Signaux superpos\u00e9s",
    "overlay_rule", "Paper rules (S2/S3)", "R\u00e8gles de l'article (S2/S3)",
    "overlay_cal", "Calibrated (S2*/S3*)", "Calibr\u00e9es (S2*/S3*)",
    "overlay_none", "None", "Aucun",
    "map", "Map", "Carte",
    "control_chart", "Control chart", "Carte de contr\u00f4le",
    "funnel", "Funnel", "Entonnoir",
    "table", "Table", "Tableau",
    "centre_line", "Centre line", "Ligne centrale",
    "test_set", "Profile tested", "Profil test\u00e9",
    "method", "Method", "M\u00e9thode",
    "priority", "Priority", "Priorit\u00e9",
    "register_kind", "Register", "Registre",
    "reg_rule", "Paper rules", "R\u00e8gles de l'article",
    "reg_cal", "Calibrated", "Calibr\u00e9",
    "download_csv", "Download CSV", "T\u00e9l\u00e9charger (CSV)",
    "param", "Parameter", "Param\u00e8tre",
    "stored_extract", "Stored extract", "Extrait enregistr\u00e9",
    "new_fit", "New fit (background)", "Nouvel ajustement (arri\u00e8re-plan)",
    "fit_warning", "A full MPLPMS fit of a bloc can take several hours (the corrected WAEMU fits took 2.5 to 7 hours). Use a subsample and an iteration limit for a quick look; the app stays usable while the fit runs.",
      "Un ajustement complet du MPLPMS peut durer plusieurs heures (2,5 \u00e0 7 heures pour l'UEMOA corrig\u00e9). Utilisez un sous-\u00e9chantillon et une limite d'it\u00e9rations pour un aper\u00e7u ; l'application reste utilisable pendant l'ajustement.",
    "run_fit", "Run the fit", "Lancer l'ajustement",
    "table8", "Table 8: link of the two phases", "Tableau 8 : lien entre les deux phases",
    "table10", "Table 10: policy map", "Tableau 10 : carte des politiques",
    "rules", "Policy rules", "R\u00e8gles de politique",
    "stored_results", "Stored results", "R\u00e9sultats enregistr\u00e9s",
    "light_runs", "Light analyses on demand", "Analyses l\u00e9g\u00e8res \u00e0 la demande",
    "run", "Run", "Lancer",
    "report_type", "Report type", "Type de rapport",
    "language", "Language", "Langue",
    "format", "Format", "Format",
    "render", "Render the report", "Produire le rapport",
    "download", "Download", "T\u00e9l\u00e9charger",
    "quarto_missing", "The Quarto command-line tool was not found. Install Quarto (https://quarto.org) or set QUARTO_PATH; reports are disabled.",
      "L'outil Quarto est introuvable. Installez Quarto (https://quarto.org) ou d\u00e9finissez QUARTO_PATH ; les rapports sont d\u00e9sactiv\u00e9s.",
    "errata_needs", "The errata compare a legacy and a corrected bundle: load both.",
      "Les errata comparent des r\u00e9sultats historiques et corrig\u00e9s : chargez les deux.",
    "component", "Component", "Composante",
    "all", "All", "Tous"
  )
  m <- matrix(s, ncol = 3, byrow = TRUE)
  data.frame(key = m[, 1], en = m[, 2], fr = m[, 3], stringsAsFactors = FALSE)
}

#' Translate an interface label
#'
#' Looks up an interface string in the English/French table of the app.
#' Unknown keys are returned unchanged; a missing French string falls back
#' to English.
#'
#' @param key String key(s).
#' @param lang `"en"` or `"fr"`.
#' @return A character vector.
#' @export
#' @examples
#' tr("tab_register", "fr")
#' tr(c("tab_data", "unknown_key"))
tr <- function(key, lang = "en") {
  lang <- if (identical(lang, "fr")) "fr" else "en"
  st <- .app_strings()
  i <- match(key, st$key)
  out <- ifelse(is.na(i), key, st[[lang]][i])
  out[is.na(out) | !nzchar(out)] <- st$en[i][is.na(out) | !nzchar(out)]
  unname(out)
}
