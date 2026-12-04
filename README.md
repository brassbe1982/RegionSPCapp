# RegionSPCapp

A Shiny platform for the statistical process control of regional household
consumption, companion of the R package
[RegionSPC](https://github.com/brassbe1982/RegionSPC). It is bloc-agnostic;
the West African Economic and Monetary Union (WAEMU) is the built-in case
study.

## Installation

```r
# install.packages("remotes")
remotes::install_github("brassbe1982/RegionSPC")
remotes::install_github("brassbe1982/RegionSPCapp")
```

## Use

```r
library(RegionSPCapp)
run_regionspc_app(demo = TRUE)                    # synthetic demonstration
run_regionspc_app(bundles = c("waemu_bundle_legacy.rds",
                              "waemu_bundle_corrected.rds"))
run_regionspc_app(demo = TRUE, lang = "fr")       # French interface
```

A results bundle (`RegionSPC::run_monitoring()`, saved with
`RegionSPC::save_bundle()`) holds aggregates only. Every tab works with a
bundle alone and says what it needs when household data or Phase II results
are absent.

| Tab | Content |
|---|---|
| Data | saved bundles, the demonstration, household data (rds profile, any bloc CSV via `as_profile()`, raw EHCVM files, the legacy RData), validation report, bloc-specification viewer and editor |
| Profiles | Table 3 descriptives, histograms and Lorenz curves (household data); what the bundle records otherwise |
| Phase I charts | leaflet maps by index, profile (level or growth), region or nation, with the centre line and the flags of the article's rules or of the calibrated rules; control and funnel charts; legacy / corrected toggle |
| Tests | ANOVA, Tukey, Welch and Games-Howell tables |
| Register | Table 9 with a priority filter and CSV export |
| Phase II | the stored MPLPMS extract (Table 7 row, regional effects, tau map, joint probabilities, smooths); an optional new fit in the background (`ExtendedTask` + mirai) |
| Link and policy | Tables 8 and 10 with country and region filters |
| Sensitivity | stored limitation results (Sections 5.2-5.3) and light analyses on demand |
| Reports | `RegionSPC::render_report()` in English or French, html, docx or pdf |
| Errata | `RegionSPC::compare_legacy()` when both bundles are loaded |
| About | author, funder, citations, repositories, licences |

For Posit Connect, deploy `inst/app/app.R`; settings come from the
environment variables `REGIONSPC_BUNDLES`, `REGIONSPC_PROFILE`,
`REGIONSPC_RESULTS`, `REGIONSPC_LANG` and `REGIONSPC_DEMO`.

## Citation

Please cite

* Niankara, I. (under review). Application of Advanced Statistical Process
  Control methodologies to Regional Consumption Process Monitoring: Evidence
  from the WAEMU bloc.
* Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. and
  Alghool, S. (2025). The Impact of Artificial Intelligence on Fresh Graduate
  Labor Demand: A Theoretical and Empirical Analysis with Industry and Firm
  Heterogeneity. *2025 Global Congress on Emerging Technologies (GCET)*,
  IEEE. doi:10.1109/GCET68529.2025.11450624

(`citation("RegionSPCapp")`).

## Licence

The code is released under the MIT licence (c) 2026 Ibrahim Niankara. The
WAEMU region boundaries shipped with RegionSPC are licensed under the ODbL
1.0 and come from geoBoundaries (CC BY / public domain / ODbL by country) and
Natural Earth; see `system.file("COPYRIGHTS", package = "RegionSPC")`. No
survey microdata is distributed: the demonstration uses synthetic households.

Development of RegionSPCapp is funded by the BRASS Digital Lab.
