# RegionSPCapp 0.1.0

* First release, aligned with RegionSPC 0.1.0: `Imports: RegionSPC (>= 0.1.0)`.
* Eleven tabs (Data, Profiles, Phase I charts, Tests, Register, Phase II,
  Link and policy, Sensitivity, Reports, Errata, About) as `mod_*` modules
  over pure `fct_*` functions; synthetic WAEMU demonstration bundles;
  background Phase II fits with `ExtendedTask` and mirai; English and French
  interface labels.
* Phase II "Covariate effects (%)" table: the intercepts of the mean
  equations are shown with their estimate and standard error but no
  percentage effect (`NA`), as in RegionSPC 0.1.0; bundles saved by earlier
  versions are displayed the same way.
* The demonstration bundle was updated accordingly (intercept percentages
  set to `NA`; nothing else changed).
* Phase II regional effect maps and tables show the identified regional
  total (country random effect + MRF effect) of `mplpms_regional()$totals`
  by default, as `RegionSPC::plot_mplpms_map()` does;
  `phase2_regional(effect = "within" | "mrf")` gives the within-country
  contrast or the raw MRF term. Extracts without totals (saved before
  RegionSPC 0.1.0, such as the synthetic demonstration bundle) show the raw
  MRF term.

# RegionSPCapp 0.0.0.9000

* First development version.
