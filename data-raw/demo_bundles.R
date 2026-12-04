# Builds the demonstration bundles of inst/extdata from the synthetic WAEMU
# households of RegionSPC (RegionSPC::waemu_synthetic; no real household
# record). The corrected bundle carries a Phase II extract from a light
# MPLPMS fit (about 5 minutes); the legacy bundle reproduces the published
# computation on the same synthetic data. Run from the package root:
#   Rscript data-raw/demo_bundles.R
library(RegionSPC)
p <- suppressWarnings(harmonise_profiles(read_ehcvm_welfare_df(waemu_synthetic)))
g <- bloc_geometry()
gs <- g[g$region_id %in% unique(p$region_id), ]
adj <- mplpms_adjacency(gs)
f <- mplpms_formula(p, mean_covariates = c("year", "wave", "milieu", "hhsize"),
                    disp_covariates = "year", age_smooth = FALSE,
                    factors = c("year", "wave", "milieu"), xt = adj)
fit <- mplpms(p, formula = f, iterlimsp = 5)
ex <- list(name = "demo_light_N",
           table = within(mplpms_table(list(fit), n.sim = 100),
                          model <- "demo_light_N"),
           settings = fit$settings,
           regional = mplpms_regional(fit),
           probs_mean = mplpms_probs(fit, "bloc_mean"))
ex$regional$geometry <- NULL
ex$probs_mean$households <- NULL
bc <- run_monitoring(bloc_waemu(), p, mplpms_fit = ex)
bl <- run_monitoring(bloc_waemu(), p, legacy = TRUE,
                     steps = c("indices", "signals", "register", "anova",
                               "policy"))
dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)
save_bundle(bc, "inst/extdata/demo_bundle_corrected.rds")
save_bundle(bl, "inst/extdata/demo_bundle_legacy.rds")
print(bc)
print(bl)
