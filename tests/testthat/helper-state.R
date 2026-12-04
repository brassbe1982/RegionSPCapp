# shared fixtures: the shipped demonstration bundles (synthetic households)
demo_c <- function() demo_bundle("corrected")
demo_l <- function() demo_bundle("legacy")
demo_state <- function(profile = TRUE, legacy = TRUE) {
  bb <- list(demo_c())
  if (legacy) bb <- c(bb, list(demo_l()))
  app_state(bb, if (profile) demo_profile() else NULL)
}
# a bundle stripped to Phase I only (no tests, Phase II, link, policy)
bare_bundle <- function() {
  b <- demo_c()
  b$tests <- b$mplpms <- b$link <- b$policy <- NULL
  b$register <- NULL
  b
}
