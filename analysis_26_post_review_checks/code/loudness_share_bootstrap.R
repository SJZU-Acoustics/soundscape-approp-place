# Analysis 26 (part 2) — bootstrap CI for the loudness-conditioning share.
# The manuscript reports that 9.9% of the natural-share gradient is removed by
# conditioning on perceived loudness (analysis_25 spec, reproduced exactly).
# Post-review sensitivity: percentile CI from 1,000 site-stratified respondent
# resamples (house default N).

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_26_post_review_checks/outcome")
set.seed(20260805)

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, natural_share_zl, perceived_loudness_zl)

share_once <- function(dd) {
  b_tot <- fixef(lme4::lmer(
    soundscape_appropriateness_zl ~ natural_share_zl + language + (1 | site),
    data = dd))[["natural_share_zl"]]
  b_dir <- fixef(lme4::lmer(
    soundscape_appropriateness_zl ~ natural_share_zl + perceived_loudness_zl +
      language + (1 | site), data = dd))[["natural_share_zl"]]
  1 - b_dir / b_tot
}

point <- share_once(d)
draws <- map_dbl(seq_len(1000), function(i) {
  dd <- d %>% group_by(site) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
  tryCatch(suppressMessages(suppressWarnings(share_once(dd))), error = function(e) NA_real_)
})
write_csv(
  tibble(point = point, n_draws = sum(!is.na(draws)),
         ci_low = quantile(draws, 0.025, na.rm = TRUE),
         ci_high = quantile(draws, 0.975, na.rm = TRUE)),
  file.path(OUT, "loudness_share_bootstrap.csv"))
message("Loudness-share bootstrap written")
