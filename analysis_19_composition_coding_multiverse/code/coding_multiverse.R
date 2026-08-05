# Analysis 19 — composition-coding multiverse. The headline (T2) and the
# interaction (T3) re-estimated under five codings of "naturalness": raw item,
# share of total, mechanical-vs-natural balance (sign reversed for
# comparability), binary natural-dominant, and within-respondent ipsatised.
# A result that holds across the grid is not a coding artefact.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_19_composition_coding_multiverse/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, laeq_a_zl, all_of(SOURCES)) %>%
  mutate(
    src_person_mean = (traffic_noise + human_sounds + natural_sounds + other_noise) / 4,
    natural_raw = natural_sounds,
    natural_balance_rev = -mech_vs_natural,
    natural_dominant = as.integer(natural_sounds > pmax(traffic_noise, human_sounds,
                                                        other_noise)),
    natural_ipsative = natural_sounds - src_person_mean
  ) %>%
  group_by(language) %>%
  mutate(across(c(natural_raw, natural_balance_rev, natural_dominant,
                  natural_ipsative),
                ~ as.numeric(scale(.x)), .names = "{.col}_zl")) %>%
  ungroup()

CODINGS <- c(share = "natural_share_zl", raw_item = "natural_raw_zl",
             balance_reversed = "natural_balance_rev_zl",
             dominant_binary = "natural_dominant_zl",
             ipsative = "natural_ipsative_zl")

grid <- imap_dfr(CODINGS, function(v, tag) {
  f <- as.formula(paste("soundscape_appropriateness_zl ~ laeq_a_zl *", v,
                        "+ language + (1 | site)"))
  fit <- lmer(f, data = d)
  broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(term %in% c(v, paste0("laeq_a_zl:", v))) %>%
    transmute(coding = tag,
              term = if_else(grepl(":", term), "T3_interaction", "T2_main"),
              estimate, std.error, p.value)
})
write_csv(grid, file.path(OUT, "coding_multiverse_grid.csv"))
message("Analysis 19 outputs written")
