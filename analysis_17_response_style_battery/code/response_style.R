# Analysis 17 — response-style battery (P10/P12 pattern adapted to SA).
# SA is a single item and the composition predictors are Likert self-reports,
# so both sides could share method variance. Three checks:
# (1) ipsatised composition — natural rating minus the respondent's own mean
#     over the four sources (acquiescence-proof predictor);
# (2) scale-use controls — respondent's mean and SD across the 8 adjectives
#     added to the headline models;
# (3) style-proof both sides — ipsatised predictor AND adjective-anchored SA
#     (SA residualised on respondent scale-use) together.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_17_response_style_battery/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, natural_share_zl, all_of(ADJECTIVES)) %>%
  mutate(
    src_person_mean = (traffic_noise + human_sounds + natural_sounds + other_noise) / 4,
    natural_ips = natural_sounds - src_person_mean,
    adj_mean = rowMeans(across(all_of(ADJECTIVES))),
    adj_sd = apply(across(all_of(ADJECTIVES)), 1, sd)
  ) %>%
  group_by(language) %>%
  mutate(natural_ips_zl = as.numeric(scale(natural_ips)),
         adj_mean_zl = as.numeric(scale(adj_mean)),
         adj_sd_zl = as.numeric(scale(adj_sd))) %>%
  ungroup()

HEAD2 <- c("natural_share_zl", "natural_ips_zl")
rows <- list()

# (1) ipsatised predictor
m1 <- lmer(soundscape_appropriateness_zl ~ natural_ips_zl + language + (1 | site), data = d)
rows$ips <- tidy_term(m1, "natural_ips_zl") %>%
  transmute(check = "ipsatised_predictor", term, estimate, std.error, p.value)

# (2) scale-use controls on the standard predictor
m2 <- lmer(soundscape_appropriateness_zl ~ natural_share_zl + adj_mean_zl +
             adj_sd_zl + language + (1 | site), data = d)
rows$scale <- broom.mixed::tidy(m2, effects = "fixed") %>%
  filter(term %in% c("natural_share_zl", "adj_mean_zl", "adj_sd_zl")) %>%
  transmute(check = "scale_use_controls", term, estimate, std.error, p.value)

# (3) both sides style-proofed: SA residualised on scale-use, ipsatised predictor
d <- d %>%
  mutate(sa_anchored = resid(lm(soundscape_appropriateness_zl ~ adj_mean_zl + adj_sd_zl,
                                data = cur_data_all())))
m3 <- lmer(sa_anchored ~ natural_ips_zl + language + (1 | site), data = d)
rows$both <- tidy_term(m3, "natural_ips_zl") %>%
  transmute(check = "both_sides_styleproof", term, estimate, std.error, p.value)

# Interaction under style controls (T3 guard)
d_l <- d %>% drop_na(laeq_a_zl)
m4 <- lmer(soundscape_appropriateness_zl ~ laeq_a_zl * natural_ips_zl + adj_mean_zl +
             adj_sd_zl + language + (1 | site), data = d_l)
rows$int <- broom.mixed::tidy(m4, effects = "fixed") %>%
  filter(term == "laeq_a_zl:natural_ips_zl") %>%
  transmute(check = "interaction_styleproof", term, estimate, std.error, p.value)

write_csv(bind_rows(rows), file.path(OUT, "response_style_battery.csv"))
message("Analysis 17 outputs written")
