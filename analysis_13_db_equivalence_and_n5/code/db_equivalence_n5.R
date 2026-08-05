# Analysis 13 — (a) the policy-quotable number: how many dB of quiet does one
# SD of perceived naturalness buy, in appropriateness terms? Ratio of the
# natural-share coefficient to the per-dB LAeq coefficient, bootstrap CI
# (1,000 within-site resamples; ratio inference is honest about a weak
# denominator). (b) N5 as the level metric: does the sensory-calibrated level
# strengthen T1/T3, and does the N5 x natural-share interaction pass the
# equal-site-weight test that LAeq failed?

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_13_db_equivalence_and_n5/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, laeq_a, natural_share_zl, loudness_n5_zl)

# (a) dB equivalence — raw-dB LAeq so the slope is per decibel
f_db <- soundscape_appropriateness_zl ~ laeq_a + natural_share_zl + site
fit_db <- lm(f_db, data = d)
b <- coef(fit_db)
point <- tibble(
  beta_laeq_per_db = b[["laeq_a"]],
  beta_natural_sd = b[["natural_share_zl"]],
  db_equivalent_per_sd_natural = abs(b[["natural_share_zl"]] / b[["laeq_a"]])
)
set.seed(20260610)
boot <- map_dfr(seq_len(1000), function(i) {
  db_ <- d %>% group_by(site) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
  bb <- coef(lm(f_db, data = db_))
  tibble(beta_laeq = bb[["laeq_a"]], beta_nat = bb[["natural_share_zl"]],
         ratio = abs(bb[["natural_share_zl"]] / bb[["laeq_a"]]),
         denom_negative = bb[["laeq_a"]] < 0)
})
boot_sum <- tibble(
  ratio_median = median(boot$ratio),
  ratio_ci_lo = quantile(boot$ratio, 0.025),
  ratio_ci_hi = quantile(boot$ratio, 0.975),
  share_denom_negative = mean(boot$denom_negative),
  beta_laeq_ci_lo = quantile(boot$beta_laeq, 0.025),
  beta_laeq_ci_hi = quantile(boot$beta_laeq, 0.975)
)
write_csv(bind_cols(point, boot_sum), file.path(OUT, "db_equivalence.csv"))

# (b) N5 as the level metric — screen, interaction, and the equal-weight test
HEAD <- c("loudness_n5_zl", "natural_share_zl", "loudness_n5_zl:natural_share_zl")
m_n5 <- lmer(soundscape_appropriateness_zl ~ loudness_n5_zl * natural_share_zl +
               language + (1 | site), data = d)
n5_tab <- broom.mixed::tidy(m_n5, effects = "fixed") %>%
  filter(term %in% HEAD) %>%
  transmute(model = "lmer_siteRE", term, estimate, std.error, p.value)
f_n5_fe <- soundscape_appropriateness_zl ~ loudness_n5_zl * natural_share_zl + site
d_w <- d %>% group_by(site) %>% mutate(w_eq = 1 / n()) %>% ungroup()
eq_tab <- broom::tidy(lm(f_n5_fe, data = d_w, weights = w_eq)) %>%
  filter(term %in% HEAD) %>%
  transmute(model = "equal_site_weight", term, estimate, std.error, p.value)
# LOSO sign-stability for the N5 interaction
loso <- map_dfr(unique(as.character(d$site)), function(s) {
  bb <- coef(lm(f_n5_fe, data = filter(d, site != s)))
  tibble(dropped_site = s, estimate = bb[["loudness_n5_zl:natural_share_zl"]])
})
loso_sum <- tibble(model = "loso_summary", term = "loudness_n5_zl:natural_share_zl",
                   estimate = NA, std.error = NA, p.value = NA,
                   min_est = min(loso$estimate), max_est = max(loso$estimate),
                   sign_flips = sum(sign(loso$estimate) !=
                                      sign(n5_tab$estimate[n5_tab$term == HEAD[3]])))
write_csv(bind_rows(n5_tab, eq_tab) %>%
            bind_rows(loso_sum %>% select(model, term, estimate, std.error, p.value)),
          file.path(OUT, "n5_headline_models.csv"))
write_csv(loso_sum, file.path(OUT, "n5_interaction_loso.csv"))

message("Analysis 13 outputs written")
