# Analysis 10 — model-scale and site-structure robustness for the three
# headline terms (T1 LAeq, T2 natural share, T3 their interaction).
# (a) Ordinal: proportional-odds polr on the raw 1-5 SA item (site + language
#     fixed effects) — does treating SA as interval distort anything?
# (b) Leave-one-site-out across all 30 sites (lm with site fixed effects for
#     speed; estimates match lmer closely at these ns) — sign flips, min/max.
# (c) Equal-site weighting (w = 1/n_site) — are big sites driving the result?
# (d) 1,000-resample within-site bootstrap (house rule) — percentile CIs.

source("_shared/helpers.R")
suppressPackageStartupMessages(library(MASS, exclude = "select"))
OUT <- file.path(PROJECT_DIR, "analysis_10_ordinal_and_site_robustness/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, laeq_a_zl, natural_share_zl) %>%
  mutate(sa_ord = factor(soundscape_appropriateness, ordered = TRUE))

HEAD_TERMS <- c("laeq_a_zl", "natural_share_zl", "laeq_a_zl:natural_share_zl")
f_lm <- soundscape_appropriateness_zl ~ laeq_a_zl * natural_share_zl + site

# Reference fit (lm, site FE) and the lmer original for comparison
ref_lm <- lm(f_lm, data = d)
ref_lmer <- lmer(soundscape_appropriateness_zl ~ laeq_a_zl * natural_share_zl +
                   language + (1 | site), data = d)
ref_tab <- bind_rows(
  broom::tidy(ref_lm) %>% filter(term %in% HEAD_TERMS) %>%
    transmute(model = "lm_siteFE", term, estimate, std.error, p.value),
  broom.mixed::tidy(ref_lmer, effects = "fixed") %>% filter(term %in% HEAD_TERMS) %>%
    transmute(model = "lmer_siteRE", term, estimate, std.error, p.value)
)

# (a) Ordinal
m_ord <- polr(sa_ord ~ laeq_a_zl * natural_share_zl + site, data = d, Hess = TRUE)
ord_tab <- broom::tidy(m_ord) %>%
  filter(term %in% HEAD_TERMS) %>%
  mutate(p.value = 2 * pnorm(-abs(statistic))) %>%
  transmute(model = "polr_ordinal", term, estimate, std.error, p.value)
write_csv(bind_rows(ref_tab, ord_tab), file.path(OUT, "ordinal_vs_linear.csv"))

# (b) Leave-one-site-out
loso <- map_dfr(levels(droplevels(d$site)), function(s) {
  fit <- lm(f_lm, data = filter(d, site != s))
  broom::tidy(fit) %>% filter(term %in% HEAD_TERMS) %>%
    transmute(dropped_site = s, term, estimate, p.value)
})
loso_summary <- loso %>%
  left_join(broom::tidy(ref_lm) %>% filter(term %in% HEAD_TERMS) %>%
              dplyr::select(term, ref_estimate = estimate), by = "term") %>%
  group_by(term) %>%
  summarise(
    ref_estimate = first(ref_estimate),
    min_estimate = min(estimate), max_estimate = max(estimate),
    n_sign_flips = sum(sign(estimate) != sign(ref_estimate)),
    worst_p = max(p.value),
    site_at_min = dropped_site[which.min(estimate)],
    site_at_max = dropped_site[which.max(estimate)],
    .groups = "drop"
  )
write_csv(loso, file.path(OUT, "loso_full.csv"))
write_csv(loso_summary, file.path(OUT, "loso_summary.csv"))

# (c) Equal-site weighting
d_w <- d %>% group_by(site) %>% mutate(w_eq = 1 / n()) %>% ungroup()
eq_tab <- broom::tidy(lm(f_lm, data = d_w, weights = w_eq)) %>%
  filter(term %in% HEAD_TERMS) %>%
  transmute(model = "equal_site_weight", term, estimate, std.error, p.value)
write_csv(eq_tab, file.path(OUT, "equal_site_weight.csv"))

# (d) Within-site bootstrap, 1,000 resamples (house rule)
set.seed(20260610)
boot <- map_dfr(seq_len(1000), function(b) {
  db <- d %>% group_by(site) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
  fit <- lm(f_lm, data = db)
  tibble(b = b, term = HEAD_TERMS, estimate = coef(fit)[HEAD_TERMS])
})
boot_ci <- boot %>%
  group_by(term) %>%
  summarise(
    boot_mean = mean(estimate),
    ci_lo = quantile(estimate, 0.025), ci_hi = quantile(estimate, 0.975),
    excludes_zero = (ci_lo > 0) | (ci_hi < 0),
    .groups = "drop"
  )
write_csv(boot_ci, file.path(OUT, "bootstrap_1000_ci.csv"))

message("Analysis 10 outputs written")
