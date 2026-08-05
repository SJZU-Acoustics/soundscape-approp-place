# Analysis 18 — structural robustness for T2/T3.
# (1) Mundlak within/between decomposition: does composition act moment-to-
#     moment within a place, or only between places?
# (2) Site-level cluster bootstrap (1,000 resamples of the 30 sites with
#     replacement, duplicates relabelled) — the inference that respects
#     site sampling.
# (3) Outcome controls: natural share -> perceived loudness (positive control,
#     expect negative) and -> ISO eventfulness (contrast outcome, expect weak)
#     vs -> SA.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_18_mundlak_and_cluster_structure/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, laeq_a_zl, natural_share_zl)

# (1) Mundlak
d_m <- d %>%
  group_by(site) %>%
  mutate(ns_sitemean = mean(natural_share_zl), ns_within = natural_share_zl - ns_sitemean,
         laeq_sitemean = mean(laeq_a_zl), laeq_within = laeq_a_zl - laeq_sitemean) %>%
  ungroup()
m_mund <- lmer(soundscape_appropriateness_zl ~ ns_within + ns_sitemean +
                 laeq_within + laeq_sitemean + laeq_within:ns_within +
                 language + (1 | site), data = d_m)
write_csv(
  broom.mixed::tidy(m_mund, effects = "fixed") %>%
    filter(term != "(Intercept)", !startsWith(term, "language")) %>%
    select(term, estimate, std.error, p.value),
  file.path(OUT, "mundlak_decomposition.csv"))

# (2) Site-cluster bootstrap
f_fe <- soundscape_appropriateness_zl ~ laeq_a_zl * natural_share_zl + site_b
sites <- unique(as.character(d$site))
set.seed(20260610)
cl_boot <- map_dfr(seq_len(1000), function(i) {
  picked <- sample(sites, length(sites), replace = TRUE)
  db <- imap_dfr(picked, ~ d %>% filter(site == .x) %>%
                   mutate(site_b = paste0(.x, "_copy", .y)))
  bb <- coef(lm(f_fe, data = db))
  tibble(t2 = bb[["natural_share_zl"]], t3 = bb[["laeq_a_zl:natural_share_zl"]])
})
write_csv(
  tibble(
    term = c("natural_share_zl", "laeq_a_zl:natural_share_zl"),
    boot_mean = c(mean(cl_boot$t2), mean(cl_boot$t3)),
    ci_lo = c(quantile(cl_boot$t2, 0.025), quantile(cl_boot$t3, 0.025)),
    ci_hi = c(quantile(cl_boot$t2, 0.975), quantile(cl_boot$t3, 0.975)),
    excludes_zero = c(quantile(cl_boot$t2, 0.025) > 0 | quantile(cl_boot$t2, 0.975) < 0,
                      quantile(cl_boot$t3, 0.025) > 0 | quantile(cl_boot$t3, 0.975) < 0)
  ),
  file.path(OUT, "site_cluster_bootstrap.csv"))

# (3) Outcome controls
ctrl <- map_dfr(c("soundscape_appropriateness_zl", "perceived_loudness_zl", "isoe_zl"),
                function(outc) {
  dd <- d %>% drop_na(all_of(outc))
  fit <- lmer(as.formula(paste(outc, "~ natural_share_zl + language + (1 | site)")),
              data = dd)
  tidy_term(fit, "natural_share_zl") %>%
    transmute(outcome = sub("_zl$", "", outc), n = nrow(dd), estimate, std.error, p.value)
})
write_csv(ctrl, file.path(OUT, "outcome_controls.csv"))

message("Analysis 18 outputs written")
