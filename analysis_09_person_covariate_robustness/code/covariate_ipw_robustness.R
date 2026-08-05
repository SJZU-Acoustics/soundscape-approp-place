# Analysis 09 — are the place/stimulus effects composition artefacts?
# The three headline terms (T1 LAeq slope, T2 natural-share effect,
# T3 LAeq x natural-share interaction) are re-estimated under progressively
# fuller person-covariate adjustment, then under inverse-probability weighting
# for acoustic complete-case selection (P12 analysis_17 pattern). Education
# codes are disjoint across arms, so factor(education_raw) yields arm-nested
# education dummies automatically. Sites with zero acoustic coverage (Fangta,
# Quan) cannot be reweighted and stay excluded by construction.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_09_person_covariate_robustness/outcome")

d <- load_sa_data("pooled") %>%
  mutate(education = factor(education_raw))

HEAD_TERMS <- c("laeq_a_zl", "natural_share_zl", "laeq_a_zl:natural_share_zl")

extract <- function(fit, model_tag, n) {
  broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(term %in% HEAD_TERMS) %>%
    transmute(model = model_tag, n = n, term, estimate, std.error, p.value)
}

# (a) Covariate ladder
dd <- d %>% drop_na(soundscape_appropriateness_zl, laeq_a_zl, natural_share_zl)
lad <- list(
  base = ~ laeq_a_zl * natural_share_zl + language + (1 | site),
  plus_demo = ~ laeq_a_zl * natural_share_zl + age_dec + gender + who5_z +
    language + (1 | site),
  plus_education = ~ laeq_a_zl * natural_share_zl + age_dec + gender + who5_z +
    education + language + (1 | site)
)
ladder <- imap_dfr(lad, function(rhs, tag) {
  f <- update(rhs, soundscape_appropriateness_zl ~ .)
  vars <- setdiff(all.vars(f), "site")
  di <- dd %>% drop_na(any_of(vars))
  extract(lmer(f, data = di), tag, nrow(di))
})
write_csv(ladder, file.path(OUT, "headline_covariate_ladder.csv"))

# (b) IPW for acoustic complete-case selection
battery <- ACOUSTIC$var
d_ipw <- d %>%
  mutate(complete_ac = as.integer(complete.cases(across(all_of(battery))))) %>%
  drop_na(age_dec, gender, who5_z) %>%
  group_by(site) %>% filter(any(complete_ac == 1)) %>% ungroup()
sel <- glm(complete_ac ~ site + age_dec + gender + who5_z, family = binomial, data = d_ipw)
d_ipw <- d_ipw %>%
  mutate(p_complete = predict(sel, type = "response"),
         w = if_else(complete_ac == 1, 1 / p_complete, NA_real_),
         w = pmin(w, quantile(w, 0.99, na.rm = TRUE)))
dw <- d_ipw %>% filter(complete_ac == 1) %>%
  drop_na(soundscape_appropriateness_zl, laeq_a_zl, natural_share_zl)
f <- soundscape_appropriateness_zl ~ laeq_a_zl * natural_share_zl + language + (1 | site)
ipw_tab <- bind_rows(
  extract(lmer(f, data = dw), "complete_case_same_subset", nrow(dw)),
  extract(lmer(f, data = dw, weights = w), "ipw_weighted", nrow(dw))
)
write_csv(ipw_tab, file.path(OUT, "headline_ipw_comparison.csv"))
write_csv(
  tibble(n_eligible = nrow(d_ipw), n_complete = sum(d_ipw$complete_ac),
         w_median = median(dw$w), w_p99 = max(dw$w)),
  file.path(OUT, "ipw_weight_summary.csv")
)

message("Analysis 09 outputs written")
