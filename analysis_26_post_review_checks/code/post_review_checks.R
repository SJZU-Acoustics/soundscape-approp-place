# Analysis 26 — post-review formal checks (2026-08-05).
# Post-review sensitivities, not declared-family members: reported with native
# p and labelled as such wherever they enter the manuscript.
#   A  Cross-arm Wald contrasts for the H2 arm-difference claims: the paper
#      states the human-sound park penalty is Chinese with no European
#      counterpart, but S13 reports only per-arm estimates. The arms are
#      disjoint samples, so delta = b_C - b_E with SE = sqrt(se_C^2 + se_E^2).
#   A2 Heritage dissociation as a direct paired-outcome test: (SA - ISOP)
#      difference outcome regressed on the mutually adjusted sources within
#      heritage sites, instead of "significant on one outcome, not the other".
#   B  Natural share and LAeq from ONE joint model on complete cases, with
#      marginal-R2 decrements, anchoring the abstract's fourfold comparison.
#   C  Threshold-specific cumulative logits (SA >= k) replacing the quantile
#      regression as lower-tail evidence (mass points make tau-specific
#      estimates degenerate on a five-point item).

source("_shared/helpers.R")
suppressPackageStartupMessages(library(performance))
OUT <- file.path(PROJECT_DIR, "analysis_26_post_review_checks/outcome")

# ---- A: cross-arm contrasts (specs mirror analysis_22) ---------------------
prep <- function(arm) {
  load_sa_data(arm) %>%
    filter(space_class %in% c("park", "civic_square", "civic_cultural")) %>%
    mutate(class2 = factor(if_else(space_class == "park", "park", "civic"),
                           levels = c("park", "civic"))) %>%
    drop_na(soundscape_appropriateness_zl, all_of(paste0(SOURCES, "_zl")))
}

arm_terms <- function(arm) {
  d <- prep(arm)
  lang <- if (arm == "china") "" else "+ language"
  f1 <- as.formula(paste(
    "soundscape_appropriateness_zl ~ natural_share_zl * class2", lang, "+ (1 | site)"))
  f2 <- as.formula(paste(
    "soundscape_appropriateness_zl ~ human_sounds_zl * class2 + traffic_noise_zl +",
    "natural_sounds_zl + other_noise_zl", lang, "+ (1 | site)"))
  slope <- function(cl, f_rhs) {
    dd <- filter(d, class2 == cl)
    ff <- as.formula(paste("soundscape_appropriateness_zl ~", f_rhs, lang, "+ (1 | site)"))
    tidy_term(lmer(ff, data = dd), sub("[ +].*$", "", f_rhs))
  }
  bind_rows(
    tidy_term(lmer(f1, data = d), "natural_share_zl:class2civic") %>%
      mutate(quantity = "natural_x_civic_interaction"),
    tidy_term(lmer(f2, data = d), "human_sounds_zl:class2civic") %>%
      mutate(quantity = "human_x_civic_interaction"),
    slope("park", "natural_share_zl") %>% mutate(quantity = "natural_park_slope"),
    slope("park",
          "human_sounds_zl + traffic_noise_zl + natural_sounds_zl + other_noise_zl") %>%
      mutate(quantity = "human_park_slope")
  ) %>% mutate(arm = arm)
}

tt <- bind_rows(arm_terms("china"), arm_terms("europe"))
contrasts <- tt %>%
  select(quantity, arm, estimate, std.error) %>%
  pivot_wider(names_from = arm, values_from = c(estimate, std.error)) %>%
  mutate(delta = estimate_china - estimate_europe,
         se = sqrt(std.error_china^2 + std.error_europe^2),
         z = delta / se,
         p = 2 * pnorm(-abs(z)))
write_csv(contrasts, file.path(OUT, "arm_contrasts.csv"))

# ---- A2: heritage paired-outcome dissociation test -------------------------
dh <- load_sa_data("pooled") %>%
  filter(space_class == "heritage_civic") %>%
  drop_na(soundscape_appropriateness_zl, isop_zl, all_of(paste0(SOURCES, "_zl"))) %>%
  mutate(sa_minus_isop = soundscape_appropriateness_zl - isop_zl)
f_src <- "~ human_sounds_zl + traffic_noise_zl + natural_sounds_zl + other_noise_zl + language + (1 | site)"
heritage <- bind_rows(
  tidy_term(lmer(as.formula(paste("soundscape_appropriateness_zl", f_src)), data = dh),
            "human_sounds_zl") %>% mutate(outcome = "SA"),
  tidy_term(lmer(as.formula(paste("isop_zl", f_src)), data = dh),
            "human_sounds_zl") %>% mutate(outcome = "ISOP"),
  tidy_term(lmer(as.formula(paste("sa_minus_isop", f_src)), data = dh),
            "human_sounds_zl") %>% mutate(outcome = "SA_minus_ISOP")
) %>% mutate(n = nrow(dh), n_sites = n_distinct(dh$site_key))
write_csv(heritage, file.path(OUT, "heritage_dissociation_test.csv"))

# ---- B: joint model on complete cases --------------------------------------
dj <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, natural_share_zl, laeq_a_zl)
m_joint <- lmer(soundscape_appropriateness_zl ~ natural_share_zl + laeq_a_zl +
                  language + (1 | site), data = dj)
m_no_ns <- update(m_joint, . ~ . - natural_share_zl)
m_no_la <- update(m_joint, . ~ . - laeq_a_zl)
r2m <- function(m) suppressWarnings(performance::r2_nakagawa(m)$R2_marginal)
joint <- broom.mixed::tidy(m_joint, effects = "fixed", conf.int = TRUE) %>%
  filter(term %in% c("natural_share_zl", "laeq_a_zl")) %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  mutate(n = nrow(dj), n_sites = n_distinct(dj$site_key),
         delta_r2_marginal = c(r2m(m_joint) - r2m(m_no_ns),
                               r2m(m_joint) - r2m(m_no_la)))
write_csv(joint, file.path(OUT, "joint_model_complete_cases.csv"))

# ---- C: threshold-specific cumulative logits -------------------------------
dt <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness, natural_share_zl)
thresholds <- map_dfr(2:5, function(k) {
  dd <- dt %>% mutate(y = as.integer(soundscape_appropriateness >= k))
  m <- glmer(y ~ natural_share_zl + language + (1 | site), family = binomial,
             data = dd, control = glmerControl(optimizer = "bobyqa"))
  # Log-odds are not comparable across cut points with different prevalences;
  # the average marginal effect gives the same slope on the probability scale.
  p_hat <- fitted(m)
  broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE) %>%
    filter(term == "natural_share_zl") %>%
    transmute(threshold = paste0("SA >= ", k), share_above = mean(dd$y),
              estimate, std.error, conf.low, conf.high, p.value,
              or = exp(estimate), or_low = exp(conf.low), or_high = exp(conf.high),
              ame_per_sd = mean(estimate * p_hat * (1 - p_hat)))
})
write_csv(thresholds, file.path(OUT, "threshold_specific_logits.csv"))

message("Analysis 26 fast checks written")
