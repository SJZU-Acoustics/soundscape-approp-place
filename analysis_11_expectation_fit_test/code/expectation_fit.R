# Analysis 11 — the direct expectation-fit test. Theory: appropriateness is
# the match between what is heard and what the place-type leads one to expect.
# Operationalisation: for each respondent, the class-typical source profile is
# the mean 4-source vector over OTHER sites of the same class (leave-own-site-
# out, so a site never defines its own expectation); mismatch = Euclidean
# distance between the respondent's own source vector and that expectation.
# If mismatch predicts SA negatively BEYOND absolute composition quality
# (natural share) and pleasantness, appropriateness is fit, not quality.
# Specificity contrast: the same model on overall evaluation — fit should
# matter more for "appropriate" than for "good".

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_11_expectation_fit_test/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>%
  mutate(class4 = CLASS4(space_class)) %>%
  drop_na(all_of(SOURCES), soundscape_appropriateness_zl, isop_zl)

# Leave-own-site-out class expectation, then respondent-level mismatch.
site_means <- d %>%
  group_by(class4, site_key) %>%
  summarise(across(all_of(SOURCES), mean), n_site = n(), .groups = "drop")
loo_expect <- site_means %>%
  group_by(class4) %>%
  mutate(across(all_of(SOURCES),
                ~ (sum(.x * n_site) - .x * n_site) / (sum(n_site) - n_site),
                .names = "exp_{.col}")) %>%
  ungroup() %>%
  select(site_key, starts_with("exp_"))
d <- d %>%
  left_join(loo_expect, by = "site_key") %>%
  mutate(mismatch = sqrt((traffic_noise - exp_traffic_noise)^2 +
                           (human_sounds - exp_human_sounds)^2 +
                           (natural_sounds - exp_natural_sounds)^2 +
                           (other_noise - exp_other_noise)^2)) %>%
  group_by(language) %>%
  mutate(mismatch_zl = as.numeric(scale(mismatch))) %>%
  ungroup()
write_csv(
  d %>% group_by(class4) %>%
    summarise(n = n(), mismatch_mean = mean(mismatch), mismatch_sd = sd(mismatch),
              .groups = "drop"),
  file.path(OUT, "mismatch_descriptives.csv"))

# Models: mismatch alone -> + quality (natural share) -> + pleasantness -> + level
# The ISOP outcome skips the pleasantness step: isop_zl cannot sit on its own
# right-hand side (R silently drops the self-term, leaving a mislabelled no-op).
run_outcome <- function(outc, tag) {
  with_isop <- if (outc == "isop_zl") "" else "isop_zl + "
  steps <- list(
    mismatch_only = paste(outc, "~ mismatch_zl + language + (1 | site)"),
    plus_quality = paste(outc, "~ mismatch_zl + natural_share_zl + language + (1 | site)"),
    plus_pleasantness = paste0(outc, " ~ mismatch_zl + natural_share_zl + ", with_isop,
                               "language + (1 | site)"),
    plus_level = paste0(outc, " ~ mismatch_zl + natural_share_zl + ", with_isop,
                        "laeq_a_zl + language + (1 | site)")
  )
  if (outc == "isop_zl") steps$plus_pleasantness <- NULL
  imap_dfr(steps, function(f, step) {
    ff <- as.formula(f)
    dd <- d %>% drop_na(any_of(setdiff(all.vars(ff), "site")))
    tidy_term(lmer(ff, data = dd), "mismatch_zl") %>%
      transmute(outcome = tag, step, n = nrow(dd), estimate, std.error, p.value)
  })
}
path <- bind_rows(
  run_outcome("soundscape_appropriateness_zl", "SA"),
  run_outcome("overall_soundscape_zl", "OA"),
  run_outcome("isop_zl", "ISOP")
)
write_csv(path, file.path(OUT, "mismatch_coefficient_path.csv"))

# Does mismatch bite within every class, or only where expectations are sharp?
by_class <- map_dfr(unique(d$class4), function(cl) {
  dd <- filter(d, class4 == cl)
  fit <- lmer(soundscape_appropriateness_zl ~ mismatch_zl + natural_share_zl +
                isop_zl + language + (1 | site), data = dd)
  tidy_term(fit, "mismatch_zl") %>%
    transmute(class4 = cl, n = nrow(dd), estimate, std.error, p.value)
}) %>% mutate(q = fdr(p.value))
write_csv(by_class, file.path(OUT, "mismatch_by_class.csv"))

# Signed decomposition: is it deficit or excess of nature vs the expectation?
d <- d %>%
  mutate(nat_dev = natural_sounds - exp_natural_sounds,
         mech_dev = (traffic_noise + other_noise) / 2 -
           (exp_traffic_noise + exp_other_noise) / 2) %>%
  group_by(language) %>%
  mutate(nat_dev_zl = as.numeric(scale(nat_dev)),
         mech_dev_zl = as.numeric(scale(mech_dev))) %>%
  ungroup()
m_sign <- lmer(soundscape_appropriateness_zl ~ nat_dev_zl + mech_dev_zl + isop_zl +
                 language + (1 | site), data = d)
write_csv(
  broom.mixed::tidy(m_sign, effects = "fixed") %>%
    filter(term %in% c("nat_dev_zl", "mech_dev_zl")) %>%
    select(term, estimate, std.error, p.value),
  file.path(OUT, "signed_deviation_decomposition.csv"))

message("Analysis 11 outputs written")
