# Analysis 27 — second post-review checks (2026-09-17).
# Post-review sensitivities, not declared-family members: reported with
# uncorrected p and labelled as such wherever they enter the manuscript.
#   A  Site differences beyond composition, tested in one model. Space class is
#      added to the composition model (likelihood-ratio test, class terms), and
#      the between-site SD is reported before and after composition with
#      profile intervals. This replaces the regression of site-level BLUPs on
#      class (analysis 14) as the displayed class test: BLUPs are shrunken
#      predictions and a second-stage regression ignores their uncertainty.
#   B  Site-cluster bootstrap (1,000) of the park-versus-civic moderations
#      within each arm, the same check analysis 20 applies to the pooled
#      moderations. Specs mirror analysis 22; site fixed effects as in 20.
#   C  The appropriate-but-not-pleasant class model within the European arm,
#      where one response scale is not mixed with the Mandarin one.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_27_second_review_checks/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

# ---- A: class and residual site differences beyond composition -------------
dp <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4(space_class),
                         levels = c("park", "civic", "heritage", "transport")))
COMP <- paste("natural_share_zl + human_sounds_zl + traffic_noise_zl +",
              "other_noise_zl + language")

site_sd <- function(fit, tag, n) {
  ci <- suppressMessages(confint(fit, parm = ".sig01", method = "profile", quiet = TRUE))
  tibble(model = tag, n = n, site_sd = attr(VarCorr(fit)$site, "stddev")[[1]],
         ci_lo = ci[1, 1], ci_hi = ci[1, 2])
}
one_stage <- function(dd, rhs, tag) {
  f0 <- as.formula(paste("soundscape_appropriateness_zl ~", rhs, "+ (1 | site)"))
  f1 <- as.formula(paste("soundscape_appropriateness_zl ~", rhs, "+ class4 + (1 | site)"))
  lrt <- anova(lmer(f0, data = dd, REML = FALSE), lmer(f1, data = dd, REML = FALSE))
  terms <- broom.mixed::tidy(lmer(f1, data = dd), effects = "fixed") %>%
    filter(startsWith(term, "class4")) %>%
    transmute(model = tag, term, estimate, std.error, p.value)
  list(
    terms = bind_rows(terms, tibble(model = tag, term = "class4_lrt",
                                    estimate = lrt$Chisq[2], std.error = lrt$Df[2],
                                    p.value = lrt$`Pr(>Chisq)`[2])),
    sd = site_sd(lmer(f0, data = dd), tag, nrow(dd)))
}
d_comp <- dp %>% drop_na(soundscape_appropriateness_zl, all_of(paste0(SOURCES, "_zl")))
d_lev  <- d_comp %>% drop_na(laeq_a_zl)
a1 <- one_stage(d_comp, COMP, "composition")
a2 <- one_stage(d_lev, paste(COMP, "+ laeq_a_zl"), "composition_plus_level")
a0 <- site_sd(lmer(soundscape_appropriateness_zl ~ language + (1 | site), data = d_comp),
              "language_only", nrow(d_comp))
write_csv(bind_rows(a1$terms, a2$terms), file.path(OUT, "class_beyond_composition.csv"))
write_csv(bind_rows(a0, a1$sd, a2$sd), file.path(OUT, "site_sd_before_after_composition.csv"))

# ---- B: by-arm site-cluster bootstrap of the class moderations --------------
prep <- function(arm) {
  load_sa_data(arm) %>%
    filter(space_class %in% c("park", "civic_square", "civic_cultural")) %>%
    mutate(class2 = factor(if_else(space_class == "park", "park", "civic"),
                           levels = c("park", "civic"))) %>%
    drop_na(soundscape_appropriateness_zl, all_of(paste0(SOURCES, "_zl")))
}
MODS <- list(
  M1_natural_x_civic = list(rhs = "natural_share_zl * class2",
                            term = "natural_share_zl:class2civic"),
  M2_human_x_civic = list(rhs = paste("human_sounds_zl * class2 + traffic_noise_zl +",
                                      "natural_sounds_zl + other_noise_zl"),
                          term = "human_sounds_zl:class2civic"))
set.seed(20260917)
boot <- map_dfr(c("china", "europe"), function(arm) {
  d <- prep(arm)
  sites <- unique(as.character(d$site))
  imap_dfr(MODS, function(m, tag) {
    f <- as.formula(paste("soundscape_appropriateness_zl ~", m$rhs, "+ site_b"))
    est <- map_dbl(seq_len(1000), function(i) {
      picked <- sample(sites, length(sites), replace = TRUE)
      db <- imap_dfr(picked, ~ d %>% filter(site == .x) %>%
                       mutate(site_b = paste0(.x, "_c", .y)))
      if (n_distinct(db$class2) < 2) return(NA_real_)   # no civic (or park) site drawn
      unname(coef(lm(f, data = db))[m$term])
    })
    tibble(moderation = tag, arm = arm, n_sites = length(sites),
           boot_median = median(est, na.rm = TRUE),
           ci_lo = quantile(est, 0.025, na.rm = TRUE),
           ci_hi = quantile(est, 0.975, na.rm = TRUE),
           n_valid = sum(!is.na(est)))
  })
})
write_csv(boot, file.path(OUT, "arm_moderation_cluster_bootstrap.csv"))

# ---- C: ABNP class model within the European arm ----------------------------
d_ab <- dp %>% filter(region == "Europe", !is.na(isop), !is.na(soundscape_appropriateness)) %>%
  mutate(abnp = as.integer(soundscape_appropriateness >= 4 & isop < 0)) %>%
  droplevels()
m_ab <- glmer(abnp ~ class4 + language + (1 | site), family = binomial, data = d_ab,
              control = glmerControl(optimizer = "bobyqa"))
write_csv(
  broom.mixed::tidy(m_ab, effects = "fixed") %>%
    filter(startsWith(term, "class4")) %>%
    transmute(term, n = nrow(d_ab), estimate, std.error, p.value,
              odds_ratio = exp(estimate), or_lo = exp(estimate - 1.96 * std.error),
              or_hi = exp(estimate + 1.96 * std.error)),
  file.path(OUT, "abnp_class_logit_europe.csv"))

message("Analysis 27 outputs written")
