# Analysis 05 — "a decibel of natural sound is not a decibel of traffic".
# (1) Does perceived source composition moderate the level -> appropriateness
# mapping (LAeq x natural share / noise load interactions)? (2) Does
# appropriateness weight the four source types differently from overall
# evaluation and ISO pleasantness? (3) Quick space-type moderation of the
# level slope. China-only and pooled variants throughout; pooled models use
# within-language z, language fixed effect, site random intercept.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_05_source_composition/outcome")

variants <- list(china = load_sa_data("china"), pooled = load_sa_data("pooled"))

rhs_for <- function(arm) if (arm == "china") "(1 | site)" else "language + (1 | site)"

# 1. Level x composition interactions on SA
interactions <- imap_dfr(variants, function(d, arm) {
  rhs <- rhs_for(arm)
  map_dfr(c("natural_share", "noise_load", "mech_vs_natural"), function(mod) {
    mz <- paste0(mod, "_zl")
    dd <- d %>% filter(!is.na(laeq_a_zl), !is.na(.data[[mz]]),
                       !is.na(soundscape_appropriateness_zl))
    f <- as.formula(paste("soundscape_appropriateness_zl ~ laeq_a_zl *", mz, "+", rhs))
    fit <- lmer(f, data = dd)
    broom.mixed::tidy(fit, effects = "fixed") %>%
      filter(term %in% c("laeq_a_zl", mz, paste0("laeq_a_zl:", mz))) %>%
      transmute(arm = arm, moderator = mod, n = nrow(dd), term,
                estimate, std.error, p.value)
  })
})
# BH across the 3 interaction terms within each arm (the moderator screen)
interactions <- interactions %>%
  group_by(arm, is_int = grepl(":", term)) %>%
  mutate(q = if_else(is_int, fdr(p.value), NA_real_)) %>%
  ungroup() %>%
  select(-is_int)
write_csv(interactions, file.path(OUT, "level_by_composition_interactions.csv"))

# 2. Source-weight profiles: SA vs OA vs ISO pleasantness on the four sources
src_terms <- paste0(SOURCES, "_zl")
profiles <- imap_dfr(variants, function(d, arm) {
  rhs <- rhs_for(arm)
  map_dfr(c("soundscape_appropriateness_zl", "overall_soundscape_zl", "isop_zl"),
          function(outc) {
    dd <- d %>% drop_na(all_of(c(outc, src_terms)))
    f <- as.formula(paste(outc, "~", paste(src_terms, collapse = " + "), "+", rhs))
    fit <- lmer(f, data = dd)
    broom.mixed::tidy(fit, effects = "fixed") %>%
      filter(term %in% src_terms) %>%
      transmute(arm = arm, outcome = sub("_zl$", "", outc), n = nrow(dd),
                source = sub("_zl$", "", term), estimate, std.error, p.value)
  })
})
write_csv(profiles, file.path(OUT, "source_weight_profiles.csv"))

# 3. Space-type moderation of the level slope on SA
space_mod <- imap_dfr(variants, function(d, arm) {
  rhs <- rhs_for(arm)
  dd <- d %>% filter(!is.na(laeq_a_zl), !is.na(soundscape_appropriateness_zl),
                     !is.na(space_type))
  f <- as.formula(paste(
    "soundscape_appropriateness_zl ~ laeq_a_zl * space_type +", rhs))
  fit <- lmer(f, data = dd)
  broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(term != "(Intercept)", !startsWith(term, "language")) %>%
    transmute(arm = arm, n = nrow(dd), term, estimate, std.error, p.value)
})
write_csv(space_mod, file.path(OUT, "space_type_moderation.csv"))

message("Analysis 05 outputs written")
