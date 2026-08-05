# Analysis 04 — the psychoacoustic indicator screen for appropriateness.
# For each indicator in the unified-recompute battery: does it predict SA, and
# does it add anything beyond LAeq? Run china-only and pooled; the screen
# across 9 indicators is a discovery family, so BH/FDR within each
# arm x adjustment family (knowledge/MEMORY.md rule 1). Pooled models use
# within-language z scores plus a language fixed effect and site random
# intercepts; sensitivity drops the implausible Noorderplantsoen LAeq site
# (n = 8, site-mean 28 dB).

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_04_psychoacoustic_dose_response/outcome")

screen_one <- function(d, arm_tag, ind) {
  iz <- paste0(ind, "_zl")
  dd <- d %>% filter(!is.na(.data[[iz]]), !is.na(soundscape_appropriateness_zl))
  base_rhs <- if (arm_tag == "china") "(1 | site)" else "language + (1 | site)"
  f_unadj <- as.formula(paste("soundscape_appropriateness_zl ~", iz, "+", base_rhs))
  f_adj <- as.formula(paste("soundscape_appropriateness_zl ~", iz,
                            "+ age_dec + gender + who5_z +", base_rhs))
  f_beyond <- as.formula(paste("soundscape_appropriateness_zl ~", iz,
                               "+ laeq_a_zl +", base_rhs))
  row <- function(fit, adj_tag, n) {
    tidy_term(fit, iz) %>%
      transmute(arm = arm_tag, indicator = ind, adjustment = adj_tag, n = n,
                estimate, std.error, p.value)
  }
  dd_adj <- drop_na(dd, age_dec, gender, who5_z)
  out <- bind_rows(
    row(lmer(f_unadj, data = dd), "unadjusted", nrow(dd)),
    row(lmer(f_adj, data = dd_adj), "adjusted", nrow(dd_adj))
  )
  if (ind != "laeq_a") {
    dd2 <- dd %>% filter(!is.na(laeq_a_zl))
    out <- bind_rows(out, row(lmer(f_beyond, data = dd2), "beyond_laeq", nrow(dd2)))
  }
  out
}

run_screen <- function(d, arm_tag) {
  map_dfr(ACOUSTIC$var, ~ screen_one(d, arm_tag, .x)) %>%
    group_by(arm, adjustment) %>%
    mutate(q = fdr(p.value)) %>%
    ungroup() %>%
    left_join(ACOUSTIC, by = c("indicator" = "var")) %>%
    arrange(arm, adjustment, q)
}

d_cn <- load_sa_data("china")
d_pool <- load_sa_data("pooled")
d_pool_sens <- d_pool %>% filter(site_key != "EU_038_Noorderplantsoen")

screen <- bind_rows(
  run_screen(d_cn, "china"),
  run_screen(d_pool, "pooled"),
  run_screen(d_pool_sens, "pooled_no_noorderplantsoen")
)
write_csv(screen, file.path(OUT, "sa_indicator_screen.csv"))

# Manipulation check: perceived loudness must track measured level/loudness
mancheck <- map_dfr(list(list(d_cn, "china"), list(d_pool, "pooled")), function(x) {
  d <- x[[1]]; tag <- x[[2]]
  rhs <- if (tag == "china") "(1 | site)" else "language + (1 | site)"
  map_dfr(c("laeq_a", "loudness_n5"), function(ind) {
    iz <- paste0(ind, "_zl")
    dd <- d %>% filter(!is.na(.data[[iz]]), !is.na(perceived_loudness_zl))
    fit <- lmer(as.formula(paste("perceived_loudness_zl ~", iz, "+", rhs)), data = dd)
    tidy_term(fit, iz) %>%
      transmute(arm = tag, indicator = ind, n = nrow(dd), estimate, std.error, p.value)
  })
})
write_csv(mancheck, file.path(OUT, "perceived_loudness_manipulation_check.csv"))

message("Analysis 04 outputs written")
