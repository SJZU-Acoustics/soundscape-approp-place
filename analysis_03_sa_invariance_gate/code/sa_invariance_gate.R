# Analysis 03 — the SA cross-language gate. SATP validated the 8 circumplex
# attributes, not the appropriateness item, so before any pooled (with-Europe)
# design the SA item must show comparable behaviour across survey languages.
# Three checks per language: (1) the SA ~ 8-adjective regression profile and
# its Tucker congruence across languages; (2) the SA ~ ISO-coordinate slopes;
# (3) item-distribution health (spread, ceiling). Italian (n = 70) is reported
# but flagged as too small to gate on.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_03_sa_invariance_gate/outcome")

d <- load_sa_data("pooled")
langs <- c("普通话", "eng", "spa", "ita")

# 1. SA ~ adjectives profile per language (within-language z everywhere)
adj_terms <- paste0(ADJECTIVES, "_zl")
profiles <- map_dfr(langs, function(lg) {
  dd <- filter(d, language_name == lg)
  fit <- lm(reformulate(adj_terms, "soundscape_appropriateness_zl"), data = dd)
  broom::tidy(fit) %>%
    filter(term != "(Intercept)") %>%
    transmute(language = lg, n = nrow(dd), term = sub("_zl$", "", term),
              estimate, std.error, p.value)
})
write_csv(profiles, file.path(OUT, "sa_adjective_profiles_by_language.csv"))

# Tucker congruence between language coefficient profiles
prof_mat <- profiles %>%
  select(language, term, estimate) %>%
  pivot_wider(names_from = language, values_from = estimate) %>%
  column_to_rownames("term") %>%
  as.matrix()
phi <- function(x, y) sum(x * y) / sqrt(sum(x^2) * sum(y^2))
pairs <- combn(colnames(prof_mat), 2, simplify = FALSE)
congruence <- map_dfr(pairs, ~ tibble(
  lang_a = .x[1], lang_b = .x[2],
  tucker_phi = round(phi(prof_mat[, .x[1]], prof_mat[, .x[2]]), 3),
  pearson_r = round(cor(prof_mat[, .x[1]], prof_mat[, .x[2]]), 3)
))
write_csv(congruence, file.path(OUT, "sa_profile_congruence.csv"))

# 2. SA ~ ISO coordinate slopes per language (site fixed effects)
slopes <- map_dfr(langs, function(lg) {
  dd <- filter(d, language_name == lg)
  fit <- lm(soundscape_appropriateness_zl ~ isop_zl + isoe_zl + site, data = dd)
  broom::tidy(fit) %>%
    filter(term %in% c("isop_zl", "isoe_zl")) %>%
    transmute(language = lg, n = nrow(dd), term, estimate, std.error, p.value)
})
write_csv(slopes, file.path(OUT, "sa_iso_slopes_by_language.csv"))

# 3. Distribution health (re-derived here so the gate file stands alone)
health <- d %>%
  filter(!is.na(soundscape_appropriateness)) %>%
  group_by(language_name) %>%
  summarise(
    n = n(),
    mean = round(mean(soundscape_appropriateness), 3),
    sd = round(sd(soundscape_appropriateness), 3),
    ceiling = round(mean(soundscape_appropriateness == 5), 3),
    floor = round(mean(soundscape_appropriateness == 1), 3),
    .groups = "drop"
  )
write_csv(health, file.path(OUT, "sa_distribution_health.csv"))

message("Analysis 03 outputs written")
