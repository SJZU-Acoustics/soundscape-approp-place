# Analysis 22 — arm-stratified replication of the H2 moderations. The
# park-vs-civic contrast exists in both arms, so both moderations can be
# estimated within China alone and within Europe alone. If they replicate
# within each arm, H2 is a within-culture regularity, not a China-Europe
# contrast in disguise. Europe is run on its park+civic subset for the clean
# contrast (heritage/transport excluded); the pooled reference is repeated for
# comparison.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_22_arm_stratified_moderations/outcome")

prep <- function(arm) {
  load_sa_data(arm) %>%
    filter(space_class %in% c("park", "civic_square", "civic_cultural")) %>%
    mutate(class2 = factor(if_else(space_class == "park", "park", "civic"),
                           levels = c("park", "civic"))) %>%
    drop_na(soundscape_appropriateness_zl, all_of(paste0(SOURCES, "_zl")))
}

run_arm <- function(d, arm) {
  lang <- if (arm == "china") "" else "+ language"
  f1 <- as.formula(paste(
    "soundscape_appropriateness_zl ~ natural_share_zl * class2", lang, "+ (1 | site)"))
  f2 <- as.formula(paste(
    "soundscape_appropriateness_zl ~ human_sounds_zl * class2 + traffic_noise_zl +",
    "natural_sounds_zl + other_noise_zl", lang, "+ (1 | site)"))
  bind_rows(
    broom.mixed::tidy(lmer(f1, data = d), effects = "fixed") %>%
      filter(term == "natural_share_zl:class2civic") %>%
      transmute(moderation = "M1_natural_x_civic", arm = arm, n = nrow(d),
                n_sites = n_distinct(d$site_key), estimate, std.error, p.value),
    broom.mixed::tidy(lmer(f2, data = d), effects = "fixed") %>%
      filter(term == "human_sounds_zl:class2civic") %>%
      transmute(moderation = "M2_human_x_civic", arm = arm, n = nrow(d),
                n_sites = n_distinct(d$site_key), estimate, std.error, p.value)
  )
}

res <- bind_rows(
  run_arm(prep("china"), "china"),
  run_arm(prep("europe"), "europe"),
  run_arm(prep("pooled"), "pooled_park_civic_subset")
)
write_csv(res, file.path(OUT, "arm_stratified_moderations.csv"))

# Per-arm simple slopes for readability (park and civic separately)
slopes <- map_dfr(c("china", "europe"), function(arm) {
  d <- prep(arm)
  lang <- if (arm == "china") "" else "+ language"
  map_dfr(c("park", "civic"), function(cl) {
    dd <- filter(d, class2 == cl)
    bind_rows(
      tidy_term(lmer(as.formula(paste(
        "soundscape_appropriateness_zl ~ natural_share_zl", lang, "+ (1 | site)")),
        data = dd), "natural_share_zl") %>%
        transmute(arm, class2 = cl, predictor = "natural_share",
                  n = nrow(dd), estimate, std.error, p.value),
      tidy_term(lmer(as.formula(paste(
        "soundscape_appropriateness_zl ~ human_sounds_zl + traffic_noise_zl +",
        "natural_sounds_zl + other_noise_zl", lang, "+ (1 | site)")),
        data = dd), "human_sounds_zl") %>%
        transmute(arm, class2 = cl, predictor = "human_sounds",
                  n = nrow(dd), estimate, std.error, p.value)
    )
  })
})
write_csv(slopes, file.path(OUT, "arm_class_simple_slopes.csv"))
message("Analysis 22 outputs written")
