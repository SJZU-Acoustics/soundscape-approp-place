# Analysis 14 — the place-identity premium. After composition and level are
# credited, which places are MORE appropriate than their sound predicts?
# Site BLUPs from the full model are the premium; tested against class
# (heritage hypothesis: San Marco-type spaces over-perform). Two model bases:
# composition-only (all 30 sites) and composition+level (29 acoustic sites).

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_14_place_identity_premium/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>% mutate(class4 = CLASS4(space_class))

premium_from <- function(f, dd, tag) {
  fit <- lmer(f, data = dd)
  ranef(fit)$site %>%
    rownames_to_column("site_key") %>%
    rename(premium = `(Intercept)`) %>%
    mutate(model = tag)
}

p1 <- premium_from(
  soundscape_appropriateness_zl ~ natural_share_zl + human_sounds_zl +
    traffic_noise_zl + other_noise_zl + language + (1 | site),
  d %>% drop_na(soundscape_appropriateness_zl, all_of(paste0(SOURCES, "_zl"))) %>%
    mutate(site = site_key),
  "composition_only_30sites")
p2 <- premium_from(
  soundscape_appropriateness_zl ~ natural_share_zl + human_sounds_zl +
    traffic_noise_zl + other_noise_zl + laeq_a_zl + language + (1 | site),
  d %>% drop_na(soundscape_appropriateness_zl, laeq_a_zl,
                all_of(paste0(SOURCES, "_zl"))) %>%
    mutate(site = site_key),
  "composition_plus_level_29sites")

site_meta <- d %>% distinct(site_key, site_label, region, class4)
premiums <- bind_rows(p1, p2) %>%
  left_join(site_meta, by = "site_key") %>%
  arrange(model, desc(premium))
write_csv(premiums, file.path(OUT, "site_premium_rankings.csv"))

# Heritage hypothesis: premium ~ class at site level
class_test <- premiums %>%
  group_by(model) %>%
  group_modify(~ broom::tidy(lm(premium ~ class4, data = .x))) %>%
  ungroup() %>%
  filter(term != "(Intercept)")
write_csv(class_test, file.path(OUT, "premium_by_class_test.csv"))
class_means <- premiums %>%
  group_by(model, class4) %>%
  summarise(n_sites = n(), premium_mean = round(mean(premium), 3),
            premium_sd = round(sd(premium), 3), .groups = "drop")
write_csv(class_means, file.path(OUT, "premium_class_means.csv"))

message("Analysis 14 outputs written")
