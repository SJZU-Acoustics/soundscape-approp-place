# Analysis 01 — appropriateness-focused inventory audit.
# Builds the audit tables that sit on top of the clean core produced by
# build_data_inventory.py (reused verbatim from Project 10): arm overview,
# SA distributions by language, site-level profile, SA relation previews, and
# acoustic-battery completeness. No models here; analysis starts at 02.

source("_shared/helpers.R")

AUDIT_DIR <- file.path(PROJECT_DIR,
  "analysis_01_appropriateness_inventory/outcome/audit_tables")

d <- load_sa_data("pooled")

# ---- 1. Arm overview --------------------------------------------------------
battery <- ACOUSTIC$var
arm_overview <- d %>%
  group_by(region) %>%
  summarise(
    n = n(),
    n_sites = n_distinct(site_key),
    languages = paste(sort(unique(language_name)), collapse = "; "),
    sa_nonmissing = sum(!is.na(soundscape_appropriateness)),
    oa_nonmissing = sum(!is.na(overall_soundscape)),
    isop_nonmissing = sum(!is.na(isop)),
    laeq_nonmissing = sum(!is.na(laeq_a)),
    battery_complete = sum(complete.cases(across(all_of(battery)))),
    battery_complete_pct = round(100 * battery_complete / n, 1),
    .groups = "drop"
  )
write_csv(arm_overview, file.path(AUDIT_DIR, "sa_arm_overview.csv"))

# ---- 2. SA distribution by language ----------------------------------------
sa_dist <- d %>%
  filter(!is.na(soundscape_appropriateness)) %>%
  group_by(region, language_name) %>%
  summarise(
    n = n(),
    mean_sa = round(mean(soundscape_appropriateness), 3),
    sd_sa = round(sd(soundscape_appropriateness), 3),
    p1 = round(mean(soundscape_appropriateness == 1), 3),
    p2 = round(mean(soundscape_appropriateness == 2), 3),
    p3 = round(mean(soundscape_appropriateness == 3), 3),
    p4 = round(mean(soundscape_appropriateness == 4), 3),
    p5 = round(mean(soundscape_appropriateness == 5), 3),
    ceiling_rate = p5,
    .groups = "drop"
  )
write_csv(sa_dist, file.path(AUDIT_DIR, "sa_distribution_by_language.csv"))

# ---- 3. Site-level profile --------------------------------------------------
site_profile <- d %>%
  group_by(region, site_key, site_label, space_type, space_class) %>%
  summarise(
    n = n(),
    sa_mean = round(mean(soundscape_appropriateness, na.rm = TRUE), 3),
    oa_mean = round(mean(overall_soundscape, na.rm = TRUE), 3),
    isop_mean = round(mean(isop, na.rm = TRUE), 3),
    loudness_perceived_mean = round(mean(perceived_loudness, na.rm = TRUE), 3),
    laeq_mean = round(mean(laeq_a, na.rm = TRUE), 2),
    n_battery_complete = sum(complete.cases(across(all_of(battery)))),
    .groups = "drop"
  ) %>%
  arrange(region, desc(sa_mean))
write_csv(site_profile, file.path(AUDIT_DIR, "sa_site_profile.csv"))

# ---- 4. SA relation preview (Spearman, per language) ------------------------
rel_one <- function(dd, tag) {
  tibble(
    scope = tag,
    n = sum(complete.cases(dd$soundscape_appropriateness, dd$overall_soundscape)),
    rho_sa_oa = round(cor(dd$soundscape_appropriateness, dd$overall_soundscape,
                          method = "spearman", use = "complete.obs"), 3),
    rho_sa_isop = round(cor(dd$soundscape_appropriateness, dd$isop,
                            method = "spearman", use = "complete.obs"), 3),
    rho_sa_lo = round(cor(dd$soundscape_appropriateness, dd$perceived_loudness,
                          method = "spearman", use = "complete.obs"), 3),
    rho_oa_isop = round(cor(dd$overall_soundscape, dd$isop,
                            method = "spearman", use = "complete.obs"), 3)
  )
}
rel <- bind_rows(
  rel_one(d, "pooled"),
  rel_one(filter(d, region == "China"), "China"),
  rel_one(filter(d, region == "Europe"), "Europe"),
  d %>% group_split(language_name) %>%
    map_dfr(~ rel_one(.x, paste0("language: ", unique(.x$language_name))))
)
write_csv(rel, file.path(AUDIT_DIR, "sa_relations_preview.csv"))

# ---- 5. Acoustic indicator coverage and spread ------------------------------
acoustic_cov <- d %>%
  pivot_longer(all_of(battery), names_to = "var", values_to = "value") %>%
  group_by(region, var) %>%
  summarise(
    n_nonmissing = sum(!is.na(value)),
    pct_nonmissing = round(100 * n_nonmissing / n(), 1),
    mean = round(mean(value, na.rm = TRUE), 3),
    sd = round(sd(value, na.rm = TRUE), 3),
    .groups = "drop"
  ) %>%
  left_join(ACOUSTIC, by = "var") %>%
  arrange(region, family, var)
write_csv(acoustic_cov, file.path(AUDIT_DIR, "acoustic_indicator_coverage.csv"))

# ---- 6. Between-site acoustic variance: the 12- vs 30-site question ---------
site_var <- d %>%
  group_by(region, site_key) %>%
  summarise(across(all_of(battery), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(all_of(battery), names_to = "var", values_to = "site_mean") %>%
  group_by(var) %>%
  summarise(
    sd_china_sites = round(sd(site_mean[startsWith(site_key, "CN")], na.rm = TRUE), 3),
    range_china = round(diff(range(site_mean[startsWith(site_key, "CN")], na.rm = TRUE)), 3),
    sd_all_sites = round(sd(site_mean, na.rm = TRUE), 3),
    range_all = round(diff(range(site_mean, na.rm = TRUE)), 3),
    .groups = "drop"
  )
write_csv(site_var, file.path(AUDIT_DIR, "between_site_acoustic_variance.csv"))

message("Audit tables written to ", AUDIT_DIR)
