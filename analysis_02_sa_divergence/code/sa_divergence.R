# Analysis 02 — does appropriateness (SA) carry information beyond
# pleasantness and overall evaluation? Run in china / pooled / europe variants.
# Three tests: (1) within-site variance — how much of the SA variance among
# respondents of the same site do OA + ISO coords + perceived loudness explain;
# (2) site-level rank divergence between SA and ISO pleasantness, on
# within-language standardised site means (absolute ratings are never compared
# across survey languages); (3) the "appropriate-but-not-pleasant" share by
# space class.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_02_sa_divergence/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

run_variant <- function(arm) {
  d <- load_sa_data(arm) %>%
    filter(!is.na(soundscape_appropriateness), !is.na(isop))

  # 1. Variance explained within sites. Site fixed effects absorb the place
  # level; every step is fitted on the same complete cases. The within-site
  # share of a step is (R2_step - R2_site) / (1 - R2_site), i.e. the proportion
  # of the variance left by the site-only model that the ratings explain.
  dv <- d %>% drop_na(soundscape_appropriateness_zl, overall_soundscape_zl,
                      isop_zl, isoe_zl, perceived_loudness_zl)
  r2 <- function(form) summary(lm(form, data = dv))$r.squared
  within <- function(r2_step, r2_site) (r2_step - r2_site) / (1 - r2_site)
  variance_decomp <- tibble(
    arm = arm,
    n = nrow(dv),
    r2_site_only = r2(soundscape_appropriateness_zl ~ site),
    r2_oa = r2(soundscape_appropriateness_zl ~ overall_soundscape_zl + site),
    r2_oa_iso = r2(soundscape_appropriateness_zl ~ overall_soundscape_zl +
                     isop_zl + isoe_zl + site),
    r2_oa_iso_adj = r2(soundscape_appropriateness_zl ~ overall_soundscape_zl +
                         isop_zl + isoe_zl + perceived_loudness_zl + site)
  ) %>%
    mutate(within_oa = within(r2_oa, r2_site_only),
           within_oa_iso = within(r2_oa_iso, r2_site_only),
           within_oa_iso_adj = within(r2_oa_iso_adj, r2_site_only),
           sa_unexplained_share = 1 - within_oa_iso_adj)

  # 2. Site-level rank divergence: SA rank vs isop rank, on site means of the
  # within-language standardised ratings
  site_rank <- d %>%
    group_by(site_key, site_label, space_type, space_class) %>%
    summarise(n = n(), sa_zl = mean(soundscape_appropriateness_zl),
              isop_zl = mean(isop_zl), oa_zl = mean(overall_soundscape_zl, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(
      arm = arm,
      sa_rank = rank(-sa_zl), isop_rank = rank(-isop_zl),
      rank_shift = isop_rank - sa_rank   # positive = more appropriate than pleasant
    ) %>%
    arrange(desc(abs(rank_shift)))
  site_rank_cor <- tibble(
    arm = arm,
    spearman_site_sa_isop = cor(site_rank$sa_zl, site_rank$isop_zl, method = "spearman"),
    n_sites = nrow(site_rank),
    max_abs_rank_shift = max(abs(site_rank$rank_shift))
  )

  # 3. Appropriate-but-not-pleasant records (SA >= 4 while ISO pleasantness < 0),
  # by the six descriptive space classes and by the four analysis classes
  d_ab <- d %>% mutate(abnp = soundscape_appropriateness >= 4 & isop < 0)
  abnp <- d_ab %>%
    group_by(space_type, space_class) %>%
    summarise(n = n(), share_abnp = round(mean(abnp), 3), .groups = "drop") %>%
    mutate(arm = arm)
  abnp4 <- d_ab %>%
    group_by(class4 = CLASS4(space_class)) %>%
    summarise(n_sites = n_distinct(site_key), n = n(),
              share_abnp = round(mean(abnp), 3), .groups = "drop") %>%
    mutate(arm = arm)

  list(variance = variance_decomp, ranks = site_rank,
       rank_cor = site_rank_cor, abnp = abnp, abnp4 = abnp4)
}

res <- map(c("china", "pooled", "europe"), run_variant)
write_csv(map_dfr(res, "variance"), file.path(OUT, "sa_incremental_variance.csv"))
write_csv(map_dfr(res, "ranks"), file.path(OUT, "site_rank_divergence.csv"))
write_csv(map_dfr(res, "rank_cor"), file.path(OUT, "site_rank_correlation.csv"))
write_csv(map_dfr(res, "abnp"), file.path(OUT, "appropriate_not_pleasant_share.csv"))
write_csv(map_dfr(res, "abnp4"), file.path(OUT, "appropriate_not_pleasant_share_class4.csv"))
message("Analysis 02 outputs written")
