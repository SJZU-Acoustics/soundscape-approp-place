# Analysis 02 — does appropriateness (SA) carry information beyond
# pleasantness and overall evaluation? Run in china / pooled / europe variants.
# Three tests: (1) incremental variance — how much of SA do OA + ISO coords
# leave unexplained, within site; (2) site-level rank divergence between SA and
# ISO pleasantness; (3) the "appropriate-but-not-pleasant" share by space class.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_02_sa_divergence/outcome")

run_variant <- function(arm) {
  d <- load_sa_data(arm) %>%
    filter(!is.na(soundscape_appropriateness), !is.na(isop))

  # 1. Incremental variance within sites (site fixed effects soak up place level)
  r2 <- function(form) summary(lm(form, data = d))$r.squared
  variance_decomp <- tibble(
    arm = arm,
    n = nrow(d),
    r2_site_only = r2(soundscape_appropriateness_zl ~ site),
    r2_oa = r2(soundscape_appropriateness_zl ~ overall_soundscape_zl + site),
    r2_oa_iso = r2(soundscape_appropriateness_zl ~ overall_soundscape_zl +
                     isop_zl + isoe_zl + site),
    r2_oa_iso_adj = r2(soundscape_appropriateness_zl ~ overall_soundscape_zl +
                         isop_zl + isoe_zl + perceived_loudness_zl + site),
    sa_unexplained_share = 1 - r2_oa_iso_adj
  )

  # 2. Site-level rank divergence: SA rank vs isop rank
  site_rank <- d %>%
    group_by(site_key, site_label, space_type, space_class) %>%
    summarise(n = n(), sa = mean(soundscape_appropriateness),
              isop = mean(isop), oa = mean(overall_soundscape),
              .groups = "drop") %>%
    mutate(
      arm = arm,
      sa_rank = rank(-sa), isop_rank = rank(-isop),
      rank_shift = isop_rank - sa_rank   # positive = more appropriate than pleasant
    ) %>%
    arrange(desc(abs(rank_shift)))
  site_rank_cor <- tibble(
    arm = arm,
    spearman_site_sa_isop = cor(site_rank$sa, site_rank$isop, method = "spearman"),
    n_sites = nrow(site_rank),
    max_abs_rank_shift = max(abs(site_rank$rank_shift))
  )

  # 3. Appropriate-but-not-pleasant records (SA >= 4 while ISO pleasantness < 0)
  abnp <- d %>%
    mutate(abnp = soundscape_appropriateness >= 4 & isop < 0) %>%
    group_by(space_type, space_class) %>%
    summarise(n = n(), share_abnp = round(mean(abnp), 3), .groups = "drop") %>%
    mutate(arm = arm)

  list(variance = variance_decomp, ranks = site_rank,
       rank_cor = site_rank_cor, abnp = abnp)
}

res <- map(c("china", "pooled", "europe"), run_variant)
write_csv(map_dfr(res, "variance"), file.path(OUT, "sa_incremental_variance.csv"))
write_csv(map_dfr(res, "ranks"), file.path(OUT, "site_rank_divergence.csv"))
write_csv(map_dfr(res, "rank_cor"), file.path(OUT, "site_rank_correlation.csv"))
write_csv(map_dfr(res, "abnp"), file.path(OUT, "appropriate_not_pleasant_share.csv"))
message("Analysis 02 outputs written")
