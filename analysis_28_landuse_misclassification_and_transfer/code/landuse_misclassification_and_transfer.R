# =============================================================================
# Analysis 28 — Land-use acoustic misclassification, priority-tier turnover,
# and retrospective held-out comparison (LOSO / LOCO) across 29 acoustic sites and 5 cities.
# Supports the Land Use Policy / EIAR / Applied Geography / JEMA framing.
# All cross-site and cross-arm comparisons use within-language standardised
# quantities (*_zl) or within-arm stratified shares per the project README.
# =============================================================================

source("_shared/helpers.R")

OUT_DIR <- file.path(PROJECT_DIR,
  "analysis_28_landuse_misclassification_and_transfer/outcome")
REP_DIR <- file.path(PROJECT_DIR,
  "analysis_28_landuse_misclassification_and_transfer/report")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(REP_DIR, recursive = TRUE, showWarnings = FALSE)

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

SITE_CITY <- c(
  "CN_001_中山广场" = "Shenyang", "CN_002_大东广场" = "Shenyang",
  "CN_003_奥林匹克" = "Shenyang", "CN_004_中山公园" = "Shenyang",
  "CN_005_劝工园" = "Shenyang",   "CN_006_邻里公园" = "Shenyang",
  "CN_007_长白岛森林公园" = "Shenyang", "CN_009_劳动公园" = "Shenyang",
  "CN_010_罗士圈生态公园" = "Shenyang", "CN_011_方塔园" = "Changshu",
  "CN_012_南湖公园" = "Shenyang", "CN_013_北陵公园" = "Shenyang",
  "EU_021_CamdenTown" = "London", "EU_022_CarloV" = "Granada",
  "EU_023_EustonTap" = "London",  "EU_024_MarchmontGarden" = "London",
  "EU_025_PancrasLock" = "London","EU_026_RegentsParkFields" = "London",
  "EU_027_RegentsParkJapan" = "London", "EU_028_RussellSq" = "London",
  "EU_029_StPaulsCross" = "London", "EU_030_StPaulsRow" = "London",
  "EU_031_TateModern" = "London", "EU_032_TorringtonSq" = "London",
  "EU_033_CampoPrincipe" = "Granada", "EU_034_MiradorSanNicolas" = "Granada",
  "EU_035_PlazaBibRambla" = "Granada", "EU_036_MonumentoGaribaldi" = "Venice",
  "EU_037_SanMarco" = "Venice", "EU_038_Noorderplantsoen" = "Groningen"
)

d <- load_sa_data("pooled") %>%
  mutate(
    class4 = factor(CLASS4(space_class), levels = c("park", "civic", "heritage", "transport")),
    city = factor(SITE_CITY[as.character(site_key)])
  )

# =============================================================================
# 1. Respondent-level diagnostic classification by land-use class and arm
# =============================================================================
# We evaluate both:
#   (a) Raw scale quadrants (SA >= 4 vs < 4; ISOP >= 0 vs < 0; LAeq > 65 vs <= 65 dB)
#       reported by arm and pooled, and
#   (b) Within-language standardised quadrants (sa_zl >= 0 vs < 0; isop_zl >= 0 vs < 0;
#       laeq_a_zl > 0 vs <= 0), which are invariant to language scale-origin shifts.

calc_misclass <- function(df, group_label) {
  df_isop <- df %>% filter(!is.na(soundscape_appropriateness), !is.na(isop))
  df_laeq <- df %>% filter(!is.na(soundscape_appropriateness), !is.na(laeq_a))

  tibble(
    stratum = group_label,
    n_total = nrow(df),
    n_isop = nrow(df_isop),
    # Raw scale SA vs ISOP shares
    share_concordant_good_raw = mean(df_isop$soundscape_appropriateness >= 4 & df_isop$isop >= 0),
    share_abnp_raw            = mean(df_isop$soundscape_appropriateness >= 4 & df_isop$isop < 0),
    share_pbna_raw            = mean(df_isop$soundscape_appropriateness <= 3 & df_isop$isop >= 0),
    share_concordant_poor_raw = mean(df_isop$soundscape_appropriateness <= 3 & df_isop$isop < 0),
    # Conditional false-positive rate under ISOP < 0: P(SA >= 4 | ISOP < 0)
    n_isop_neg                = sum(df_isop$isop < 0),
    fpr_isop_neg_raw          = mean(df_isop$soundscape_appropriateness[df_isop$isop < 0] >= 4),
    # Within-language z-score quadrants (sa_zl >= 0 vs isop_zl >= 0)
    share_concordant_good_zl  = mean(df_isop$soundscape_appropriateness_zl >= 0 & df_isop$isop_zl >= 0),
    share_abnp_zl             = mean(df_isop$soundscape_appropriateness_zl >= 0 & df_isop$isop_zl < 0),
    share_pbna_zl             = mean(df_isop$soundscape_appropriateness_zl < 0  & df_isop$isop_zl >= 0),
    share_concordant_poor_zl  = mean(df_isop$soundscape_appropriateness_zl < 0  & df_isop$isop_zl < 0),
    fpr_isop_neg_zl           = mean(df_isop$soundscape_appropriateness_zl[df_isop$isop_zl < 0] >= 0),
    # Decibel threshold misclassification (LAeq > 65 dB and LAeq <= 60 dB)
    n_laeq                    = nrow(df_laeq),
    share_loud_65             = mean(df_laeq$laeq_a > 65),
    share_loud65_but_sa4      = mean(df_laeq$laeq_a > 65 & df_laeq$soundscape_appropriateness >= 4),
    share_loud65_but_sazl_pos = mean(df_laeq$laeq_a > 65 & df_laeq$soundscape_appropriateness_zl >= 0),
    fpr_loud65_sa4            = ifelse(sum(df_laeq$laeq_a > 65) > 0,
                                       mean(df_laeq$soundscape_appropriateness[df_laeq$laeq_a > 65] >= 4), NA_real_),
    fpr_loud65_sazl_pos       = ifelse(sum(df_laeq$laeq_a > 65) > 0,
                                       mean(df_laeq$soundscape_appropriateness_zl[df_laeq$laeq_a > 65] >= 0), NA_real_),
    # Illustrative quiet screen: LAeq <= 60 dB yet SA_zl < 0 (or SA <= 2)
    share_quiet60_but_sazl_neg = mean(df_laeq$laeq_a <= 60 & df_laeq$soundscape_appropriateness_zl < 0),
    n_quiet60 = sum(df_laeq$laeq_a <= 60),
    n_below_average_sa = sum(df_laeq$soundscape_appropriateness_zl < 0),
    n_quiet60_and_below_average_sa = sum(df_laeq$laeq_a <= 60 & df_laeq$soundscape_appropriateness_zl < 0),
    share_quiet60_given_below_average_sa = mean(df_laeq$laeq_a[df_laeq$soundscape_appropriateness_zl < 0] <= 60),
    share_below_average_sa_given_quiet60 = ifelse(sum(df_laeq$laeq_a <= 60) > 0,
                                        mean(df_laeq$soundscape_appropriateness_zl[df_laeq$laeq_a <= 60] < 0), NA_real_)
  )
}

misclass_rows <- bind_rows(
  calc_misclass(d, "Pooled_All"),
  map_dfr(levels(d$class4), ~ calc_misclass(filter(d, class4 == .x), paste0("Pooled_", .x))),
  map_dfr(c("China", "Europe"), function(reg) {
    df_r <- filter(d, region == reg)
    bind_rows(
      calc_misclass(df_r, paste0(reg, "_All")),
      map_dfr(unique(as.character(df_r$class4)),
              ~ calc_misclass(filter(df_r, class4 == .x), paste0(reg, "_", .x)))
    )
  })
)
write_csv(misclass_rows, file.path(OUT_DIR, "landuse_misclassification_summary.csv"))

# =============================================================================
# 2. Site-level priority-tier reclassification across 30 sites
# =============================================================================
# Within-language standardised site means:
#   sa_mean_zl   (higher = more appropriate)
#   isop_mean_zl (higher = more pleasant)
#   quiet_mean_zl = -laeq_a_zl (higher = quieter, so rank 1 = best on all 3)
site_priorities <- function(df) {
 df %>%
  group_by(site_key, region, city, space_class, class4) %>%
  summarise(
    n = n(),
    n_ac = sum(!is.na(laeq_a)),
    sa_mean_zl = mean(soundscape_appropriateness_zl, na.rm = TRUE),
    isop_mean_zl = mean(isop_zl, na.rm = TRUE),
    oa_mean_zl = mean(overall_soundscape_zl, na.rm = TRUE),
    laeq_mean_db = mean(laeq_a, na.rm = TRUE),
    laeq_mean_zl = mean(laeq_a_zl, na.rm = TRUE),
    natural_share_mean = mean(natural_share, na.rm = TRUE),
    human_mean_zl = mean(human_sounds_zl, na.rm = TRUE),
    traffic_mean_zl = mean(traffic_noise_zl, na.rm = TRUE),
    abnp_share = mean(soundscape_appropriateness >= 4 & isop < 0, na.rm = TRUE),
    abnp_zl_share = mean(soundscape_appropriateness_zl >= 0 & isop_zl < 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Rank 1 = highest quality (most appropriate, most pleasant, quietest)
    sa_rank = rank(-sa_mean_zl, ties.method = "first"),
    isop_rank = rank(-isop_mean_zl, ties.method = "first"),
    quiet_rank = rank(laeq_mean_zl, ties.method = "first", na.last = "keep"),
    rank_shift_sa_vs_isop = isop_rank - sa_rank,   # positive = ranks BETTER on SA than ISOP
    rank_shift_sa_vs_quiet = quiet_rank - sa_rank, # positive = ranks BETTER on SA than LAeq
    # Fixed ten-site priority set (ranks 21-30 in the 30-site sample)
    priority_by_sa = sa_rank > n() - 10,
    priority_by_isop = isop_rank > n() - 10,
    priority_by_laeq = quiet_rank > sum(!is.na(quiet_rank)) - 10,
    reclassified_isop_to_sa = case_when(
      priority_by_isop & !priority_by_sa ~ "False_positive_relieved_by_SA",
      !priority_by_isop & priority_by_sa ~ "False_negative_flagged_by_SA",
      priority_by_isop & priority_by_sa  ~ "Concordant_priority",
      TRUE                               ~ "Concordant_non_priority"
    ),
    reclassified_laeq_to_sa = case_when(
      is.na(quiet_rank)                  ~ NA_character_,
      priority_by_laeq & !priority_by_sa ~ "Loud_but_appropriate_relieved",
      !priority_by_laeq & priority_by_sa ~ "Quiet_but_inappropriate_flagged",
      priority_by_laeq & priority_by_sa  ~ "Concordant_priority",
      TRUE                               ~ "Concordant_non_priority"
    )
  ) %>%
  arrange(sa_rank)
}
site_diag <- site_priorities(d)

write_csv(site_diag, file.path(OUT_DIR, "site_priority_reclassification.csv"))

# =============================================================================
# 3. Leave-One-Site-Out (LOSO, 29 folds) and Leave-One-City-Out (LOCO, 5 folds)
#    retrospective comparison on full-sample language scales
# =============================================================================
# Common complete-case panel: SA, ISO coordinates, four sources and six acoustic indicators (n = 3,711).
# Standardisation is performed on the full language sample before folds: retrospective comparisons only.
d_cv <- d %>%
  drop_na(soundscape_appropriateness_zl, isoe_zl, isop_zl,
          natural_share_zl, human_sounds_zl, traffic_noise_zl, other_noise_zl,
          laeq_a_zl, loudness_n5_zl, sharpness_s_zl, roughness_r_zl,
          fluctuation_f_zl, tonality_tc_zl) %>%
  mutate(
    # Two-tier functional land-use grouping (park/heritage vs civic/transport)
    # that is represented in every city training fold (since all 3 transport
    # sites are in London).
    active_urban = as.integer(class4 %in% c("civic", "transport")),
    cn_park = as.integer(region == "China" & class4 == "park")
  ) %>%
  droplevels()

MODELS_LOSO <- list(
  M0_level_only = "laeq_a_zl",
  M1_psychoacoustic_battery = paste(
    "laeq_a_zl + loudness_n5_zl + sharpness_s_zl + roughness_r_zl +",
    "fluctuation_f_zl + tonality_tc_zl"
  ),
  M2_source_composition = paste(
    "natural_share_zl + human_sounds_zl + traffic_noise_zl + other_noise_zl"
  ),
  M3_landuse_x_composition_universal = paste(
    "natural_share_zl * class4 + human_sounds_zl * class4 +",
    "traffic_noise_zl + other_noise_zl"
  ),
  M4_landuse_x_composition_region_calibrated = paste(
    "natural_share_zl * class4 + human_sounds_zl * class4 +",
    "human_sounds_zl * cn_park + traffic_noise_zl + other_noise_zl"
  )
)

MODELS_LOCO <- list(
  M0_level_only = "laeq_a_zl",
  M1_psychoacoustic_battery = paste(
    "laeq_a_zl + loudness_n5_zl + sharpness_s_zl + roughness_r_zl +",
    "fluctuation_f_zl + tonality_tc_zl"
  ),
  M2_source_composition = paste(
    "natural_share_zl + human_sounds_zl + traffic_noise_zl + other_noise_zl"
  ),
  M3_landuse_x_composition_universal = paste(
    "natural_share_zl * active_urban + human_sounds_zl * active_urban +",
    "traffic_noise_zl + other_noise_zl"
  ),
  M4_landuse_x_composition_region_calibrated = paste(
    "natural_share_zl * active_urban + human_sounds_zl * active_urban +",
    "human_sounds_zl * cn_park + traffic_noise_zl + other_noise_zl"
  )
)

eval_oos <- function(df, fold_var, scheme_name, mod_list) {
  folds <- unique(as.character(df[[fold_var]]))
  preds <- imap_dfr(mod_list, function(rhs, m_name) {
    f <- as.formula(paste("soundscape_appropriateness_zl ~", rhs))
    fold_res <- map_dfr(folds, function(fk) {
      trn <- df %>% filter(as.character(.data[[fold_var]]) != fk)
      tst <- df %>% filter(as.character(.data[[fold_var]]) == fk)
      fit <- lm(f, data = trn)
      p_hat <- suppressWarnings(predict(fit, newdata = tst))
      tibble(
        scheme = scheme_name,
        model = m_name,
        fold = fk,
        site_key = as.character(tst$site_key),
        class4 = as.character(tst$class4),
        y = tst$soundscape_appropriateness_zl,
        yhat = p_hat,
        sq_err = (y - yhat)^2
      )
    })
    fold_res
  })
  preds
}

loso_preds <- eval_oos(d_cv, "site_key", "LOSO_29_sites", MODELS_LOSO)
loco_preds <- eval_oos(d_cv, "city", "LOCO_5_cities", MODELS_LOCO)
all_preds <- bind_rows(loso_preds, loco_preds)

# Summarise OOS performance and test fold-level paired differences vs M0 and M2
summarise_cv <- function(pred_df) {
  # Fold-level MSE for paired tests
  fold_mse <- pred_df %>%
    group_by(scheme, model, fold) %>%
    summarise(mse = mean(sq_err), rmse = sqrt(mean(sq_err)), n = n(), .groups = "drop")

  m0_fold <- fold_mse %>% filter(model == "M0_level_only") %>% select(scheme, fold, mse_m0 = mse)
  m2_fold <- fold_mse %>% filter(model == "M2_source_composition") %>% select(scheme, fold, mse_m2 = mse)

  site_agg <- pred_df %>%
    group_by(scheme, model, site_key) %>%
    summarise(y_site = mean(y), yhat_site = mean(yhat), .groups = "drop") %>%
    group_by(scheme, model) %>%
    summarise(
      site_spearman_rho = cor(y_site, yhat_site, method = "spearman"),
      site_pearson_r = cor(y_site, yhat_site, method = "pearson"),
      .groups = "drop"
    )

  pred_df %>%
    group_by(scheme, model) %>%
    summarise(
      n_obs = n(),
      n_folds = n_distinct(fold),
      oos_rmse = sqrt(mean(sq_err)),
      oos_mae = mean(abs(y - yhat)),
      oos_r2 = 1 - sum(sq_err) / sum((y - mean(y))^2),
      oos_pearson_r = cor(y, yhat),
      .groups = "drop"
    ) %>%
    left_join(site_agg, by = c("scheme", "model")) %>%
    rowwise() %>%
    mutate(
      p_vs_m0_wilcox = {
        this_scheme <- scheme; this_model <- model
        cur <- fold_mse %>% filter(.data$scheme == .env$this_scheme, .data$model == .env$this_model) %>%
          left_join(m0_fold, by = c("scheme", "fold"))
        if (.data$model == "M0_level_only") NA_real_
        else wilcox.test(cur$mse, cur$mse_m0, paired = TRUE)$p.value
      },
      p_vs_m2_wilcox = {
        this_scheme <- scheme; this_model <- model
        cur <- fold_mse %>% filter(.data$scheme == .env$this_scheme, .data$model == .env$this_model) %>%
          left_join(m2_fold, by = c("scheme", "fold"))
        if (.data$model == "M2_source_composition") NA_real_
        else wilcox.test(cur$mse, cur$mse_m2, paired = TRUE)$p.value
      }
    ) %>%
    ungroup()
}

cv_summary <- bind_rows(
  summarise_cv(loso_preds),
  summarise_cv(loco_preds)
)
write_csv(cv_summary, file.path(OUT_DIR, "loso_loco_transfer_summary.csv"))

# Also check China <-> Europe cross-continent transfer for M0, M2, M3 (park + civic subset,
# since China has park + civic sites only, n = 3,124 in the common panel)
d_pc <- d_cv %>%
  filter(class4 %in% c("park", "civic")) %>%
  mutate(class2 = factor(as.character(class4), levels = c("park", "civic")))

MODELS_PC <- list(
  M0_level_only = "laeq_a_zl",
  M2_source_composition = "natural_share_zl + human_sounds_zl + traffic_noise_zl + other_noise_zl",
  M3_natural_x_class = "natural_share_zl * class2 + human_sounds_zl + traffic_noise_zl + other_noise_zl",
  M3b_both_x_class = "natural_share_zl * class2 + human_sounds_zl * class2 + traffic_noise_zl + other_noise_zl"
)

cross_continent <- function(d_pc) imap_dfr(MODELS_PC, function(rhs, m_name) {
  f <- as.formula(paste("soundscape_appropriateness_zl ~", rhs))
  map_dfr(c("China_to_Europe", "Europe_to_China"), function(dir_tag) {
    trn <- if (dir_tag == "China_to_Europe") filter(d_pc, region == "China") else filter(d_pc, region == "Europe")
    tst <- if (dir_tag == "China_to_Europe") filter(d_pc, region == "Europe") else filter(d_pc, region == "China")
    fit <- lm(f, data = trn)
    yhat <- predict(fit, newdata = tst)
    sq <- (tst$soundscape_appropriateness_zl - yhat)^2
    tibble(
      direction = dir_tag,
      model = m_name,
      n_train = nrow(trn),
      n_test = nrow(tst),
      oos_rmse = sqrt(mean(sq)),
      oos_r2 = 1 - sum(sq) / sum((tst$soundscape_appropriateness_zl - mean(tst$soundscape_appropriateness_zl))^2),
      oos_r = cor(tst$soundscape_appropriateness_zl, yhat)
    )
  })
})
cross_arm <- cross_continent(d_pc)
write_csv(cross_arm, file.path(OUT_DIR, "cross_continent_transfer_park_civic.csv"))

message("Analysis 28 complete. Key summaries:")
print(misclass_rows %>% select(stratum, n_isop, share_abnp_raw, fpr_isop_neg_raw, share_abnp_zl, fpr_loud65_sa4, share_below_average_sa_given_quiet60))
print(site_diag %>% count(class4, reclassified_isop_to_sa))
print(site_diag %>% count(class4, reclassified_laeq_to_sa))
print(cv_summary %>% select(scheme, model, oos_rmse, oos_r2, site_spearman_rho, p_vs_m0_wilcox, p_vs_m2_wilcox))
print(cross_arm)

# Level-versus-SA priority comparison uses the 29 sites with valid acoustics.
# Survey-only SA-versus-pleasantness ranks retain all 30 sites.
write_csv(site_priorities(filter(d, as.character(site_key) %in% unique(d_cv$site_key))),
          file.path(OUT_DIR, "site_priority_acoustic_subset.csv"))
write_csv(mutate(all_preds, sample = "acoustic_valid") %>%
  group_by(sample, scheme, model, fold) %>% summarise(n = n(), mse = mean(sq_err), .groups = "drop"),
  file.path(OUT_DIR, "fold_prediction_errors.csv"))
stopifnot(nrow(d_cv) == 3711, all(cv_summary$n_folds %in% c(5, 29)),
          sum(site_diag$priority_by_sa) == 10,
          is.na(site_diag$quiet_rank[site_diag$site_key == "EU_038_Noorderplantsoen"]))
