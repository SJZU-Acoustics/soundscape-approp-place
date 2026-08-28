# =============================================================================
# tables.R -- Main Tables 1-2 and all SI tables for Project 14, written as
# bare booktabs `tabular` bodies into output/ (wrapped with captions in the
# main and SI .tex). Every estimate is read from the vetted exploration
# outcome CSVs; the only computation done here is descriptive aggregation of
# the clean data for the sample tables (same pipeline as the analyses, via
# exploration/_shared/helpers.R).
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))
source(file.path(EXPLORE, "_shared/helpers.R"))

# ---- Formatting helpers --------------------------------------------------------
fp  <- function(p) ifelse(p < 0.001, "$<$0.001", sprintf("%.3f", p))
f3  <- function(x) sprintf("$%.3f$", x)   # math mode for proper minus signs
f2  <- function(x) sprintf("$%.2f$", x)
f1  <- function(x) sprintf("%.1f", x)
eci <- function(est, lo, hi) sprintf("%s [%s, %s]", f3(est), f3(lo), f3(hi))
ese <- function(est, se) eci(est, ci_lo(est, se), ci_hi(est, se))

wtab <- function(lines, file) {
  writeLines(lines, file.path(OUT_DIR, file))
  message("  wrote ", file)
}
rrow <- function(...) paste(c(...), collapse = " & ")
endr <- function(x) paste0(x, " \\\\")

CLASS_TEX <- c(park = "Park", civic = "Civic", heritage = "Heritage",
               transport = "Transport")

# ---- Load clean data (descriptives only) -----------------------------------------
d <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4_FROM_SPACE[as.character(space_class)],
                         levels = CLASS_LEVELS))

# =============================================================================
# Main Table 1 -- sample overview by arm x space class
# =============================================================================
t1 <- d %>%
  group_by(region, class4) %>%
  summarise(
    n_sites = n_distinct(site_key),
    n = n(),
    n_ac = sum(!is.na(laeq_a)),
    sa_m = mean(soundscape_appropriateness, na.rm = TRUE),
    sa_sd = sd(soundscape_appropriateness, na.rm = TRUE),
    ns_m = mean(natural_share, na.rm = TRUE),
    laeq_m = mean(laeq_a, na.rm = TRUE),
    laeq_sd = sd(laeq_a, na.rm = TRUE), .groups = "drop")

t1_tot <- d %>%
  summarise(region = factor("China"), class4 = factor("park"),
            n_sites = n_distinct(site_key), n = n(),
            n_ac = sum(!is.na(laeq_a)),
            sa_m = mean(soundscape_appropriateness, na.rm = TRUE),
            sa_sd = sd(soundscape_appropriateness, na.rm = TRUE),
            ns_m = mean(natural_share, na.rm = TRUE),
            laeq_m = mean(laeq_a, na.rm = TRUE),
            laeq_sd = sd(laeq_a, na.rm = TRUE))

t1_row <- function(r, label) {
  endr(rrow(label, r$n_sites, comma(r$n),
            sprintf("%s (%.1f)", comma(r$n_ac), 100 * r$n_ac / r$n),
            sprintf("%s (%s)", f2(r$sa_m), f2(r$sa_sd)),
            f2(r$ns_m),
            sprintf("%s (%s)", f1(r$laeq_m), f1(r$laeq_sd))))
}

lines <- c(
  "\\begin{tabular}{ll rrrrrr}",
  "\\toprule",
  endr(rrow("Arm", "\\makecell[l]{Space\\\\class}", "Sites", "$n$",
            "\\makecell[c]{Acoustic\\\\$n$ (\\%)}",
            "\\makecell[c]{SA\\\\mean (SD)}",
            "\\makecell[c]{Natural\\\\share}",
            "\\makecell[c]{$L_\\mathrm{Aeq}$ dB\\\\mean (SD)}")),
  "\\midrule")
for (arm in c("China", "Europe")) {
  sub <- filter(t1, region == arm)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lab1 <- ifelse(k == 1, arm, "")
    lines <- c(lines, sub("^([^&]*) &", paste0(lab1, " &"),
                          t1_row(r, paste0(" & ", CLASS_TEX[as.character(r$class4)]))))
  }
}
lines <- c(lines, "\\midrule",
           t1_row(t1_tot, "Total & "),
           "\\bottomrule", "\\end{tabular}")
wtab(lines, "table1_sample.tex")

# =============================================================================
# Main Table 2 -- headline estimates
# =============================================================================
g <- function(path, ...) read_csv(odir(path, ...), show_col_types = FALSE)

t2_total  <- g("analysis_25_loudness_conditioning", "composition_lo_conditioning.csv") %>%
  filter(model == "total")
t2_base   <- g("analysis_09_person_covariate_robustness", "headline_covariate_ladder.csv") %>%
  filter(model == "base", term == "natural_share_zl")
t2_mun    <- g("analysis_18_mundlak_and_cluster_structure", "mundlak_decomposition.csv") %>%
  filter(term == "ns_within")
la_total  <- g("analysis_04_psychoacoustic_dose_response", "sa_indicator_screen.csv") %>%
  filter(arm == "pooled", indicator == "laeq_a", adjustment == "unadjusted")
la_within <- g("analysis_07_sharpness_mechanism", "sharpness_mundlak_decomposition.csv") %>%
  filter(term == "laeq_within")
m_arm     <- g("analysis_22_arm_stratified_moderations", "arm_stratified_moderations.csv")
abnp_or   <- g("analysis_06_space_class_grain", "abnp_class_logit.csv") %>%
  filter(term == "class4transport")

m1c <- filter(m_arm, moderation == "M1_natural_x_civic", arm == "china")
m1e <- filter(m_arm, moderation == "M1_natural_x_civic", arm == "europe")
m2c <- filter(m_arm, moderation == "M2_human_x_civic", arm == "china")
m2e <- filter(m_arm, moderation == "M2_human_x_civic", arm == "europe")

lines <- c(
  "\\begin{tabular}{llll}",
  "\\toprule",
  endr(rrow("Estimand", "Model", "Estimate [95\\% CI]", "$p$")),
  "\\midrule",
  endr(rrow("Natural share $\\rightarrow$ SA", "Total (site RE)",
            ese(t2_total$estimate, t2_total$std.error), fp(t2_total$p.value))),
  endr(rrow("", "Level-adjusted base",
            ese(t2_base$estimate, t2_base$std.error), fp(t2_base$p.value))),
  endr(rrow("", "Within site (Mundlak)",
            ese(t2_mun$estimate, t2_mun$std.error), fp(t2_mun$p.value))),
  "\\addlinespace",
  endr(rrow("$L_\\mathrm{Aeq}$ $\\rightarrow$ SA",
            sprintf("Total ($q$ = %.3f)", la_total$q),
            ese(la_total$estimate, la_total$std.error), fp(la_total$p.value))),
  endr(rrow("", "Within site (Mundlak)",
            ese(la_within$estimate, la_within$std.error), fp(la_within$p.value))),
  "\\addlinespace",
  endr(rrow("Natural $\\times$ civic (vs park)", "China",
            ese(m1c$estimate, m1c$std.error), fp(m1c$p.value))),
  endr(rrow("", "Europe",
            ese(m1e$estimate, m1e$std.error), fp(m1e$p.value))),
  endr(rrow("Human $\\times$ civic (vs park)", "China",
            ese(m2c$estimate, m2c$std.error), fp(m2c$p.value))),
  endr(rrow("", "Europe",
            ese(m2e$estimate, m2e$std.error), fp(m2e$p.value))),
  "\\addlinespace",
  endr(rrow("\\makecell[l]{Appropriate-but-not-pleasant,\\\\transport (vs park)}", "Logistic, OR",
            sprintf("%s [%s, %s]", f2(abnp_or$odds_ratio),
                    f2(exp(abnp_or$estimate - 1.96 * abnp_or$std.error)),
                    f2(exp(abnp_or$estimate + 1.96 * abnp_or$std.error))),
            fp(abnp_or$p.value))),
  "\\bottomrule", "\\end{tabular}")
wtab(lines, "table2_headline.tex")

# =============================================================================
# SI: site inventory
# =============================================================================
prof <- g("analysis_01_appropriateness_inventory",
          file.path("audit_tables", "sa_site_profile.csv")) %>%
  label_sites() %>%
  mutate(class4 = CLASS4_FROM_SPACE[space_class],
         class4 = factor(class4, levels = CLASS_LEVELS)) %>%
  arrange(region, class4, desc(n))

lines <- c(
  "\\begin{tabular}{llll rrrr}",
  "\\toprule",
  endr(rrow("Site", "City", "Class", "Arm", "$n$", "Acoustic $n$",
            "SA mean", "$L_\\mathrm{Aeq}$ dB")),
  "\\midrule")
for (k in seq_len(nrow(prof))) {
  r <- prof[k, ]
  lines <- c(lines, endr(rrow(
    r$site_en, r$site_city, CLASS_TEX[as.character(r$class4)], r$region,
    r$n, r$n_battery_complete, f2(r$sa_mean),
    ifelse(is.na(r$laeq_mean), "--", f1(r$laeq_mean)))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_sites.tex")

# =============================================================================
# SI: language gate (distributions, slopes, congruence)
# =============================================================================
dist <- g("analysis_03_sa_invariance_gate", "sa_distribution_health.csv")
slp  <- g("analysis_03_sa_invariance_gate", "sa_iso_slopes_by_language.csv") %>%
  pivot_wider(names_from = term, values_from = c(estimate, std.error, p.value))
phi  <- g("analysis_03_sa_invariance_gate", "sa_profile_congruence.csv")
LANG <- c("普通话" = "Mandarin", eng = "English", spa = "Spanish", ita = "Italian")

lines <- c(
  "\\begin{tabular}{l rrrrll}",
  "\\toprule",
  endr(rrow("Language", "$n$", "\\makecell[c]{SA\\\\mean (SD)}",
            "\\makecell[c]{Ceiling\\\\\\%}", "\\makecell[c]{Floor\\\\\\%}",
            "\\makecell[l]{SA $\\sim$ ISO-P\\\\slope (SE)}",
            "\\makecell[l]{SA $\\sim$ ISO-E\\\\slope (SE)}")),
  "\\midrule")
for (k in seq_len(nrow(dist))) {
  r <- dist[k, ]; s <- slp[slp$language == ifelse(r$language_name == "eng", "eng",
                                                  ifelse(r$language_name == "ita", "ita",
                                                         ifelse(r$language_name == "spa", "spa", "普通话"))), ]
  lines <- c(lines, endr(rrow(
    LANG[r$language_name], r$n, sprintf("%s (%s)", f2(r$mean), f2(r$sd)),
    f1(100 * r$ceiling), f1(100 * r$floor),
    sprintf("%s (%s)", f3(s$estimate_isop_zl), f3(s$std.error_isop_zl)),
    sprintf("%s (%s)", f3(s$estimate_isoe_zl), f3(s$std.error_isoe_zl)))))
}
lines <- c(lines, "\\midrule",
  endr(rrow("\\multicolumn{7}{l}{Adjective-profile congruence (Tucker $\\varphi$ / Pearson $r$):}")))
for (k in seq_len(nrow(phi))) {
  r <- phi[k, ]
  lines <- c(lines, endr(rrow(
    sprintf("\\multicolumn{7}{l}{\\quad %s--%s: $\\varphi$ = %s, $r$ = %s}",
            LANG[r$lang_a], LANG[r$lang_b], f2(r$tucker_phi), f2(r$pearson_r)))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_language.tex")

# =============================================================================
# SI: psychoacoustic screen (pooled, three adjustments)
# =============================================================================
scr <- g("analysis_04_psychoacoustic_dose_response", "sa_indicator_screen.csv") %>%
  filter(arm == "pooled") %>%
  mutate(adjustment = factor(adjustment,
                             levels = c("unadjusted", "adjusted", "beyond_laeq")))

ADJ_TEX <- c(unadjusted = "Unadjusted", adjusted = "Covariate-adjusted",
             beyond_laeq = "Beyond $L_\\mathrm{Aeq}$ (level held)")
lines <- c(
  "\\begin{tabular}{ll rrrr}",
  "\\toprule",
  endr(rrow("Specification", "Indicator", "$n$", "Estimate (SE)", "$p$", "$q$")),
  "\\midrule")
for (a in levels(scr$adjustment)) {
  sub <- scr %>% filter(adjustment == a) %>% arrange(p.value)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lines <- c(lines, endr(rrow(
      ifelse(k == 1, ADJ_TEX[a], ""), r$label, r$n,
      sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
      fp(r$p.value), fp(r$q))))
  }
  if (a != "beyond_laeq") lines <- c(lines, "\\addlinespace")
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_screen.tex")

# =============================================================================
# SI: source-weight profiles (SA / OA / ISO-P)
# =============================================================================
sw <- g("analysis_05_source_composition", "source_weight_profiles.csv") %>%
  filter(arm == "pooled") %>%
  mutate(outcome = factor(OUTCOME_LABELS[outcome],
                          levels = unname(OUTCOME_LABELS)),
         source = factor(source, levels = SOURCE_LEVELS))

lines <- c(
  "\\begin{tabular}{ll rrr}",
  "\\toprule",
  endr(rrow("Outcome", "Source", "Estimate (SE)", "$p$", "")),
  "\\midrule")
for (oc in levels(sw$outcome)) {
  sub <- sw %>% filter(outcome == oc) %>% arrange(source)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lines <- c(lines, endr(rrow(
      ifelse(k == 1, oc, ""), SOURCE_LABELS[as.character(r$source)],
      sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)), fp(r$p.value), "")))
  }
  if (oc != levels(sw$outcome)[nlevels(sw$outcome)]) lines <- c(lines, "\\addlinespace")
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_sources.tex")

# =============================================================================
# SI: class slopes, interactions and adjusted class means
# =============================================================================
nat_tr <- g("analysis_06_space_class_grain", "composition_slope_by_class_emtrends.csv")
lev_tr <- g("analysis_06_space_class_grain", "level_slope_by_class_emtrends.csv")
hum_tr <- g("analysis_12_human_forgiveness_by_place", "human_slope_by_class_emtrends.csv") %>%
  filter(outcome == "soundscape_appropriateness")
nat_ix <- g("analysis_06_space_class_grain", "composition_by_class_interactions.csv")
lev_ix <- g("analysis_06_space_class_grain", "level_slope_by_class_interactions.csv")
hum_ix <- g("analysis_12_human_forgiveness_by_place", "human_by_class_interactions.csv") %>%
  filter(outcome == "soundscape_appropriateness")
emm    <- g("analysis_06_space_class_grain", "sa_class_emmeans.csv")

slope_block <- function(tr, est_col, label) {
  out <- c(endr(sprintf("\\multicolumn{4}{l}{%s}", label)))
  for (k in seq_len(nrow(tr))) {
    r <- tr[k, ]
    lo <- if ("asymp.LCL" %in% names(r) && !is.na(r$asymp.LCL)) r$asymp.LCL else r$lower.CL
    hi <- if ("asymp.UCL" %in% names(r) && !is.na(r$asymp.UCL)) r$asymp.UCL else r$upper.CL
    out <- c(out, endr(rrow(paste0("\\quad ", CLASS_TEX[r$class4]),
                            eci(r[[est_col]], lo, hi), "", "")))
  }
  out
}
ix_block <- function(ix, label) {
  out <- c(endr(sprintf("\\multicolumn{4}{l}{%s}", label)))
  for (k in seq_len(nrow(ix))) {
    r <- ix[k, ]
    cls <- sub(".*class4", "", r$term)
    out <- c(out, endr(rrow(paste0("\\quad $\\times$ ", CLASS_TEX[cls], " (vs park)"),
                            sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                            fp(r$p.value),
                            ifelse("q" %in% names(r), fp(r$q), ""))))
  }
  out
}

lines <- c(
  "\\begin{tabular}{l lll}",
  "\\toprule",
  endr(rrow("Term", "Estimate [95\\% CI] / (SE)", "$p$", "$q$")),
  "\\midrule",
  slope_block(nat_tr, "natural_share_zl.trend", "Natural-share slope by class"),
  ix_block(nat_ix, "Natural share $\\times$ class interaction"),
  "\\addlinespace",
  slope_block(lev_tr, "laeq_a_zl.trend", "$L_\\mathrm{Aeq}$ slope by class"),
  ix_block(lev_ix, "$L_\\mathrm{Aeq}$ $\\times$ class interaction"),
  "\\addlinespace",
  slope_block(hum_tr, "human_sounds_zl.trend", "Human-sound slope by class"),
  ix_block(hum_ix, "Human sounds $\\times$ class interaction"),
  "\\addlinespace",
  endr("\\multicolumn{4}{l}{Adjusted SA class means (within-language SD units)}"))
for (k in seq_len(nrow(emm))) {
  r <- emm[k, ]
  lines <- c(lines, endr(rrow(paste0("\\quad ", CLASS_TEX[r$class4]),
                              eci(r$emmean, r$asymp.LCL, r$asymp.UCL), "", "")))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_class_slopes.tex")

# =============================================================================
# SI: arm-stratified moderations and simple slopes
# =============================================================================
mods <- g("analysis_22_arm_stratified_moderations", "arm_stratified_moderations.csv")
sls  <- g("analysis_22_arm_stratified_moderations", "arm_class_simple_slopes.csv")
ARM_TEX <- c(china = "China", europe = "Europe",
             pooled_park_civic_subset = "Pooled subset")
MOD_TEX <- c(M1_natural_x_civic = "Natural share $\\times$ civic (vs park)",
             M2_human_x_civic = "Human sounds $\\times$ civic (vs park)")

lines <- c(
  "\\begin{tabular}{ll rrrr}",
  "\\toprule",
  endr(rrow("Moderation", "Arm", "$n$ (sites)", "Estimate (SE)", "$p$", "")),
  "\\midrule")
for (m in names(MOD_TEX)) {
  sub <- filter(mods, moderation == m)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lines <- c(lines, endr(rrow(
      ifelse(k == 1, MOD_TEX[m], ""), ARM_TEX[r$arm],
      sprintf("%s (%d)", comma(r$n), r$n_sites),
      sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)), fp(r$p.value), "")))
  }
  lines <- c(lines, "\\addlinespace")
}
lines <- c(lines, endr("\\multicolumn{6}{l}{Simple slopes (park / civic, by arm)}"))
for (k in seq_len(nrow(sls))) {
  r <- sls[k, ]
  lines <- c(lines, endr(rrow(
    sprintf("\\quad %s, %s", SOURCE_LABELS[paste0(sub("_sounds|_share", "", r$predictor),
            ifelse(r$predictor == "natural_share", "_sounds", "_sounds"))] %>%
              {ifelse(r$predictor == "natural_share", "Natural share", "Human sounds")},
            CLASS_TEX[r$class2]),
    ARM_TEX[r$arm], comma(r$n),
    sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)), fp(r$p.value), "")))
}
ctr <- g("analysis_26_post_review_checks", "arm_contrasts.csv")
her <- g("analysis_26_post_review_checks", "heritage_dissociation_test.csv") %>%
  filter(outcome == "SA_minus_ISOP")
CTR_TEX <- c(human_park_slope = "Human-sound park slope",
             human_x_civic_interaction = "Human $\\times$ civic moderation",
             natural_park_slope = "Natural-share park slope",
             natural_x_civic_interaction = "Natural $\\times$ civic moderation")
lines <- c(lines, "\\addlinespace",
  endr("\\multicolumn{6}{l}{China-minus-Europe contrasts (Wald; sensitivity analyses, uncorrected $p$)}"))
for (q in names(CTR_TEX)) {
  r <- filter(ctr, quantity == q)
  lines <- c(lines, endr(rrow(paste0("\\quad ", CTR_TEX[q]), "", "",
    sprintf("%s (%s)", f3(r$delta), f3(r$se)), fp(r$p), "")))
}
lines <- c(lines, "\\addlinespace",
  endr("\\multicolumn{6}{l}{Heritage paired-outcome test (human sound on SA $-$ ISOP; sensitivity analysis)}"),
  endr(rrow("\\quad SA $-$ ISOP difference", "Europe",
    sprintf("%s (%d)", comma(her$n), her$n_sites),
    sprintf("%s (%s)", f3(her$estimate), f3(her$std.error)), fp(her$p.value), "")))
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_arm_moderations.tex")

# =============================================================================
# SI: person generality (moderation screen + strata slopes)
# =============================================================================
ps <- g("analysis_23_person_generality", "person_moderation_screen.csv")
st <- g("analysis_23_person_generality", "composition_slope_by_person_strata.csv")
MODR_TEX <- c(age_dec = "Age (per decade)", who5_z = "WHO-5 (per SD)",
              gender = "Gender (male vs female)")
STRATA_TEX <- c(age_25 = "Age 25", age_45 = "Age 45", age_65 = "Age 65",
                who5_HW = "Higher wellbeing", who5_LW = "Lower wellbeing",
                gender_Female = "Female", gender_Male = "Male")

lines <- c(
  "\\begin{tabular}{l rrrr}",
  "\\toprule",
  endr(rrow("Moderator (natural share $\\times$ \\ldots)", "$n$",
            "Interaction (SE)", "$p$", "$q$")),
  "\\midrule")
for (k in seq_len(nrow(ps))) {
  r <- ps[k, ]
  lines <- c(lines, endr(rrow(MODR_TEX[r$moderator], comma(r$n),
                              sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                              fp(r$p.value), fp(r$q))))
}
lines <- c(lines, "\\addlinespace",
           endr("\\multicolumn{5}{l}{Natural-share slope by stratum [95\\% CI]}"))
for (k in seq_len(nrow(st))) {
  r <- st[k, ]
  lines <- c(lines, endr(rrow(paste0("\\quad ", STRATA_TEX[r$display]),
                              "", eci(r$natural_share_zl.trend, r$asymp.LCL, r$asymp.UCL),
                              "", "")))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_person.tex")

# =============================================================================
# SI: city replication (including Groningen)
# =============================================================================
city <- g("analysis_24_city_replication", "city_replication_forest.csv")
lines <- c(
  "\\begin{tabular}{l rrrr}",
  "\\toprule",
  endr(rrow("City", "Sites", "$n$", "Natural-share slope [95\\% CI]", "$p$")),
  "\\midrule")
for (k in seq_len(nrow(city))) {
  r <- city[k, ]
  lines <- c(lines, endr(rrow(
    paste0(r$city, ifelse(r$single_site_display_only, "$^{\\dagger}$", "")),
    r$n_sites, comma(r$n), eci(r$estimate, r$ci_lo, r$ci_hi), fp(r$p.value))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_city.tex")

# =============================================================================
# SI: T2 robustness battery
# =============================================================================
rb <- list(
  c("Base model (site random effects)", "analysis_09 ladder"),
  NULL)
lad  <- g("analysis_09_person_covariate_robustness", "headline_covariate_ladder.csv") %>%
  filter(term == "natural_share_zl")
ipw  <- g("analysis_09_person_covariate_robustness", "headline_ipw_comparison.csv") %>%
  filter(term == "natural_share_zl")
ovl  <- g("analysis_10_ordinal_and_site_robustness", "ordinal_vs_linear.csv") %>%
  filter(term == "natural_share_zl")
eqw  <- g("analysis_10_ordinal_and_site_robustness", "equal_site_weight.csv") %>%
  filter(term == "natural_share_zl")
jnt  <- g("analysis_26_post_review_checks", "joint_model_complete_cases.csv")
mun  <- g("analysis_18_mundlak_and_cluster_structure", "mundlak_decomposition.csv") %>%
  filter(term == "ns_within")
sty  <- g("analysis_17_response_style_battery", "response_style_battery.csv") %>%
  filter(term %in% c("natural_ips_zl", "natural_share_zl"),
         check != "interaction_styleproof")
bt1  <- g("analysis_10_ordinal_and_site_robustness", "bootstrap_1000_ci.csv") %>%
  filter(term == "natural_share_zl")
bt2  <- g("analysis_18_mundlak_and_cluster_structure", "site_cluster_bootstrap.csv") %>%
  filter(term == "natural_share_zl")
loso <- g("analysis_10_ordinal_and_site_robustness", "loso_summary.csv") %>%
  filter(term == "natural_share_zl")

row4 <- function(label, est, se, p) endr(rrow(label,
  sprintf("%s (%s)", f3(est), f3(se)), fp(p), ""))

lines <- c(
  "\\begin{tabular}{l lll}",
  "\\toprule",
  endr(rrow("Check", "Estimate (SE) / interval", "$p$", "")),
  "\\midrule",
  row4("Base model (site random effects)",
       lad$estimate[lad$model == "base"], lad$std.error[lad$model == "base"],
       lad$p.value[lad$model == "base"]),
  row4("Plus demographics", lad$estimate[lad$model == "plus_demo"],
       lad$std.error[lad$model == "plus_demo"], lad$p.value[lad$model == "plus_demo"]),
  row4("Plus education", lad$estimate[lad$model == "plus_education"],
       lad$std.error[lad$model == "plus_education"], lad$p.value[lad$model == "plus_education"]),
  row4("Complete-case (IPW-eligible subset)",
       ipw$estimate[ipw$model == "complete_case_same_subset"],
       ipw$std.error[ipw$model == "complete_case_same_subset"],
       ipw$p.value[ipw$model == "complete_case_same_subset"]),
  row4("Inverse-probability weighted", ipw$estimate[ipw$model == "ipw_weighted"],
       ipw$std.error[ipw$model == "ipw_weighted"], ipw$p.value[ipw$model == "ipw_weighted"]),
  "\\addlinespace",
  row4("Site fixed effects", ovl$estimate[ovl$model == "lm_siteFE"],
       ovl$std.error[ovl$model == "lm_siteFE"], ovl$p.value[ovl$model == "lm_siteFE"]),
  row4("Ordinal (proportional odds, logit scale)", ovl$estimate[ovl$model == "polr_ordinal"],
       ovl$std.error[ovl$model == "polr_ordinal"], ovl$p.value[ovl$model == "polr_ordinal"]),
  row4("Equal site weights", eqw$estimate, eqw$std.error, eqw$p.value),
  row4("Within site (Mundlak)", mun$estimate, mun$std.error, mun$p.value),
  row4("Joint with $L_\\mathrm{Aeq}$, complete cases (sensitivity)",
       jnt$estimate[jnt$term == "natural_share_zl"],
       jnt$std.error[jnt$term == "natural_share_zl"],
       jnt$p.value[jnt$term == "natural_share_zl"]),
  row4("\\quad $L_\\mathrm{Aeq}$ in the same model",
       jnt$estimate[jnt$term == "laeq_a_zl"],
       jnt$std.error[jnt$term == "laeq_a_zl"],
       jnt$p.value[jnt$term == "laeq_a_zl"]),
  "\\addlinespace",
  row4("Ipsatised predictor", sty$estimate[sty$check == "ipsatised_predictor"],
       sty$std.error[sty$check == "ipsatised_predictor"],
       sty$p.value[sty$check == "ipsatised_predictor"]),
  row4("Scale-use controls", sty$estimate[sty$check == "scale_use_controls"],
       sty$std.error[sty$check == "scale_use_controls"],
       sty$p.value[sty$check == "scale_use_controls"]),
  row4("Both sides style-proofed", sty$estimate[sty$check == "both_sides_styleproof"],
       sty$std.error[sty$check == "both_sides_styleproof"],
       sty$p.value[sty$check == "both_sides_styleproof"]),
  "\\addlinespace",
  endr(rrow("Within-site bootstrap (1{,}000)", eci(bt1$boot_mean, bt1$ci_lo, bt1$ci_hi),
            "", "")),
  endr(rrow("Site-cluster bootstrap (1{,}000)", eci(bt2$boot_mean, bt2$ci_lo, bt2$ci_hi),
            "", "")),
  endr(rrow("Leave-one-site-out range",
            sprintf("%s to %s (worst $p$ = %.1e)", f3(loso$min_estimate),
                    f3(loso$max_estimate), loso$worst_p), "", "")),
  "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_robustness.tex")

# =============================================================================
# SI: coding multiverse
# =============================================================================
mv <- g("analysis_19_composition_coding_multiverse", "coding_multiverse_grid.csv")
COD_TEX <- c(share = "Natural share (proportion)",
             raw_item = "Raw natural-sound item",
             balance_reversed = "Mechanical--natural balance (reversed)",
             dominant_binary = "Natural-dominant (binary)",
             ipsative = "Ipsatised natural share")
lines <- c(
  "\\begin{tabular}{l llll}",
  "\\toprule",
  endr(rrow("Coding", "\\makecell[l]{Composition\\\\main effect (SE)}", "$p$",
            "\\makecell[l]{Level $\\times$\\\\composition (SE)}", "$p$")),
  "\\midrule")
for (cd in names(COD_TEX)) {
  m  <- filter(mv, coding == cd, term == "T2_main")
  ix <- filter(mv, coding == cd, term == "T3_interaction")
  lines <- c(lines, endr(rrow(COD_TEX[cd],
    sprintf("%s (%s)", f3(m$estimate), f3(m$std.error)), fp(m$p.value),
    sprintf("%s (%s)", f3(ix$estimate), f3(ix$std.error)), fp(ix$p.value))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_multiverse.tex")

# =============================================================================
# SI: level x composition interaction sensitivity (kept as suggestive)
# =============================================================================
t3ref <- g("analysis_05_source_composition", "level_by_composition_interactions.csv") %>%
  filter(arm == "pooled", moderator == "natural_share",
         term == "laeq_a_zl:natural_share_zl")
t3ord <- g("analysis_10_ordinal_and_site_robustness", "ordinal_vs_linear.csv") %>%
  filter(model == "polr_ordinal", term == "laeq_a_zl:natural_share_zl")
t3ipw <- g("analysis_09_person_covariate_robustness", "headline_ipw_comparison.csv") %>%
  filter(model == "ipw_weighted", term == "laeq_a_zl:natural_share_zl")
t3eqw <- g("analysis_10_ordinal_and_site_robustness", "equal_site_weight.csv") %>%
  filter(term == "laeq_a_zl:natural_share_zl")
t3bt1 <- g("analysis_10_ordinal_and_site_robustness", "bootstrap_1000_ci.csv") %>%
  filter(term == "laeq_a_zl:natural_share_zl")
t3bt2 <- g("analysis_18_mundlak_and_cluster_structure", "site_cluster_bootstrap.csv") %>%
  filter(term == "laeq_a_zl:natural_share_zl")
t3sty <- g("analysis_17_response_style_battery", "response_style_battery.csv") %>%
  filter(check == "interaction_styleproof")
t3mun <- g("analysis_18_mundlak_and_cluster_structure", "mundlak_decomposition.csv") %>%
  filter(term == "ns_within:laeq_within")
t3bin <- g("analysis_19_composition_coding_multiverse", "coding_multiverse_grid.csv") %>%
  filter(coding == "dominant_binary", term == "T3_interaction")
t3n5  <- g("analysis_13_db_equivalence_and_n5", "n5_headline_models.csv") %>%
  filter(term == "loudness_n5_zl:natural_share_zl", model == "lmer_siteRE")
t3n5e <- g("analysis_13_db_equivalence_and_n5", "n5_headline_models.csv") %>%
  filter(term == "loudness_n5_zl:natural_share_zl", model == "equal_site_weight")
t3loso <- g("analysis_10_ordinal_and_site_robustness", "loso_summary.csv") %>%
  filter(term == "laeq_a_zl:natural_share_zl")

lines <- c(
  "\\begin{tabular}{l ll}",
  "\\toprule",
  endr(rrow("Check", "Estimate (SE) / interval", "$p$")),
  "\\midrule",
  endr(rrow(sprintf("Reference model ($q$ = %.3f)", t3ref$q),
            sprintf("%s (%s)", f3(t3ref$estimate), f3(t3ref$std.error)), fp(t3ref$p.value))),
  endr(rrow("Ordinal (logit scale)",
            sprintf("%s (%s)", f3(t3ord$estimate), f3(t3ord$std.error)), fp(t3ord$p.value))),
  endr(rrow("Inverse-probability weighted",
            sprintf("%s (%s)", f3(t3ipw$estimate), f3(t3ipw$std.error)), fp(t3ipw$p.value))),
  endr(rrow("Within-site bootstrap (1{,}000)",
            eci(t3bt1$boot_mean, t3bt1$ci_lo, t3bt1$ci_hi), "")),
  endr(rrow("Leave-one-site-out range (no sign flips)",
            sprintf("%s to %s", f3(t3loso$min_estimate), f3(t3loso$max_estimate)), "")),
  endr(rrow("$N_5$ in place of $L_\\mathrm{Aeq}$",
            sprintf("%s (%s)", f3(t3n5$estimate), f3(t3n5$std.error)), fp(t3n5$p.value))),
  "\\addlinespace",
  endr(rrow("Equal site weights",
            sprintf("%s (%s)", f3(t3eqw$estimate), f3(t3eqw$std.error)), fp(t3eqw$p.value))),
  endr(rrow("$N_5$, equal site weights",
            sprintf("%s (%s)", f3(t3n5e$estimate), f3(t3n5e$std.error)), fp(t3n5e$p.value))),
  endr(rrow("Site-cluster bootstrap (1{,}000)",
            eci(t3bt2$boot_mean, t3bt2$ci_lo, t3bt2$ci_hi), "")),
  endr(rrow("Style-proofed interaction",
            sprintf("%s (%s)", f3(t3sty$estimate), f3(t3sty$std.error)), fp(t3sty$p.value))),
  endr(rrow("Within $\\times$ within (Mundlak)",
            sprintf("%s (%s)", f3(t3mun$estimate), f3(t3mun$std.error)), fp(t3mun$p.value))),
  endr(rrow("Binary natural-dominant coding",
            sprintf("%s (%s)", f3(t3bin$estimate), f3(t3bin$std.error)), fp(t3bin$p.value))),
  "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_t3.tex")

# =============================================================================
# SI: expectation-fit theory test
# =============================================================================
mp <- g("analysis_11_expectation_fit_test", "mismatch_coefficient_path.csv")
sd_ <- g("analysis_11_expectation_fit_test", "signed_deviation_decomposition.csv")
mc <- g("analysis_11_expectation_fit_test", "mismatch_by_class.csv")
STEP_TEX <- c(mismatch_only = "Mismatch only", plus_quality = "+ composition quality",
              plus_pleasantness = "+ ISO pleasantness", plus_level = "+ measured level")

lines <- c(
  "\\begin{tabular}{ll rrr}",
  "\\toprule",
  endr(rrow("Outcome", "Step", "$n$", "\\makecell[c]{Mismatch\\\\estimate (SE)}", "$p$")),
  "\\midrule")
for (oc in c("SA", "OA", "ISOP")) {
  sub <- filter(mp, outcome == oc)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lines <- c(lines, endr(rrow(ifelse(k == 1, oc, ""), STEP_TEX[r$step], comma(r$n),
                                sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                                fp(r$p.value))))
  }
  lines <- c(lines, "\\addlinespace")
}
lines <- c(lines,
  endr("\\multicolumn{5}{l}{Signed deviations from the class-typical profile (SA)}"),
  endr(rrow("\\quad More-than-typical natural sound", "", "",
            sprintf("%s (%s)", f3(sd_$estimate[sd_$term == "nat_dev_zl"]),
                    f3(sd_$std.error[sd_$term == "nat_dev_zl"])),
            fp(sd_$p.value[sd_$term == "nat_dev_zl"]))),
  endr(rrow("\\quad More-than-typical mechanical sound", "", "",
            sprintf("%s (%s)", f3(sd_$estimate[sd_$term == "mech_dev_zl"]),
                    f3(sd_$std.error[sd_$term == "mech_dev_zl"])),
            fp(sd_$p.value[sd_$term == "mech_dev_zl"]))),
  "\\addlinespace",
  endr(sprintf("\\multicolumn{5}{l}{Unsigned mismatch within class (SA; all $q \\geq %.2f$)}",
               min(mc$q))))
for (k in seq_len(nrow(mc))) {
  r <- mc[k, ]
  lines <- c(lines, endr(rrow(paste0("\\quad ", CLASS_TEX[r$class4]), "", comma(r$n),
                              sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                              fp(r$p.value))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_fit.tex")

# =============================================================================
# SI: eventfulness fit (language-stratified)
# =============================================================================
ev_ix <- g("analysis_21_eventfulness_fit", "isoe_by_class_interactions.csv")
ev_tr <- g("analysis_21_eventfulness_fit", "isoe_slope_by_class_emtrends.csv")
STRAT_TEX <- c(pooled = "Pooled", eng = "English sites", cmn = "Mandarin sites")

lines <- c(
  "\\begin{tabular}{ll rrr}",
  "\\toprule",
  endr(rrow("Stratum", "Term", "Estimate (SE) / [95\\% CI]", "$p$", "$q$")),
  "\\midrule")
for (s in c("pooled", "eng", "cmn")) {
  sub <- filter(ev_ix, stratum == s)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    cls <- sub(".*class4", "", r$term)
    lines <- c(lines, endr(rrow(
      ifelse(k == 1, STRAT_TEX[s], ""),
      sprintf("Eventfulness $\\times$ %s (vs park)", CLASS_TEX[cls]),
      sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)), fp(r$p.value), fp(r$q))))
  }
  trs <- filter(ev_tr, stratum == s)
  for (k in seq_len(nrow(trs))) {
    r <- trs[k, ]
    lo <- ifelse(is.na(r$asymp.LCL), r$lower.CL, r$asymp.LCL)
    hi <- ifelse(is.na(r$asymp.UCL), r$upper.CL, r$asymp.UCL)
    lines <- c(lines, endr(rrow("",
      sprintf("\\quad slope, %s", CLASS_TEX[r$class4]),
      eci(r$isoe_zl.trend, lo, hi), "", "")))
  }
  if (s != "cmn") lines <- c(lines, "\\addlinespace")
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_eventfulness.tex")

# =============================================================================
# SI: SA -> behaviour pathway
# =============================================================================
bp <- g("analysis_08_sa_behaviour_pathway", "sa_behaviour_coefficient_path.csv") %>%
  filter(arm == "pooled")
OUT_TEX <- c(visit_frequency_current = "Current visit frequency",
             visit_frequency_desired = "Desired visit frequency",
             desire_gap = "Desire gap")
BSTEP_TEX <- c(sa_only = "SA only", plus_evaluation = "+ evaluation",
               plus_demographics = "+ demographics", plus_residency = "+ residency")
lines <- c(
  "\\begin{tabular}{ll rrr}",
  "\\toprule",
  endr(rrow("Outcome", "Adjustment", "$n$", "SA estimate (SE)", "$p$")),
  "\\midrule")
for (oc in names(OUT_TEX)) {
  sub <- filter(bp, outcome == oc)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lines <- c(lines, endr(rrow(ifelse(k == 1, OUT_TEX[oc], ""), BSTEP_TEX[r$step],
                                comma(r$n),
                                sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                                fp(r$p.value))))
  }
  if (oc != "desire_gap") lines <- c(lines, "\\addlinespace")
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_behaviour.tex")

# =============================================================================
# SI: place-identity premium and quantile profile
# =============================================================================
pt <- g("analysis_14_place_identity_premium", "premium_by_class_test.csv")
pm <- g("analysis_14_place_identity_premium", "premium_class_means.csv")
th <- g("analysis_26_post_review_checks", "threshold_specific_logits.csv")
pl <- g("analysis_15_sa_premium_structure", "premium_structure_with_level.csv")
PMOD_TEX <- c(composition_only_30sites = "Composition, 30 sites",
              composition_plus_level_30sites = "Comp. + level, 30 sites")

lines <- c(
  "\\begin{tabular}{ll lll}",
  "\\toprule",
  endr(rrow("Block", "Term", "Estimate (SE)", "$p$", "")),
  "\\midrule")
for (m in names(PMOD_TEX)) {
  sub <- filter(pt, model == m)
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    cls <- sub("class4", "", r$term)
    lines <- c(lines, endr(rrow(
      ifelse(k == 1, paste0("Premium: ", PMOD_TEX[m]), ""),
      paste0(CLASS_TEX[cls], " (vs civic)"),
      sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)), fp(r$p.value), "")))
  }
  mm <- filter(pm, model == m)
  for (k in seq_len(nrow(mm))) {
    r <- mm[k, ]
    lines <- c(lines, endr(rrow("",
      sprintf("\\quad mean, %s (%d sites)", CLASS_TEX[r$class4], r$n_sites),
      sprintf("%s (SD %s)", f3(r$premium_mean), f3(r$premium_sd)), "", "")))
  }
  lines <- c(lines, "\\addlinespace")
}
PREM_TERM <- c(traffic_noise_zl = "Traffic noise", human_sounds_zl = "Human sounds",
               natural_sounds_zl = "Natural sounds", other_noise_zl = "Other noise",
               laeq_a_zl = "$L_\\mathrm{Aeq}$",
               class4civic = "Civic (vs park)", class4heritage = "Heritage (vs park)",
               class4transport = "Transport (vs park)")
lines <- c(lines,
  endr("\\multicolumn{5}{l}{SA--OA premium structure with measured level added}"))
for (k in seq_len(nrow(pl))) {
  r <- pl[k, ]
  term_lab <- ifelse(r$term %in% names(PREM_TERM), PREM_TERM[r$term],
                     gsub("_", "\\\\_", r$term))
  lines <- c(lines, endr(rrow("", term_lab,
                              sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                              fp(r$p.value), "")))
}
lines <- c(lines, "\\addlinespace",
  endr("\\multicolumn{5}{l}{Threshold-specific composition effects (log-odds per SD; sensitivity analysis)}"))
for (k in seq_len(nrow(th))) {
  r <- th[k, ]
  lines <- c(lines, endr(rrow("",
                              sprintf("%s (%.1f\\%% above)", gsub(">=", "$\\\\geq$", r$threshold),
                                      100 * r$share_above),
                              sprintf("%s (%s)", f3(r$estimate), f3(r$std.error)),
                              fp(r$p.value), "")))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_premium.tex")

# =============================================================================
# SI: appropriate-but-not-pleasant shares and class logit
# =============================================================================
ab <- g("analysis_02_sa_divergence", "appropriate_not_pleasant_share.csv") %>%
  filter(arm != "europe")
lg <- g("analysis_06_space_class_grain", "abnp_class_logit.csv")
SC_TEX <- c(park = "Park", civic_square = "Civic square",
            civic_cultural = "Civic cultural", heritage_civic = "Heritage civic",
            transport_street = "Transport street",
            transport_waterside = "Transport waterside")
lines <- c(
  "\\begin{tabular}{ll rrr}",
  "\\toprule",
  endr(rrow("Arm", "Space class", "$n$", "ABNP share \\%", "")),
  "\\midrule")
for (a in c("pooled", "china")) {
  sub <- filter(ab, arm == a) %>% arrange(desc(share_abnp))
  for (k in seq_len(nrow(sub))) {
    r <- sub[k, ]
    lines <- c(lines, endr(rrow(ifelse(k == 1, ifelse(a == "pooled", "Pooled", "China"), ""),
                                SC_TEX[r$space_class], comma(r$n),
                                f1(100 * r$share_abnp), "")))
  }
  lines <- c(lines, "\\addlinespace")
}
ABNP_TERM <- c(class4civic = "Civic (vs park)", class4heritage = "Heritage (vs park)",
               class4transport = "Transport (vs park)",
               languageita = "Italian (vs English)",
               languagespa = "Spanish (vs English)",
               "language普通话" = "Mandarin (vs English)")
lines <- c(lines, endr("\\multicolumn{5}{l}{Logistic model (vs park; language-adjusted, site random intercept)}"))
for (k in seq_len(nrow(lg))) {
  r <- lg[k, ]
  if (r$term == "(Intercept)") next
  lines <- c(lines, endr(rrow("", ABNP_TERM[r$term],
                              sprintf("OR %s", f2(r$odds_ratio)),
                              fp(r$p.value), "")))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_abnp.tex")

# =============================================================================
# SI: dB-equivalence failure and N5 models
# =============================================================================
dbq <- g("analysis_13_db_equivalence_and_n5", "db_equivalence.csv")
n5m <- g("analysis_13_db_equivalence_and_n5", "n5_headline_models.csv") %>%
  filter(model != "loso_summary")
lines <- c(
  "\\begin{tabular}{l l}",
  "\\toprule",
  endr(rrow("Quantity", "Value")),
  "\\midrule",
  endr(rrow("$L_\\mathrm{Aeq}$ slope per dB (within-language SD of SA)",
            sprintf("%s [%s, %s]", f3(dbq$beta_laeq_per_db),
                    f3(dbq$beta_laeq_ci_lo), f3(dbq$beta_laeq_ci_hi)))),
  endr(rrow("Natural-share effect per SD", f3(dbq$beta_natural_sd))),
  endr(rrow("dB-equivalent per SD of natural share",
            "unstable; not reported")),
  endr(rrow("Bootstrap share with a negative level slope",
            f2(dbq$share_denom_negative))),
  "\\addlinespace",
  endr("\\multicolumn{2}{l}{$N_5$ main models (estimate (SE), $p$)}"))
for (k in seq_len(nrow(n5m))) {
  r <- n5m[k, ]
  lines <- c(lines, endr(rrow(
    sprintf("\\quad %s: %s", ifelse(r$model == "lmer_siteRE", "Site RE", "Equal site weights"),
            gsub("_", "\\\\_", r$term)),
    sprintf("%s (%s), $p$ %s", f3(r$estimate), f3(r$std.error),
            ifelse(r$p.value < 0.001, "$<$ 0.001", paste0("= ", sprintf("%.3f", r$p.value)))))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_dbeq.tex")

# =============================================================================
# SI: Noorderplantsoen exclusion sensitivity
# =============================================================================
nor <- g("analysis_04_psychoacoustic_dose_response", "sa_indicator_screen.csv") %>%
  filter(arm %in% c("pooled", "pooled_no_noorderplantsoen"),
         adjustment == "adjusted") %>%
  select(arm, label, n, estimate, std.error, p.value, q) %>%
  pivot_wider(names_from = arm, values_from = c(n, estimate, std.error, p.value, q))

lines <- c(
  "\\begin{tabular}{l llll}",
  "\\toprule",
  endr(rrow("Indicator", "Pooled estimate (SE)", "$q$",
            "Excl. Noorderplantsoen (SE)", "$q$")),
  "\\midrule")
for (k in seq_len(nrow(nor))) {
  r <- nor[k, ]
  lines <- c(lines, endr(rrow(r$label,
    sprintf("%s (%s)", f3(r$estimate_pooled), f3(r$std.error_pooled)),
    fp(r$q_pooled),
    sprintf("%s (%s)", f3(r$estimate_pooled_no_noorderplantsoen),
            f3(r$std.error_pooled_no_noorderplantsoen)),
    fp(r$q_pooled_no_noorderplantsoen))))
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
wtab(lines, "siTab_noorder.tex")

message("tables.R done.")
