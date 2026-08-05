# =============================================================================
# si_figs.R -- Supplementary figures for Project 14. All estimates from the
# vetted exploration outcome CSVs; descriptive panels recompute shares from
# the clean data via the shared loader. Files land in figures/si/.
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))
source(file.path(EXPLORE, "_shared/helpers.R"))

g <- function(path, ...) read_csv(odir(path, ...), show_col_types = FALSE)
LANG <- c("普通话" = "Mandarin", eng = "English", spa = "Spanish", ita = "Italian")
LANG_COLS <- c(Mandarin = "#CC79A7", English = "#56B4E9",
               Spanish = "#E69F00", Italian = "#009E73")

# =============================================================================
# SI Fig: data foundation and language gate
# =============================================================================
prof <- g("analysis_01_appropriateness_inventory",
          file.path("audit_tables", "sa_site_profile.csv")) %>%
  label_sites() %>%
  mutate(class4 = factor(CLASS4_FROM_SPACE[space_class], levels = CLASS_LEVELS)) %>%
  arrange(region, class4, n) %>%
  mutate(site_en = factor(site_en, levels = site_en))

p_a <- ggplot(prof, aes(y = site_en)) +
  geom_col(aes(x = n), fill = "grey80", width = 0.7) +
  geom_col(aes(x = n_battery_complete, fill = class4), width = 0.7) +
  scale_fill_manual(values = CLASS_COLS, labels = CLASS_LABELS, name = NULL) +
  scale_x_continuous(breaks = seq(0, 600, 200),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Respondents (n)", y = NULL) +
  theme_pub(base_size = 7, axis_title_size = 9) +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.98),
        legend.justification = c(1, 1))

d <- load_sa_data("pooled")
dist <- d %>%
  filter(!is.na(soundscape_appropriateness)) %>%
  count(language_name, sa = soundscape_appropriateness) %>%
  group_by(language_name) %>%
  mutate(share = n / sum(n),
         language = factor(LANG[language_name], levels = unname(LANG))) %>%
  ungroup()

p_b <- ggplot(dist, aes(x = sa, y = share, fill = language)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = LANG_COLS, name = NULL) +
  scale_y_continuous(labels = percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(x = "SA rating (1-5)", y = "Share of responses (%)") +
  guides(fill = guide_legend(nrow = 2)) +
  theme_pub(base_size = 8) +
  theme(legend.position = "top", legend.key.spacing.x = unit(4, "pt"),
        legend.text = element_text(size = 7),
        legend.key.size = unit(0.25, "cm"))

slp <- g("analysis_03_sa_invariance_gate", "sa_iso_slopes_by_language.csv") %>%
  mutate(language = factor(LANG[language], levels = unname(LANG)),
         lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         axis = ifelse(term == "isop_zl", "ISO pleasantness", "ISO eventfulness"))

p_c <- ggplot(slp, aes(x = estimate, y = language, colour = axis)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                orientation = "y", position = position_dodge(width = 0.45)) +
  geom_point(size = 1.7, position = position_dodge(width = 0.45)) +
  scale_colour_manual(values = c("ISO pleasantness" = "#0072B2",
                                 "ISO eventfulness" = "#D55E00"), name = NULL) +
  labs(x = "Slope of SA on ISO coordinate (SD/SD)", y = NULL) +
  theme_pub(base_size = 8) +
  theme(legend.position = "top", legend.key.spacing.x = unit(4, "pt"),
        legend.text = element_text(size = 7),
        legend.key.size = unit(0.25, "cm"),
        plot.margin = margin(5.5, 12, 5.5, 5.5))

adj <- g("analysis_03_sa_invariance_gate", "sa_adjective_profiles_by_language.csv") %>%
  mutate(language = factor(LANG[language], levels = unname(LANG)),
         lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         term = factor(term, levels = rev(c("pleasant", "calm", "vibrant", "eventful",
                                            "chaotic", "annoying", "monotonous",
                                            "uneventful"))))

p_d <- ggplot(adj, aes(x = estimate, y = term, colour = language)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.4,
                orientation = "y", position = position_dodge(width = 0.6)) +
  geom_point(size = 1.4, position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = LANG_COLS, name = NULL) +
  labs(x = "Adjective weight in SA profile (SD/SD)", y = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  theme_pub(base_size = 8) +
  theme(legend.position = "top", legend.key.spacing.x = unit(4, "pt"),
        legend.text = element_text(size = 7),
        legend.key.size = unit(0.25, "cm"))

fig <- (p_a | (p_b / p_c / p_d)) + plot_layout(widths = c(1.1, 1))
fig <- add_tags(fig)
save_fig(fig, "siFig_language_gate.png", "double_column", height_in = 7.2, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: psychoacoustic indicator screen
# =============================================================================
scr <- g("analysis_04_psychoacoustic_dose_response", "sa_indicator_screen.csv") %>%
  filter(arm == "pooled", adjustment %in% c("adjusted", "beyond_laeq")) %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         sig = q < 0.05,
         label = recode(label,
                        `LAeq` = "*L*<sub>Aeq</sub>",
                        `Loudness N5` = "Loudness *N*<sub>5</sub>",
                        `Loudness N` = "Loudness *N*",
                        `Sharpness S` = "Sharpness *S*",
                        `Roughness R` = "Roughness *R*",
                        `Tonality T` = "Tonality *T*",
                        `Fluctuation strength F` = "Fluctuation strength *F*",
                        `L10-L90 (level dynamics)` = "*L*<sub>10</sub>-*L*<sub>90</sub><br>(level dynamics)",
                        `N10-N90 (loudness range)` = "*N*<sub>10</sub>-*N*<sub>90</sub><br>(loudness range)"),
         panel = ifelse(adjustment == "adjusted", "Covariate-adjusted",
                        "Beyond LAeq (level held)"))

mk_screen <- function(sub) {
  sub <- sub %>% arrange(estimate) %>% mutate(label = factor(label, levels = label))
  ggplot(sub, aes(x = estimate, y = label)) +
    geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                  orientation = "y", colour = "#0072B2") +
    geom_point(aes(shape = sig), size = 1.8, colour = "#0072B2", fill = "white") +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
    scale_x_continuous(limits = c(-0.14, 0.14), breaks = seq(-0.1, 0.1, 0.1)) +
    labs(x = "Effect on SA (SD/SD)", y = NULL) +
    theme_pub() +
    theme(axis.text.y = ggtext::element_markdown())
}
p_a <- mk_screen(filter(scr, adjustment == "adjusted"))
p_b <- mk_screen(filter(scr, adjustment == "beyond_laeq"))
fig <- add_tags(p_a | p_b)
save_fig(fig, "siFig_screen.png", "double_column", aspect = 0.42, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: leave-one-site-out for the natural-share effect
# =============================================================================
loso <- g("analysis_10_ordinal_and_site_robustness", "loso_full.csv") %>%
  filter(term == "natural_share_zl") %>%
  label_sites(key = "dropped_site") %>%
  mutate(class4 = "none") %>%
  arrange(estimate) %>%
  mutate(site_en = factor(site_en, levels = site_en))

ref <- g("analysis_10_ordinal_and_site_robustness", "loso_summary.csv") %>%
  filter(term == "natural_share_zl")

p <- ggplot(loso, aes(x = estimate, y = site_en)) +
  geom_vline(xintercept = ref$ref_estimate, linewidth = 0.3, colour = "grey55",
             linetype = "22") +
  geom_point(size = 1.5, colour = "#0072B2") +
  scale_x_continuous(limits = c(0.24, 0.32), breaks = seq(0.24, 0.32, 0.02)) +
  labs(x = "Natural-share effect on SA\nwith site dropped (SD/SD)",
       y = "Dropped site") +
  theme_pub(base_size = 7, axis_title_size = 9)
save_fig(p, "siFig_loso.png", "single_column", height_in = 5.4, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: coding multiverse
# =============================================================================
mv <- g("analysis_19_composition_coding_multiverse", "coding_multiverse_grid.csv") %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         coding = recode(coding,
                         share = "Natural share",
                         raw_item = "Raw natural item",
                         balance_reversed = "Balance (reversed)",
                         dominant_binary = "Natural-dominant\n(binary)",
                         ipsative = "Ipsatised share"),
         panel = ifelse(term == "T2_main", "Composition main effect",
                        "Level x composition interaction"))

mk_mv <- function(sub, xlim, xbr) {
  sub <- sub %>% arrange(estimate) %>% mutate(coding = factor(coding, levels = coding))
  ggplot(sub, aes(x = estimate, y = coding)) +
    geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                  orientation = "y", colour = "#0072B2") +
    geom_point(size = 1.8, colour = "#0072B2") +
    scale_x_continuous(limits = xlim, breaks = xbr) +
    labs(x = "Estimate (SD/SD)", y = NULL) +
    theme_pub()
}
p_a <- mk_mv(filter(mv, term == "T2_main"), c(0, 0.36), seq(0, 0.3, 0.1))
p_b <- mk_mv(filter(mv, term == "T3_interaction"), c(-0.1, 0.06), seq(-0.08, 0.04, 0.04))
fig <- add_tags(p_a | p_b)
save_fig(fig, "siFig_multiverse.png", "double_column", aspect = 0.40, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: level x composition interaction across checks
# =============================================================================
t3_se_row <- function(df, label) transmute(df, label = label, estimate,
                                           lo = ci_lo(estimate, std.error),
                                           hi = ci_hi(estimate, std.error))
t3 <- bind_rows(
  g("analysis_05_source_composition", "level_by_composition_interactions.csv") %>%
    filter(arm == "pooled", moderator == "natural_share",
           term == "laeq_a_zl:natural_share_zl") %>%
    t3_se_row("Reference model"),
  g("analysis_09_person_covariate_robustness", "headline_ipw_comparison.csv") %>%
    filter(model == "ipw_weighted", term == "laeq_a_zl:natural_share_zl") %>%
    t3_se_row("IPW-weighted"),
  g("analysis_10_ordinal_and_site_robustness", "bootstrap_1000_ci.csv") %>%
    filter(term == "laeq_a_zl:natural_share_zl") %>%
    transmute(label = "Within-site bootstrap", estimate = boot_mean,
              lo = ci_lo, hi = ci_hi),
  g("analysis_13_db_equivalence_and_n5", "n5_headline_models.csv") %>%
    filter(model == "lmer_siteRE", term == "loudness_n5_zl:natural_share_zl") %>%
    t3_se_row("*N*<sub>5</sub> in place of *L*<sub>Aeq</sub>"),
  g("analysis_10_ordinal_and_site_robustness", "equal_site_weight.csv") %>%
    filter(term == "laeq_a_zl:natural_share_zl") %>%
    t3_se_row("Equal site weights"),
  g("analysis_18_mundlak_and_cluster_structure", "site_cluster_bootstrap.csv") %>%
    filter(term == "laeq_a_zl:natural_share_zl") %>%
    transmute(label = "Site-cluster bootstrap", estimate = boot_mean,
              lo = ci_lo, hi = ci_hi),
  g("analysis_17_response_style_battery", "response_style_battery.csv") %>%
    filter(check == "interaction_styleproof") %>%
    t3_se_row("Style-proofed"),
  g("analysis_18_mundlak_and_cluster_structure", "mundlak_decomposition.csv") %>%
    filter(term == "ns_within:laeq_within") %>%
    t3_se_row("Within x within (Mundlak)"),
  g("analysis_19_composition_coding_multiverse", "coding_multiverse_grid.csv") %>%
    filter(coding == "dominant_binary", term == "T3_interaction") %>%
    t3_se_row("Binary coding")) %>%
  mutate(label = factor(label, levels = rev(label)))
# (Same sources as Supplementary Table siTab_t3; ordinal omitted, logit scale.)

t3 <- t3 %>%
  mutate(label = fct_recode(label,
    "Within-site<br>bootstrap"     = "Within-site bootstrap",
    "Site-cluster<br>bootstrap"    = "Site-cluster bootstrap",
    "Within x within<br>(Mundlak)" = "Within x within (Mundlak)"))

p <- ggplot(t3, aes(x = estimate, y = label)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                orientation = "y", colour = "#0072B2") +
  geom_point(size = 1.8, colour = "#0072B2") +
  scale_x_continuous(limits = c(-0.115, 0.062), breaks = seq(-0.08, 0.04, 0.04)) +
  labs(x = "Level x composition\ninteraction (SD)", y = NULL) +
  theme_pub() +
  theme(plot.margin = margin(5.5, 10, 5.5, 5.5),
        axis.text.y = ggtext::element_markdown())
save_fig(p, "siFig_t3.png", "single_column", aspect = 0.85, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: expectation-fit theory test
# =============================================================================
mp <- g("analysis_11_expectation_fit_test", "mismatch_coefficient_path.csv") %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         step = factor(recode(step, mismatch_only = "Mismatch\nonly",
                              plus_quality = "+ composition\nquality",
                              plus_pleasantness = "+ ISO\npleasantness",
                              plus_level = "+ measured\nlevel"),
                       levels = c("Mismatch\nonly", "+ composition\nquality",
                                  "+ ISO\npleasantness", "+ measured\nlevel")),
         outcome = factor(recode(outcome, SA = "Appropriateness",
                                 OA = "Overall evaluation", ISOP = "ISO pleasantness"),
                          levels = c("Appropriateness", "Overall evaluation",
                                     "ISO pleasantness")))

p_a <- ggplot(mp, aes(x = step, y = estimate, colour = outcome, group = outcome)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_line(linewidth = 0.4, alpha = 0.65, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5,
                position = position_dodge(width = 0.3)) +
  geom_point(size = 1.6, position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = c("Appropriateness" = "#0072B2",
                                 "Overall evaluation" = "#E69F00",
                                 "ISO pleasantness" = "#D55E00"), name = NULL) +
  labs(x = NULL, y = "Unsigned-mismatch effect (SD/SD)") +
  theme_pub(base_size = 8, axis_title_size = 9) +
  theme(legend.position = "inside", legend.position.inside = c(0.97, 0.05),
        legend.justification = c(1, 0))

sd_ <- g("analysis_11_expectation_fit_test", "signed_deviation_decomposition.csv") %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         label = ifelse(term == "nat_dev_zl", "More-than-typical\nnatural sound",
                        "More-than-typical\nmechanical sound"))

p_b <- ggplot(sd_, aes(x = label, y = estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5,
                colour = "#0072B2") +
  geom_point(size = 2, colour = "#0072B2") +
  scale_y_continuous(limits = c(-0.21, 0.18), breaks = seq(-0.2, 0.1, 0.1)) +
  labs(x = NULL, y = "Signed-deviation effect on SA (SD/SD)") +
  theme_pub(base_size = 8, axis_title_size = 9)

fig <- add_tags((p_a | p_b) + plot_layout(widths = c(1.5, 1)))
save_fig(fig, "siFig_fit.png", "double_column", aspect = 0.42, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: eventfulness fit, language-stratified
# =============================================================================
ev <- g("analysis_21_eventfulness_fit", "isoe_slope_by_class_emtrends.csv") %>%
  filter(stratum %in% c("eng", "cmn")) %>%
  mutate(lo = ifelse(is.na(asymp.LCL), lower.CL, asymp.LCL),
         hi = ifelse(is.na(asymp.UCL), upper.CL, asymp.UCL),
         stratum = factor(ifelse(stratum == "eng", "English sites", "Mandarin sites"),
                          levels = c("English sites", "Mandarin sites")),
         class4 = factor(class4, levels = CLASS_LEVELS))

p <- ggplot(ev, aes(x = class4, y = isoe_zl.trend, colour = class4,
                    shape = stratum, group = stratum)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5,
                position = position_dodge(width = 0.5)) +
  geom_point(size = 2, position = position_dodge(width = 0.5)) +
  scale_colour_manual(values = CLASS_COLS, guide = "none") +
  scale_shape_manual(values = c("English sites" = 16, "Mandarin sites" = 17),
                     name = NULL) +
  scale_x_discrete(labels = CLASS_LABELS) +
  labs(x = NULL, y = "Eventfulness effect on SA (SD/SD)") +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.03, 0.98),
        legend.justification = c(0, 1))
save_fig(p, "siFig_eventfulness.png", "single_column", aspect = 0.85, dir = SIFIG_DIR)
# Mandarin sites have no heritage/transport class: those classes appear for
# English sites only.

# =============================================================================
# SI Fig: SA -> behaviour pathway
# =============================================================================
bp <- g("analysis_08_sa_behaviour_pathway", "sa_behaviour_coefficient_path.csv") %>%
  filter(arm == "pooled") %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         step = factor(recode(step, sa_only = "SA only",
                              plus_evaluation = "+ evaluation",
                              plus_demographics = "+ demographics",
                              plus_residency = "+ residency"),
                       levels = c("SA only", "+ evaluation", "+ demographics",
                                  "+ residency")),
         outcome = factor(recode(outcome,
                                 visit_frequency_current = "Current visits",
                                 visit_frequency_desired = "Desired visits",
                                 desire_gap = "Desire gap"),
                          levels = c("Current visits", "Desired visits", "Desire gap")))

p <- ggplot(bp, aes(x = step, y = estimate, colour = outcome, group = outcome)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_line(linewidth = 0.4, alpha = 0.65, position = position_dodge(width = 0.25)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5,
                position = position_dodge(width = 0.25)) +
  geom_point(size = 1.7, position = position_dodge(width = 0.25)) +
  scale_colour_manual(values = c("Current visits" = "#D55E00",
                                 "Desired visits" = "#0072B2",
                                 "Desire gap" = "#009E73"), name = NULL) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  labs(x = NULL, y = "SA effect on behaviour (SD/SD)") +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.97, 0.97),
        legend.justification = c(1, 1))
save_fig(p, "siFig_behaviour.png", "single_column", aspect = 0.85, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: place-identity premium by site
# =============================================================================
pr <- g("analysis_14_place_identity_premium", "site_premium_rankings.csv") %>%
  filter(model == "composition_only_30sites") %>%
  label_sites() %>%
  mutate(class4 = factor(class4, levels = CLASS_LEVELS)) %>%
  arrange(premium) %>%
  mutate(site_lab = factor(site_en, levels = site_en))

p <- ggplot(pr, aes(x = premium, y = site_lab, colour = class4)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_point(size = 1.6) +
  scale_colour_manual(values = CLASS_COLS, labels = CLASS_LABELS, name = NULL) +
  labs(x = "Site SA premium beyond composition (SD)", y = NULL) +
  theme_pub(base_size = 7, axis_title_size = 8) +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.04),
        legend.justification = c(1, 0),
        plot.margin = margin(5.5, 12, 5.5, 5.5))
save_fig(p, "siFig_premium.png", "single_column", height_in = 5.2, dir = SIFIG_DIR)

# =============================================================================
# SI Fig: threshold-specific profile of the composition effect (analysis 26;
# replaces the quantile view, which degenerates on a five-point item)
# =============================================================================
th <- g("analysis_26_post_review_checks", "threshold_specific_logits.csv") %>%
  mutate(threshold = factor(gsub(">=", "≥", threshold),
                            levels = gsub(">=", "≥", threshold)))

p <- ggplot(th, aes(x = threshold, y = estimate)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0, linewidth = 0.5,
                colour = "#0072B2") +
  geom_point(size = 1.8, colour = "#0072B2") +
  labs(x = "SA threshold cleared", y = "Natural-share effect (log-odds per SD)") +
  theme_pub()
save_fig(p, "siFig_thresholds.png", "single_column", aspect = 0.85, dir = SIFIG_DIR)

message("si_figs.R done.")
