# =============================================================================
# Figure 1 -- Composition, not measured level, decides whether a place sounds
# right. (a) standardised effects of perceived source composition vs measured
# LAeq on SA; (b) within-site (Mundlak) decomposition for natural share and
# LAeq; (c) conditioning on perceived loudness (total vs direct effects).
# Sources: analysis_05 (source weights, composite indices), analysis_04
# (LAeq screen total effect), analysis_09 (T2 base model), analysis_18
# (natural-share Mundlak), analysis_07 (LAeq Mundlak), analysis_25 (loudness
# conditioning).
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))

# ---- Panel a: coefficient comparison ----------------------------------------
weights <- read_csv(odir("analysis_05_source_composition", "source_weight_profiles.csv"),
                    show_col_types = FALSE) %>%
  filter(arm == "pooled", outcome == "soundscape_appropriateness") %>%
  transmute(label = SOURCE_LABELS[source],
            block = "Source saliencies\n(mutually adjusted)",
            estimate, se = std.error)

t2 <- read_csv(odir("analysis_09_person_covariate_robustness", "headline_covariate_ladder.csv"),
               show_col_types = FALSE) %>%
  filter(model == "base", term == "natural_share_zl") %>%
  transmute(label = "Natural share", block = "Composite indices", estimate, se = std.error)

indices <- read_csv(odir("analysis_05_source_composition", "level_by_composition_interactions.csv"),
                    show_col_types = FALSE) %>%
  filter(arm == "pooled", term %in% c("mech_vs_natural_zl", "noise_load_zl")) %>%
  transmute(label = recode(term, mech_vs_natural_zl = "Mechanical-natural balance",
                           noise_load_zl = "Noise load"),
            block = "Composite indices", estimate, se = std.error)

laeq <- read_csv(odir("analysis_04_psychoacoustic_dose_response", "sa_indicator_screen.csv"),
                 show_col_types = FALSE) %>%
  filter(arm == "pooled", indicator == "laeq_a", adjustment == "unadjusted") %>%
  transmute(label = "*L*<sub>Aeq</sub> (measured)", block = "Measured level", estimate, se = std.error)

pa_dat <- bind_rows(t2, indices, weights, laeq) %>%
  mutate(lo = ci_lo(estimate, se), hi = ci_hi(estimate, se),
         block = factor(block, levels = c("Composite indices",
                                          "Source saliencies\n(mutually adjusted)",
                                          "Measured level")),
         colour_key = case_when(
           label == "Natural share" ~ "natural_sounds",
           label == "Mechanical-natural balance" ~ "traffic_noise",
           label == "Noise load" ~ "other_noise",
           label == "Traffic noise" ~ "traffic_noise",
           label == "Other noise" ~ "other_noise",
           label == "Human sounds" ~ "human_sounds",
           label == "Natural sounds" ~ "natural_sounds",
           TRUE ~ "level")) %>%
  mutate(label = recode(label,
                        `Mechanical-natural balance` = "Mechanical-natural<br>balance")) %>%
  arrange(block, desc(estimate)) %>%
  forest_headers()

pa_cols <- c(SOURCE_COLS, level = "#000000")

p_a <- ggplot(pa_dat, aes(x = estimate, y = label, colour = colour_key)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                orientation = "y") +
  geom_point(size = 1.7) +
  scale_colour_manual(values = pa_cols, guide = "none") +
  scale_x_continuous(limits = c(-0.42, 0.42), breaks = seq(-0.3, 0.3, 0.3)) +
  scale_y_discrete(drop = FALSE) +
  labs(x = "Effect on SA (SD/SD)", y = NULL) +
  theme_pub() +
  theme_forest_y()

# ---- Panel b: within-site (Mundlak) decomposition -----------------------------
mun_ns <- read_csv(odir("analysis_18_mundlak_and_cluster_structure", "mundlak_decomposition.csv"),
                   show_col_types = FALSE) %>%
  filter(term %in% c("ns_within", "ns_sitemean")) %>%
  mutate(predictor = "Natural share",
         component = ifelse(term == "ns_within", "Within site", "Between sites"))

mun_la <- read_csv(odir("analysis_07_sharpness_mechanism", "sharpness_mundlak_decomposition.csv"),
                   show_col_types = FALSE) %>%
  filter(term %in% c("laeq_within", "laeq_sitemean")) %>%
  mutate(predictor = "LAeq (measured)",
         component = ifelse(term == "laeq_within", "Within site", "Between sites"))

pb_dat <- bind_rows(mun_ns, mun_la) %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         predictor = factor(predictor, levels = c("Natural share", "LAeq (measured)")),
         component = factor(ifelse(component == "Within site", "Within\nsite",
                                   "Between\nsites"),
                            levels = c("Within\nsite", "Between\nsites")))

p_b <- ggplot(pb_dat, aes(x = component, y = estimate, colour = predictor)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0,
                linewidth = 0.5, position = position_dodge(width = 0.45)) +
  geom_point(size = 1.8, position = position_dodge(width = 0.45)) +
  scale_colour_manual(values = c("Natural share" = unname(SOURCE_COLS["natural_sounds"]),
                                 "LAeq (measured)" = "#000000"),
                      labels = c("Natural share" = "Natural share",
                                 "LAeq (measured)" = "*L*<sub>Aeq</sub> (measured)")) +
  scale_y_continuous(limits = c(-0.27, 0.62), breaks = seq(-0.2, 0.6, 0.2)) +
  labs(x = NULL, y = "Effect on SA (SD/SD)", colour = NULL) +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.04, 0.99),
        legend.justification = c(0, 1),
        legend.text = ggtext::element_markdown())

# ---- Panel c: perceived-loudness conditioning ---------------------------------
comp_lo <- read_csv(odir("analysis_25_loudness_conditioning", "composition_lo_conditioning.csv"),
                    show_col_types = FALSE) %>%
  filter(term == "natural_share_zl",
         model %in% c("total", "direct_Lo_controlled")) %>%
  mutate(predictor = "Natural share",
         step = ifelse(model == "total", "Total", "Direct\n(loudness held)"))

lev_lo <- read_csv(odir("analysis_25_loudness_conditioning", "level_lo_conditioning.csv"),
                   show_col_types = FALSE) %>%
  filter(term == "laeq_a_zl",
         model %in% c("total", "direct_Lo_controlled")) %>%
  mutate(predictor = "LAeq (measured)",
         step = ifelse(model == "total", "Total", "Direct\n(loudness held)"))

pc_dat <- bind_rows(comp_lo, lev_lo) %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         predictor = factor(predictor, levels = c("Natural share", "LAeq (measured)")),
         step = factor(step, levels = c("Total", "Direct\n(loudness held)")))

med_share <- read_csv(odir("analysis_25_loudness_conditioning", "composition_mediated_share.csv"),
                      show_col_types = FALSE)$mediated_share_descriptive

p_c <- ggplot(pc_dat, aes(x = step, y = estimate, colour = predictor, group = predictor)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_line(linewidth = 0.4, alpha = 0.65) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5) +
  geom_point(size = 1.8) +
  annotate("text", x = 2.42, y = 0.235,
           label = sprintf("%.1f%% via\nperceived loudness", 100 * med_share),
           size = 8 / .pt, family = BASE_FAMILY, hjust = 1, lineheight = 0.95) +
  scale_colour_manual(values = c("Natural share" = unname(SOURCE_COLS["natural_sounds"]),
                                 "LAeq (measured)" = "#000000"), guide = "none") +
  scale_y_continuous(limits = c(-0.16, 0.36), breaks = seq(-0.1, 0.3, 0.1)) +
  scale_x_discrete(expand = expansion(add = c(0.3, 0.55))) +
  labs(x = NULL, y = "Effect on SA (SD/SD)") +
  theme_pub()

# ---- Compose -------------------------------------------------------------------
fig1 <- (p_a | (p_b / p_c)) + plot_layout(widths = c(1.2, 1))
fig1 <- add_tags(fig1)
save_fig(fig1, "fig1_composition_vs_level.png", "double_column", aspect = 0.62)
