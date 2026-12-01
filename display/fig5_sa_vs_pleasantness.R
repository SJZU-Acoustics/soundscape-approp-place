# =============================================================================
# Figure 5 -- Appropriateness is not pleasantness renamed. (a) within-site
# variance in SA explained by the evaluative ratings; (b) site rankings under SA
# vs Pleasantness diverge; (c) "appropriate but not pleasant" responses
# concentrate in transport spaces; (d) the SA-OA premium is carried by human
# sound and the transport class.
# Sources: analysis_02 (incremental variance, site rankings, ABNP shares),
# analysis_06 (ABNP class logit OR), analysis_15 (premium structure).
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))

# ---- Panel a: within-site variance explained ----------------------------------------
# Share of the SA variance among respondents of the same site that the evaluative
# ratings explain, (R2_step - R2_site) / (1 - R2_site), all steps on the same cases.
var_dat <- read_csv(odir("analysis_02_sa_divergence", "sa_incremental_variance.csv"),
                    show_col_types = FALSE) %>%
  pivot_longer(c(within_oa, within_oa_iso, within_oa_iso_adj),
               names_to = "step", values_to = "share") %>%
  mutate(step = factor(recode(step,
                              within_oa = "OA",
                              within_oa_iso = "+ ISO",
                              within_oa_iso_adj = "+ Loudness"),
                       levels = c("OA", "+ ISO", "+ Loudness")),
         arm = factor(arm, levels = c("china", "pooled", "europe")))

p_a <- ggplot(var_dat, aes(x = step, y = 100 * share, colour = arm, group = arm)) +
  geom_line(linewidth = 0.4, alpha = 0.7) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c(ARM_COLS, pooled = "#000000"),
                      labels = c(ARM_LABELS, pooled = "Pooled"),
                      breaks = c("pooled", "china", "europe")) +
  scale_x_discrete(expand = expansion(add = 0.35)) +
  scale_y_continuous(limits = c(0, 52), breaks = seq(0, 50, 10), expand = c(0, 0)) +
  labs(x = NULL, y = "Within-site SA variance explained (%)",
       colour = NULL) +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.03, 0.97),
        legend.justification = c(0, 1))

# ---- Panel b: site-ranking divergence ---------------------------------------------
# Ranks of the site means of within-language standardised ratings (absolute
# ratings are never compared across survey languages).
ranks <- read_csv(odir("analysis_02_sa_divergence", "site_rank_divergence.csv"),
                  show_col_types = FALSE) %>%
  filter(arm == "pooled") %>%
  label_sites() %>%
  mutate(class4 = factor(CLASS4_FROM_SPACE[space_class], levels = CLASS_LEVELS),
         flag = site_en %in% c("Camden Town", "Torrington Square"))


rho <- read_csv(odir("analysis_02_sa_divergence", "site_rank_correlation.csv"),
                show_col_types = FALSE) %>%
  filter(arm == "pooled") %>% pull(spearman_site_sa_isop)

# Two-line labels set right-aligned below their points, where the panel is empty
lab_b <- filter(ranks, flag) %>%
  mutate(site_lab = recode(site_en, "Camden Town" = "Camden\nTown",
                           "Torrington Square" = "Torrington\nSquare"),
         nx = 30.4 - isop_rank, ny = -3.4)

p_b <- ggplot(ranks, aes(x = isop_rank, y = sa_rank, colour = class4)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 0.3, colour = "grey55") +
  geom_point(size = 1.6) +
  geom_text_repel(data = lab_b, aes(label = site_lab),
                  size = 8 / .pt, family = BASE_FAMILY, colour = "black",
                  min.segment.length = 0, seed = 14, force = 0, hjust = 1,
                  lineheight = 0.9, nudge_x = lab_b$nx, nudge_y = lab_b$ny) +
  annotate("text", x = 30, y = 1.2, label = paste0("italic(rho) == ", sprintf("%.2f", rho)),
           parse = TRUE, size = 8 / .pt, family = BASE_FAMILY, hjust = 1) +
  scale_colour_manual(values = CLASS_COLS, labels = CLASS_LABELS, name = NULL) +
  scale_x_continuous(limits = c(0.5, 30.5), breaks = c(1, 10, 20, 30)) +
  scale_y_continuous(limits = c(0.5, 30.5), breaks = c(1, 10, 20, 30)) +
  labs(x = "Site rank by Pleasantness", y = "Site rank by SA") +
  guides(colour = guide_legend(nrow = 2)) +
  theme_pub() +
  # two-row legend in the empty top-left strip (no site ranks <= 18 by ISO
  # pleasantness and >= 26 by SA); a top-strip legend clips under free()
  theme(legend.position = "inside", legend.position.inside = c(0, 1),
        legend.justification = c(0, 1), legend.key.spacing.x = unit(1, "pt"))

# ---- Panel c: appropriate-but-not-pleasant by class --------------------------------
abnp <- read_csv(odir("analysis_02_sa_divergence", "appropriate_not_pleasant_share.csv"),
                 show_col_types = FALSE) %>%
  filter(arm == "pooled") %>%
  mutate(class_label = recode(space_class,
                              park = "Park", civic_square = "Civic square",
                              civic_cultural = "Civic cultural",
                              heritage_civic = "Heritage",
                              transport_street = "Transport\nstreet",
                              transport_waterside = "Transport\nwaterside"),
         class4 = factor(CLASS4_FROM_SPACE[space_class], levels = CLASS_LEVELS)) %>%
  arrange(share_abnp) %>%
  mutate(class_label = factor(class_label, levels = class_label))

p_c <- ggplot(abnp, aes(x = 100 * share_abnp, y = class_label, fill = class4)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = sprintf("%.1f", 100 * share_abnp)), hjust = -0.18,
            size = 8 / .pt, family = BASE_FAMILY) +
  scale_fill_manual(values = CLASS_COLS, guide = "none") +
  scale_x_continuous(limits = c(0, 36.5), breaks = seq(0, 30, 10),
                     expand = c(0, 0)) +
  labs(x = "Appropriate but not pleasant (% of responses)", y = NULL) +
  theme_pub()

# ---- Panel d: the SA-OA premium structure -------------------------------------------
prem <- read_csv(odir("analysis_15_sa_premium_structure", "premium_structure.csv"),
                 show_col_types = FALSE) %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         label = recode(term,
                        traffic_noise_zl = "Traffic noise",
                        human_sounds_zl = "Human sounds",
                        natural_sounds_zl = "Natural sounds",
                        other_noise_zl = "Other noise",
                        class4civic = "Civic (vs park)",
                        class4heritage = "Heritage (vs park)",
                        class4transport = "Transport (vs park)"),
         block = factor(ifelse(grepl("class4", term), "Space class",
                               "Perceived sources"),
                        levels = c("Perceived sources", "Space class"))) %>%
  arrange(block, desc(estimate)) %>%
  forest_headers()

p_d <- ggplot(prem, aes(x = estimate, y = label)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                orientation = "y", colour = "#0072B2") +
  geom_point(size = 1.7, colour = "#0072B2") +
  scale_x_continuous(breaks = seq(-0.3, 0.9, 0.3)) +
  scale_y_discrete(drop = FALSE) +
  labs(x = "Slope for SA minus OA (SD)", y = NULL) +
  theme_pub() +
  theme_forest_y() +
  theme(plot.margin = margin(5.5, 12, 5.5, 5.5))

# free() the top-row axis titles so the wide categorical labels of the
# bottom row (panels c/d) cannot strand them at the figure edge. Flat
# wrap_plots, not (a|b)/(c|d): two free() plots inside a nested composition
# crash patchwork 1.3.2 on save, as does free(side = ...).
fig5 <- wrap_plots(free(p_a, type = "label"), free(p_b, type = "label"),
                   p_c, p_d, ncol = 2)
fig5 <- add_tags(fig5)
save_fig(fig5, "fig5_sa_vs_pleasantness.png", "double_column", aspect = 0.82)
