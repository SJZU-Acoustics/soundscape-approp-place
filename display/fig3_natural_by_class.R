# =============================================================================
# Figure 3 -- Natural sound is worth most where the place promises it.
# (a) natural-share simple slopes on SA by space class (pooled 30 sites);
# (b) the park-vs-civic moderation replicated separately within China and
# within Europe (near-identical simple slopes on both continents).
# Sources: analysis_06 (class simple slopes), analysis_22 (arm-stratified
# simple slopes and interaction tests). The transport class rests on three
# sites (caption note).
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))

# ---- Panel a: simple slopes by class (pooled) ----------------------------------
cls <- read_csv(odir("analysis_06_space_class_grain", "composition_slope_by_class_emtrends.csv"),
                show_col_types = FALSE) %>%
  mutate(class4 = factor(class4, levels = CLASS_LEVELS))

p_a <- ggplot(cls, aes(x = class4, y = natural_share_zl.trend, colour = class4)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0, linewidth = 0.5) +
  geom_point(size = 2) +
  scale_colour_manual(values = CLASS_COLS, guide = "none") +
  scale_x_discrete(labels = CLASS_LABELS) +
  scale_y_continuous(limits = c(-0.06, 0.48), breaks = seq(0, 0.4, 0.1)) +
  labs(x = NULL, y = "Natural-share effect on SA (SD/SD)") +
  theme_pub()

# ---- Panel b: park-vs-civic, replicated within each arm -------------------------
slopes <- read_csv(odir("analysis_22_arm_stratified_moderations", "arm_class_simple_slopes.csv"),
                   show_col_types = FALSE) %>%
  filter(predictor == "natural_share") %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         class2 = factor(class2, levels = c("park", "civic")),
         arm = factor(arm, levels = ARM_LEVELS))

mods <- read_csv(odir("analysis_22_arm_stratified_moderations", "arm_stratified_moderations.csv"),
                 show_col_types = FALSE) %>%
  filter(moderation == "M1_natural_x_civic", arm %in% c("china", "europe"))

p_lab <- mods %>%
  mutate(label = sprintf("%s: interaction %s, %s",
                         ARM_LABELS[arm], fmt_b(estimate),
                         ifelse(p.value < 0.001, "p < 0.001",
                                sprintf("p = %.3f", p.value))))

p_b <- ggplot(slopes, aes(x = class2, y = estimate, colour = arm, group = arm)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_line(linewidth = 0.4, alpha = 0.65, position = position_dodge(width = 0.18)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5,
                position = position_dodge(width = 0.18)) +
  geom_point(size = 2, position = position_dodge(width = 0.18)) +
  annotate("text", x = 0.55, y = 0.052,
           label = paste(p_lab$label, collapse = "\n"),
           size = 8 / .pt, family = BASE_FAMILY, hjust = 0, vjust = 1,
           lineheight = 1.1) +
  scale_colour_manual(values = ARM_COLS, labels = ARM_LABELS) +
  scale_x_discrete(labels = c(park = "Park", civic = "Civic")) +
  scale_y_continuous(limits = c(-0.06, 0.48), breaks = seq(0, 0.4, 0.1)) +
  labs(x = NULL, y = "Natural-share effect on SA (SD/SD)", colour = NULL) +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.97, 0.97),
        legend.justification = c(1, 1))

fig3 <- (p_a | p_b) + plot_layout(widths = c(1.15, 1))
fig3 <- add_tags(fig3)
save_fig(fig3, "fig3_natural_by_class.png", "double_column", aspect = 0.46)
