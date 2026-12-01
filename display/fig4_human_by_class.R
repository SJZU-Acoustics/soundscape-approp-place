# =============================================================================
# Figure 4 -- People sound right where people belong, and where that is
# differs by culture. (a) human-sound simple slopes on SA in parks vs civic
# squares, stratified by arm (the park penalty is Chinese; Europe forgives
# everywhere); (b) the heritage dissociation: in European heritage plazas
# human sound cuts pleasantness and the overall evaluation but leaves
# appropriateness untouched.
# Sources: analysis_22 (arm-stratified human slopes and M2 tests),
# analysis_12 (human slopes by class for SA / OA / Pleasantness).
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))

# ---- Panel a: human-sound slopes, park vs civic, by arm --------------------------
slopes <- read_csv(odir("analysis_22_arm_stratified_moderations", "arm_class_simple_slopes.csv"),
                   show_col_types = FALSE) %>%
  filter(predictor == "human_sounds") %>%
  mutate(lo = ci_lo(estimate, std.error), hi = ci_hi(estimate, std.error),
         class2 = factor(class2, levels = c("park", "civic")),
         arm = factor(arm, levels = ARM_LEVELS))

mods <- read_csv(odir("analysis_22_arm_stratified_moderations", "arm_stratified_moderations.csv"),
                 show_col_types = FALSE) %>%
  filter(moderation == "M2_human_x_civic", arm %in% c("china", "europe"))

p_lab <- mods %>%
  mutate(label = sprintf("%s: interaction %s, %s",
                         ARM_LABELS[arm], fmt_b(estimate),
                         ifelse(p.value < 0.001, "p < 0.001",
                                sprintf("p = %.2f", p.value))))

p_a <- ggplot(slopes, aes(x = class2, y = estimate, colour = arm, group = arm)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_line(linewidth = 0.4, alpha = 0.65, position = position_dodge(width = 0.18)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5,
                position = position_dodge(width = 0.18)) +
  geom_point(size = 2, position = position_dodge(width = 0.18)) +
  annotate("text", x = 2.45, y = -0.175,
           label = paste(p_lab$label, collapse = "\n"),
           size = 8 / .pt, family = BASE_FAMILY, hjust = 1, vjust = 1,
           lineheight = 1.1) +
  scale_colour_manual(values = ARM_COLS, labels = ARM_LABELS) +
  scale_x_discrete(labels = c(park = "Park", civic = "Civic")) +
  scale_y_continuous(limits = c(-0.24, 0.17), breaks = seq(-0.2, 0.1, 0.1)) +
  labs(x = NULL, y = "Human-sound effect on SA (SD/SD)", colour = NULL) +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.97, 0.97),
        legend.justification = c(1, 1))

# ---- Panel b: heritage dissociation across outcomes ------------------------------
her <- read_csv(odir("analysis_12_human_forgiveness_by_place", "human_slope_by_class_emtrends.csv"),
                show_col_types = FALSE) %>%
  filter(class4 == "heritage") %>%
  mutate(outcome = factor(OUTCOME_LABELS[outcome],
                          levels = c("Appropriateness", "Overall evaluation",
                                     "Pleasantness")))

p_b <- ggplot(her, aes(x = outcome, y = human_sounds_zl.trend)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0,
                linewidth = 0.5, colour = CLASS_COLS[["heritage"]]) +
  geom_point(size = 2, colour = CLASS_COLS[["heritage"]]) +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x)) +
  scale_y_continuous(limits = c(-0.40, 0.13),
                     breaks = c(-0.3, -0.2, -0.1, 0, 0.1),
                     labels = function(x) gsub("-", "−", number(x, accuracy = 0.1),
                                               fixed = TRUE)) +
  labs(x = NULL, y = "Human-sound effect (SD/SD)") +
  theme_pub()

fig4 <- (p_a | p_b) + plot_layout(widths = c(1.15, 1))
fig4 <- add_tags(fig4)
save_fig(fig4, "fig4_human_by_class.png", "double_column", aspect = 0.46)
