# =============================================================================
# Figure 2 -- The composition gradient generalises across cities, people and
# model choices. (a) city-by-city replication forest; (b) person-invariance
# strip (age / wellbeing / gender strata); (c) estimate under alternative
# specifications and structural checks.
# Sources: analysis_24 (city forest), analysis_23 (person strata), analyses
# 09/10/17/18 (specification battery). Groningen (one site, n = 8) is reported
# in Supplementary Table S7 only; its interval spans the whole axis.
# =============================================================================

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "style.R"))

# ---- Panel a: city replication forest -----------------------------------------
# City labels carry only the city name; site counts and n go in the caption.
city <- read_csv(odir("analysis_24_city_replication", "city_replication_forest.csv"),
                 show_col_types = FALSE) %>%
  filter(city != "Groningen") %>%
  mutate(label = city,
         arm = ifelse(city %in% c("Shenyang", "Changshu"), "china", "europe")) %>%
  arrange(desc(n)) %>%
  mutate(label = factor(label, levels = rev(label)))

p_a <- ggplot(city, aes(x = estimate, y = label, colour = arm)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), width = 0, linewidth = 0.5,
                orientation = "y") +
  geom_point(aes(shape = single_site_display_only), size = 1.8) +
  scale_colour_manual(values = ARM_COLS, labels = ARM_LABELS) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
  scale_x_continuous(limits = c(-0.08, 0.62), breaks = seq(0, 0.6, 0.2)) +
  labs(x = "Natural-share effect on SA (SD/SD)", y = NULL, colour = NULL) +
  theme_pub() +
  theme(legend.position = "inside", legend.position.inside = c(0.97, 0.97),
        legend.justification = c(1, 1))

# ---- Panel b: person-invariance strip ------------------------------------------
strata <- read_csv(odir("analysis_23_person_generality", "composition_slope_by_person_strata.csv"),
                   show_col_types = FALSE) %>%
  mutate(
    group = case_when(grepl("^age", display) ~ "Age",
                      grepl("^who5", display) ~ "Wellbeing",
                      TRUE ~ "Gender"),
    label = recode(display,
                   age_25 = "25 y", age_45 = "45 y", age_65 = "65 y",
                   who5_HW = "Higher", who5_LW = "Lower",
                   gender_Female = "Female", gender_Male = "Male")) %>%
  mutate(group = factor(group, levels = c("Age", "Wellbeing", "Gender"))) %>%
  arrange(group, match(label, c("25 y", "45 y", "65 y",
                                "Higher", "Lower", "Female", "Male"))) %>%
  forest_headers(block_col = "group")

pooled_t2 <- read_csv(odir("analysis_09_person_covariate_robustness", "headline_covariate_ladder.csv"), show_col_types = FALSE) %>%
  filter(model == "base", term == "natural_share_zl") %>% pull(estimate)
stopifnot(length(pooled_t2) == 1)

p_b <- ggplot(strata, aes(x = natural_share_zl.trend, y = label)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_vline(xintercept = pooled_t2, linewidth = 0.3, colour = "grey55",
             linetype = "22") +
  geom_errorbar(aes(xmin = asymp.LCL, xmax = asymp.UCL), width = 0,
                linewidth = 0.5, orientation = "y", colour = "#0072B2") +
  geom_point(size = 1.8, colour = "#0072B2") +
  scale_x_continuous(limits = c(-0.02, 0.46), breaks = seq(0, 0.4, 0.2)) +
  scale_y_discrete(drop = FALSE) +
  labs(x = "Natural-share effect (SD/SD)", y = NULL) +
  theme_pub() +
  theme_forest_y()

# ---- Panel c: specification and structure checks --------------------------------
lad <- read_csv(odir("analysis_09_person_covariate_robustness", "headline_covariate_ladder.csv"),
                show_col_types = FALSE) %>%
  filter(term == "natural_share_zl") %>%
  # Leading "+ " starts a markdown list under element_markdown; escape it.
  transmute(label = recode(model, base = "Base model",
                           plus_demo = "\\+ demographics",
                           plus_education = "\\+ education"),
            block = "Covariates", estimate, se = std.error)

ipw <- read_csv(odir("analysis_09_person_covariate_robustness", "headline_ipw_comparison.csv"),
                show_col_types = FALSE) %>%
  filter(model == "ipw_weighted", term == "natural_share_zl") %>%
  transmute(label = "IPW-weighted", block = "Covariates", estimate, se = std.error)

struct <- read_csv(odir("analysis_10_ordinal_and_site_robustness", "ordinal_vs_linear.csv"),
                   show_col_types = FALSE) %>%
  filter(model == "lm_siteFE", term == "natural_share_zl") %>%
  transmute(label = "Site fixed effects", block = "Site structure",
            estimate, se = std.error)

eqw <- read_csv(odir("analysis_10_ordinal_and_site_robustness", "equal_site_weight.csv"),
                show_col_types = FALSE) %>%
  filter(term == "natural_share_zl") %>%
  transmute(label = "Equal site weights", block = "Site structure",
            estimate, se = std.error)

mun <- read_csv(odir("analysis_18_mundlak_and_cluster_structure", "mundlak_decomposition.csv"),
                show_col_types = FALSE) %>%
  filter(term == "ns_within") %>%
  transmute(label = "Within-site (Mundlak)", block = "Site structure",
            estimate, se = std.error)

style <- read_csv(odir("analysis_17_response_style_battery", "response_style_battery.csv"),
                  show_col_types = FALSE) %>%
  filter(term %in% c("natural_ips_zl", "natural_share_zl"),
         check != "interaction_styleproof") %>%
  transmute(label = recode(check,
                           ipsatised_predictor = "Ipsatised predictor",
                           scale_use_controls = "Scale-use controls",
                           both_sides_styleproof = "Ipsatised predictor,<br>outcome adjusted"),
            block = "Response style", estimate, se = std.error)

pc_dat <- bind_rows(lad, ipw, struct, eqw, mun, style) %>%
  mutate(lo = ci_lo(estimate, se), hi = ci_hi(estimate, se), boot = FALSE)

boots <- tribble(
  ~label,                  ~block,           ~estimate, ~lo,    ~hi,
  "Within-site bootstrap", "Resampling",      0.2758,    0.2361, 0.3162,
  "Site-cluster bootstrap","Resampling",      0.2821,    0.2228, 0.3558) %>%
  mutate(se = NA, boot = TRUE)
# (1,000 resamples each; intervals from analysis_10 bootstrap_1000_ci.csv and
#  analysis_18 site_cluster_bootstrap.csv, copied verbatim.)

loso <- read_csv(odir("analysis_10_ordinal_and_site_robustness", "loso_summary.csv"),
                 show_col_types = FALSE) %>%
  filter(term == "natural_share_zl") %>%
  transmute(label = "Leave-one-site-out range", block = "Resampling",
            estimate = ref_estimate, lo = min_estimate, hi = max_estimate,
            se = NA, boot = TRUE)

pc_dat <- bind_rows(pc_dat, boots, loso) %>%
  mutate(block = factor(block, levels = c("Covariates", "Site structure",
                                          "Response style", "Resampling"))) %>%
  arrange(block) %>%
  forest_headers()

p_c <- ggplot(pc_dat, aes(x = estimate, y = label)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55") +
  geom_vline(xintercept = pooled_t2, linewidth = 0.3, colour = "grey55",
             linetype = "22") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.5,
                orientation = "y", colour = "#0072B2") +
  geom_point(aes(shape = boot), size = 1.7, colour = "#0072B2") +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
  scale_x_continuous(limits = c(-0.02, 0.46), breaks = seq(0, 0.4, 0.2)) +
  scale_y_discrete(drop = FALSE) +
  labs(x = "Natural-share effect (SD/SD)", y = NULL) +
  theme_pub() +
  theme_forest_y() +
  theme(plot.margin = margin(5.5, 10, 5.5, 5.5))

# ---- Compose ---------------------------------------------------------------------
fig2 <- ((p_a / p_b) | p_c) + plot_layout(widths = c(1, 1.15))
fig2 <- add_tags(fig2)
save_fig(fig2, "fig2_generality.png", "double_column", aspect = 0.70)
