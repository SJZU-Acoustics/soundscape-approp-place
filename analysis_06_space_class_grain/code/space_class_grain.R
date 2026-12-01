# Analysis 06 — the space-class grain (pooled main analysis, scope confirmed
# 2026-06-10). The binary green/built cut showed no level-slope moderation
# (analysis 05); here the finer functional grain: park / civic (civic_square +
# civic_cultural) / heritage (heritage_civic) / transport (street + waterside).
# Questions: (a) do classes differ in SA at equal language; (b) is the
# level->SA slope class-dependent; (c) where does the appropriate-but-not-
# pleasant (ABNP) class live, model-based; (d) is the composition effect
# general across classes? China spans only park + civic, so the class design
# is intrinsically pooled; the china variant is reported for the park-vs-civic
# contrast only.

source("_shared/helpers.R")
suppressPackageStartupMessages(library(emmeans))
OUT <- file.path(PROJECT_DIR, "analysis_06_space_class_grain/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4(space_class),
                         levels = c("park", "civic", "heritage", "transport")))

# (a) Class differences in SA (class is a site-level predictor; site RE kept)
m_class <- lmer(soundscape_appropriateness_zl ~ class4 + language + (1 | site), data = d)
class_means <- as_tibble(emmeans(m_class, "class4"))
write_csv(class_means, file.path(OUT, "sa_class_emmeans.csv"))
class_terms <- broom.mixed::tidy(m_class, effects = "fixed") %>%
  filter(startsWith(term, "class4")) %>%
  select(term, estimate, std.error, p.value)
write_csv(class_terms, file.path(OUT, "sa_class_coefficients.csv"))

# (b) Level slope by class
dd <- d %>% filter(!is.na(laeq_a_zl), !is.na(soundscape_appropriateness_zl))
m_slope <- lmer(soundscape_appropriateness_zl ~ laeq_a_zl * class4 + language + (1 | site),
                data = dd)
slope_int <- broom.mixed::tidy(m_slope, effects = "fixed") %>%
  filter(grepl("laeq_a_zl:", term)) %>%
  mutate(q = fdr(p.value)) %>%
  select(term, estimate, std.error, p.value, q)
write_csv(slope_int, file.path(OUT, "level_slope_by_class_interactions.csv"))
slopes <- as_tibble(emtrends(m_slope, "class4", var = "laeq_a_zl"))
write_csv(slopes, file.path(OUT, "level_slope_by_class_emtrends.csv"))

# (c) ABNP, model-based (SA >= 4 while ISO pleasantness < 0)
d_ab <- d %>% filter(!is.na(isop)) %>%
  mutate(abnp = as.integer(soundscape_appropriateness >= 4 & isop < 0))
m_ab <- glmer(abnp ~ class4 + language + (1 | site), family = binomial, data = d_ab,
              control = glmerControl(optimizer = "bobyqa"))
# The three class contrasts form one family (BH q); the language terms are
# adjustments, not estimands, and carry no q.
ab_terms <- broom.mixed::tidy(m_ab, effects = "fixed") %>%
  mutate(odds_ratio = exp(estimate),
         is_class = startsWith(term, "class4"),
         q = NA_real_) %>%
  mutate(q = replace(q, is_class, fdr(p.value[is_class]))) %>%
  select(term, estimate, odds_ratio, std.error, p.value, q)
write_csv(ab_terms, file.path(OUT, "abnp_class_logit.csv"))

# (d) Composition effect generality across classes
dn <- d %>% filter(!is.na(natural_share_zl), !is.na(soundscape_appropriateness_zl))
m_comp <- lmer(soundscape_appropriateness_zl ~ natural_share_zl * class4 + language + (1 | site),
               data = dn)
comp_int <- broom.mixed::tidy(m_comp, effects = "fixed") %>%
  filter(grepl("natural_share_zl:", term)) %>%
  mutate(q = fdr(p.value)) %>%
  select(term, estimate, std.error, p.value, q)
write_csv(comp_int, file.path(OUT, "composition_by_class_interactions.csv"))
comp_slopes <- as_tibble(emtrends(m_comp, "class4", var = "natural_share_zl"))
write_csv(comp_slopes, file.path(OUT, "composition_slope_by_class_emtrends.csv"))

# China variant: park vs civic only
dc <- load_sa_data("china") %>%
  mutate(class2 = factor(if_else(space_class == "park", "park", "civic"),
                         levels = c("park", "civic"))) %>%
  filter(!is.na(laeq_a_zl))
m_cn <- lmer(soundscape_appropriateness_zl ~ laeq_a_zl * class2 + (1 | site), data = dc)
cn_terms <- broom.mixed::tidy(m_cn, effects = "fixed") %>%
  filter(term != "(Intercept)") %>%
  select(term, estimate, std.error, p.value)
write_csv(cn_terms, file.path(OUT, "china_park_vs_civic.csv"))

message("Analysis 06 outputs written")
