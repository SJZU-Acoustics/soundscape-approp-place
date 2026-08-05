# Analysis 07 — why is sharpness positive beyond LAeq (analysis 04, q = 0.045)?
# Hypothesis: sharpness proxies natural high-frequency content (birdsong,
# water, foliage), so its apparent benefit should attenuate once perceived
# source composition is controlled. Checks: (a) does sharpness track natural
# share / sites' class; (b) coefficient path of S beyond LAeq as composition
# enters; (c) outcome specificity (SA vs OA vs ISO pleasantness);
# (d) within-site vs between-site decomposition (Mundlak) of the S effect.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_07_sharpness_mechanism/outcome")

d <- load_sa_data("pooled") %>%
  filter(!is.na(sharpness_s_zl), !is.na(laeq_a_zl))

# (a) Sharpness vs composition and class
m_a <- lmer(sharpness_s_zl ~ natural_share_zl + language + (1 | site), data = d)
a_tab <- tidy_term(m_a, "natural_share_zl") %>% mutate(model = "sharpness ~ natural_share")
write_csv(a_tab, file.path(OUT, "sharpness_vs_natural_share.csv"))
class_sharp <- d %>%
  group_by(space_class) %>%
  summarise(n = n(), sharpness_mean = round(mean(sharpness_s, na.rm = TRUE), 3),
            natural_share_mean = round(mean(natural_share, na.rm = TRUE), 3),
            .groups = "drop")
write_csv(class_sharp, file.path(OUT, "sharpness_by_space_class.csv"))

# (b) Attenuation path of the beyond-LAeq sharpness coefficient on SA
src_terms <- paste0(SOURCES, "_zl")
forms <- list(
  base = soundscape_appropriateness_zl ~ sharpness_s_zl + laeq_a_zl + language + (1 | site),
  plus_natural_share = soundscape_appropriateness_zl ~ sharpness_s_zl + laeq_a_zl +
    natural_share_zl + language + (1 | site),
  plus_four_sources = as.formula(paste(
    "soundscape_appropriateness_zl ~ sharpness_s_zl + laeq_a_zl +",
    paste(src_terms, collapse = " + "), "+ language + (1 | site)"))
)
path <- imap_dfr(forms, function(f, tag) {
  dd <- d %>% filter(!is.na(soundscape_appropriateness_zl), !is.na(natural_share_zl))
  tidy_term(lmer(f, data = dd), "sharpness_s_zl") %>%
    transmute(model = tag, n = nrow(dd), estimate, std.error, p.value)
})
write_csv(path, file.path(OUT, "sharpness_attenuation_path.csv"))

# (c) Outcome specificity: same beyond-LAeq model on SA / OA / ISO pleasantness
spec <- map_dfr(c("soundscape_appropriateness_zl", "overall_soundscape_zl", "isop_zl"),
                function(outc) {
  dd <- d %>% filter(!is.na(.data[[outc]]))
  f <- as.formula(paste(outc, "~ sharpness_s_zl + laeq_a_zl + language + (1 | site)"))
  tidy_term(lmer(f, data = dd), "sharpness_s_zl") %>%
    transmute(outcome = sub("_zl$", "", outc), n = nrow(dd), estimate, std.error, p.value)
})
write_csv(spec, file.path(OUT, "sharpness_outcome_specificity.csv"))

# (d) Mundlak decomposition: within-site deviation vs site-mean sharpness
d_m <- d %>%
  filter(!is.na(soundscape_appropriateness_zl)) %>%
  group_by(site) %>%
  mutate(s_sitemean = mean(sharpness_s_zl), s_within = sharpness_s_zl - s_sitemean,
         laeq_sitemean = mean(laeq_a_zl), laeq_within = laeq_a_zl - laeq_sitemean) %>%
  ungroup()
m_d <- lmer(soundscape_appropriateness_zl ~ s_within + s_sitemean +
              laeq_within + laeq_sitemean + language + (1 | site), data = d_m)
mund <- broom.mixed::tidy(m_d, effects = "fixed") %>%
  filter(term %in% c("s_within", "s_sitemean", "laeq_within", "laeq_sitemean")) %>%
  select(term, estimate, std.error, p.value)
write_csv(mund, file.path(OUT, "sharpness_mundlak_decomposition.csv"))

message("Analysis 07 outputs written")
