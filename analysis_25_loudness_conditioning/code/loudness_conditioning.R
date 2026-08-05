# Analysis 25 — perceived-loudness conditioning. Natural-dominated soundscapes
# read as quieter (analysis 18: natural -> Lo = -0.171). Two questions:
# (1) does the composition -> SA gradient survive controlling perceived
#     loudness ("not merely sounding quieter"), and what share routes through
#     it (descriptive product-of-coefficients, cross-sectional caution);
# (2) does the measured-level effect on SA vanish once perceived loudness is
#     controlled (i.e. is the level effect fully sensory)?

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_25_loudness_conditioning/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, natural_share_zl, perceived_loudness_zl)

# (1) Composition with and without Lo control
m_tot <- lmer(soundscape_appropriateness_zl ~ natural_share_zl + language + (1 | site),
              data = d)
m_dir <- lmer(soundscape_appropriateness_zl ~ natural_share_zl + perceived_loudness_zl +
                language + (1 | site), data = d)
m_a <- lmer(perceived_loudness_zl ~ natural_share_zl + language + (1 | site), data = d)
b_tot <- tidy_term(m_tot, "natural_share_zl")$estimate
b_dir <- tidy_term(m_dir, "natural_share_zl")$estimate
comp_tab <- bind_rows(
  tidy_term(m_tot, "natural_share_zl") %>% mutate(model = "total"),
  tidy_term(m_dir, "natural_share_zl") %>% mutate(model = "direct_Lo_controlled"),
  tidy_term(m_dir, "perceived_loudness_zl") %>% mutate(model = "Lo_in_direct_model"),
  tidy_term(m_a, "natural_share_zl") %>% mutate(model = "natural_to_Lo")
) %>% select(model, term, estimate, std.error, p.value)
write_csv(comp_tab, file.path(OUT, "composition_lo_conditioning.csv"))
write_csv(tibble(b_total = b_tot, b_direct = b_dir,
                 mediated_share_descriptive = (b_tot - b_dir) / b_tot),
          file.path(OUT, "composition_mediated_share.csv"))

# (2) Measured level with and without Lo control
d_l <- d %>% drop_na(laeq_a_zl)
m_l_tot <- lmer(soundscape_appropriateness_zl ~ laeq_a_zl + language + (1 | site),
                data = d_l)
m_l_dir <- lmer(soundscape_appropriateness_zl ~ laeq_a_zl + perceived_loudness_zl +
                  language + (1 | site), data = d_l)
lev_tab <- bind_rows(
  tidy_term(m_l_tot, "laeq_a_zl") %>% mutate(model = "total"),
  tidy_term(m_l_dir, "laeq_a_zl") %>% mutate(model = "direct_Lo_controlled"),
  tidy_term(m_l_dir, "perceived_loudness_zl") %>% mutate(model = "Lo_in_direct_model")
) %>% select(model, term, estimate, std.error, p.value)
write_csv(lev_tab, file.path(OUT, "level_lo_conditioning.csv"))
message("Analysis 25 outputs written")
