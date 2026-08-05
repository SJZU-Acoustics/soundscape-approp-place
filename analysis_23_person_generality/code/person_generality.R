# Analysis 23 — person-generality of the core gradient (the no-reservation
# unlock). Does the composition -> SA slope vary by age, wellbeing or gender?
# Screen of 3 interactions, BH-corrected. Expected outcome is invariance
# (P10/P12 found person effects on levels, not stimulus slopes), which buys H1
# the generality sentence; a strong moderation instead triggers the placement
# discussion with Prof Zhang recorded in the session.

source("_shared/helpers.R")
suppressPackageStartupMessages(library(emmeans))
OUT <- file.path(PROJECT_DIR, "analysis_23_person_generality/outcome")

d <- load_sa_data("pooled") %>%
  drop_na(soundscape_appropriateness_zl, natural_share_zl)

MODS <- c("age_dec", "who5_z", "gender")
screen <- map_dfr(MODS, function(m) {
  dd <- d %>% drop_na(all_of(m))
  f <- as.formula(paste(
    "soundscape_appropriateness_zl ~ natural_share_zl *", m, "+ language + (1 | site)"))
  fit <- lmer(f, data = dd)
  int_term <- grep(paste0("natural_share_zl:"),
                   broom.mixed::tidy(fit, effects = "fixed")$term, value = TRUE)
  broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(term %in% int_term) %>%
    transmute(moderator = m, term, n = nrow(dd), estimate, std.error, p.value)
}) %>% mutate(q = fdr(p.value))
write_csv(screen, file.path(OUT, "person_moderation_screen.csv"))

# Display slopes: composition slope at age 25/45/65, by wellbeing group, by gender
d_a <- d %>% drop_na(age_dec)
fit_a <- lmer(soundscape_appropriateness_zl ~ natural_share_zl * age_dec +
                language + (1 | site), data = d_a)
sl_age <- as_tibble(emtrends(fit_a, var = "natural_share_zl",
                             at = list(age_dec = c(-1.5, 0.5, 2.5)),
                             specs = "age_dec")) %>%
  mutate(display = paste0("age_", c(25, 45, 65)))
d_w <- d %>% drop_na(who5_group)
fit_w <- lmer(soundscape_appropriateness_zl ~ natural_share_zl * who5_group +
                language + (1 | site), data = d_w)
sl_who <- as_tibble(emtrends(fit_w, "who5_group", var = "natural_share_zl")) %>%
  mutate(display = paste0("who5_", who5_group))
d_g <- d %>% drop_na(gender)
fit_g <- lmer(soundscape_appropriateness_zl ~ natural_share_zl * gender +
                language + (1 | site), data = d_g)
sl_gen <- as_tibble(emtrends(fit_g, "gender", var = "natural_share_zl")) %>%
  mutate(display = paste0("gender_", gender))
slopes <- bind_rows(
  sl_age %>% select(display, natural_share_zl.trend, SE, asymp.LCL, asymp.UCL),
  sl_who %>% select(display, natural_share_zl.trend, SE, asymp.LCL, asymp.UCL),
  sl_gen %>% select(display, natural_share_zl.trend, SE, asymp.LCL, asymp.UCL)
)
write_csv(slopes, file.path(OUT, "composition_slope_by_person_strata.csv"))
message("Analysis 23 outputs written")
