# Analysis 15 — (a) what produces fit-beyond-liking? The SA-OA premium
# (within-language z difference) modelled on sources, class and level.
# (b) Where in the SA distribution does composition act — quantile regression
# of SA on natural share (site FE), taus 0.1-0.9.

source("_shared/helpers.R")
suppressPackageStartupMessages(library(quantreg))
OUT <- file.path(PROJECT_DIR, "analysis_15_sa_premium_structure/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4(space_class),
                         levels = c("park", "civic", "heritage", "transport")),
         sa_premium = soundscape_appropriateness_zl - overall_soundscape_zl) %>%
  drop_na(sa_premium, all_of(paste0(SOURCES, "_zl")))

# (a) Premium structure
m_p <- lmer(sa_premium ~ traffic_noise_zl + human_sounds_zl + natural_sounds_zl +
              other_noise_zl + class4 + language + (1 | site), data = d)
prem_tab <- broom.mixed::tidy(m_p, effects = "fixed") %>%
  filter(term != "(Intercept)", !startsWith(term, "language")) %>%
  select(term, estimate, std.error, p.value)
write_csv(prem_tab, file.path(OUT, "premium_structure.csv"))
# with level (28-site subset)
d_l <- d %>% drop_na(laeq_a_zl)
m_pl <- lmer(sa_premium ~ traffic_noise_zl + human_sounds_zl + natural_sounds_zl +
               other_noise_zl + laeq_a_zl + class4 + language + (1 | site), data = d_l)
write_csv(
  broom.mixed::tidy(m_pl, effects = "fixed") %>%
    filter(term != "(Intercept)", !startsWith(term, "language")) %>%
    select(term, estimate, std.error, p.value),
  file.path(OUT, "premium_structure_with_level.csv"))

# (b) Quantile structure of the composition effect (site FE; rq standard errors
# via bootstrap xy method)
set.seed(20260610)
taus <- c(0.1, 0.25, 0.5, 0.75, 0.9)
qfits <- map_dfr(taus, function(tt) {
  fit <- rq(soundscape_appropriateness_zl ~ natural_share_zl + site,
            tau = tt, data = d)
  s <- summary(fit, se = "boot", R = 1000)
  co <- s$coefficients["natural_share_zl", ]
  tibble(tau = tt, estimate = co[["Value"]], std.error = co[["Std. Error"]],
         p.value = co[["Pr(>|t|)"]])
})
write_csv(qfits, file.path(OUT, "natural_share_quantile_slopes.csv"))

message("Analysis 15 outputs written")
