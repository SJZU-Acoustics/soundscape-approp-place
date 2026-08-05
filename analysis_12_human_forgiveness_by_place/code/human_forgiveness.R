# Analysis 12 — "people sound right where people belong"? The construct-level
# human-forgiveness result (analysis 05) gets its place grain: does the human-
# sounds slope on SA vary by class (civic vs park vs heritage vs transport),
# and does the same moderation appear for pleasantness (specificity contrast)?
# All four sources enter as main effects; only human_sounds is interacted.

source("_shared/helpers.R")
suppressPackageStartupMessages(library(emmeans))
OUT <- file.path(PROJECT_DIR, "analysis_12_human_forgiveness_by_place/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4(space_class),
                         levels = c("park", "civic", "heritage", "transport"))) %>%
  drop_na(all_of(paste0(SOURCES, "_zl")))

run_outcome <- function(outc) {
  dd <- d %>% drop_na(all_of(outc))
  f <- as.formula(paste(outc,
    "~ human_sounds_zl * class4 + traffic_noise_zl + natural_sounds_zl +",
    "other_noise_zl + language + (1 | site)"))
  fit <- lmer(f, data = dd)
  ints <- broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(grepl("human_sounds_zl:", term)) %>%
    mutate(outcome = sub("_zl$", "", outc), q = fdr(p.value)) %>%
    select(outcome, term, estimate, std.error, p.value, q)
  trends <- as_tibble(emtrends(fit, "class4", var = "human_sounds_zl")) %>%
    mutate(outcome = sub("_zl$", "", outc))
  list(ints = ints, trends = trends)
}

res <- map(c("soundscape_appropriateness_zl", "overall_soundscape_zl", "isop_zl"),
           run_outcome)
write_csv(map_dfr(res, "ints"), file.path(OUT, "human_by_class_interactions.csv"))
write_csv(map_dfr(res, "trends"), file.path(OUT, "human_slope_by_class_emtrends.csv"))

message("Analysis 12 outputs written")
