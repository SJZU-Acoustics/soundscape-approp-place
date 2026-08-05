# Analysis 21 — the last forward-looking shot: does eventfulness fit squares
# the way nature fits parks? If appropriateness has a place-typical structure
# on the second ISO axis too, the isoe -> SA slope should be more positive in
# civic/transport classes than in parks. Gate constraint (analysis 03): the
# isoe-SA coupling is language-dependent (positive in English, null in
# Mandarin/Spanish), so the test is run pooled AND stratified by the two big
# languages; a claim requires consistency, not just a pooled coefficient.

source("_shared/helpers.R")
suppressPackageStartupMessages(library(emmeans))
OUT <- file.path(PROJECT_DIR, "analysis_21_eventfulness_fit/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4(space_class),
                         levels = c("park", "civic", "heritage", "transport"))) %>%
  drop_na(soundscape_appropriateness_zl, isoe_zl, isop_zl)

run_strata <- function(dd, tag, with_lang = TRUE) {
  tail <- if (with_lang) "+ language + (1 | site)" else "+ (1 | site)"
  f <- as.formula(paste(
    "soundscape_appropriateness_zl ~ isoe_zl * class4 + isop_zl", tail))
  fit <- lmer(f, data = dd)
  ints <- broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(grepl("isoe_zl:", term)) %>%
    mutate(stratum = tag, q = fdr(p.value)) %>%
    select(stratum, term, estimate, std.error, p.value, q)
  trends <- as_tibble(emtrends(fit, "class4", var = "isoe_zl")) %>% mutate(stratum = tag)
  list(ints = ints, trends = trends)
}

res <- list(
  run_strata(d, "pooled"),
  run_strata(filter(d, language_name == "eng"), "eng", with_lang = FALSE),
  run_strata(filter(d, language_name == "普通话"), "cmn", with_lang = FALSE)
)
write_csv(map_dfr(res, "ints"), file.path(OUT, "isoe_by_class_interactions.csv"))
write_csv(map_dfr(res, "trends"), file.path(OUT, "isoe_slope_by_class_emtrends.csv"))
message("Analysis 21 outputs written")
