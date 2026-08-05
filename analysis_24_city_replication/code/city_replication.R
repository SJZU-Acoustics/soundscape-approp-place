# Analysis 24 — city-level replication forest for H1. The composition -> SA
# slope estimated separately in every city sampled. Multi-site cities get site
# random intercepts; single-site cities (Changshu, Groningen) get plain lm and
# are display-only. Slopes are within-language z, so cities are comparable as
# replications without absolute-level claims.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_24_city_replication/outcome")

CITY <- c(
  "CN_011_方塔园" = "Changshu",
  "EU_021_CamdenTown" = "London", "EU_023_EustonTap" = "London",
  "EU_024_MarchmontGarden" = "London", "EU_025_PancrasLock" = "London",
  "EU_026_RegentsParkFields" = "London", "EU_027_RegentsParkJapan" = "London",
  "EU_028_RussellSq" = "London", "EU_029_StPaulsCross" = "London",
  "EU_030_StPaulsRow" = "London", "EU_031_TateModern" = "London",
  "EU_032_TorringtonSq" = "London",
  "EU_022_CarloV" = "Granada", "EU_033_CampoPrincipe" = "Granada",
  "EU_034_MiradorSanNicolas" = "Granada", "EU_035_PlazaBibRambla" = "Granada",
  "EU_036_MonumentoGaribaldi" = "Venice", "EU_037_SanMarco" = "Venice",
  "EU_038_Noorderplantsoen" = "Groningen"
)

d <- load_sa_data("pooled") %>%
  mutate(city = if_else(site_key %in% names(CITY),
                        unname(CITY[site_key]), "Shenyang")) %>%
  drop_na(soundscape_appropriateness_zl, natural_share_zl)

forest <- map_dfr(unique(d$city), function(ct) {
  dd <- filter(d, city == ct)
  multi <- n_distinct(dd$site_key) > 1
  if (multi) {
    fit <- lmer(soundscape_appropriateness_zl ~ natural_share_zl + (1 | site), data = dd)
    tt <- tidy_term(fit, "natural_share_zl")
  } else {
    fit <- lm(soundscape_appropriateness_zl ~ natural_share_zl, data = dd)
    tt <- broom::tidy(fit) %>% filter(term == "natural_share_zl") %>%
      mutate(df = NA, statistic = statistic)
  }
  tt %>% transmute(city = ct, n = nrow(dd), n_sites = n_distinct(dd$site_key),
                   single_site_display_only = !multi,
                   estimate, std.error, p.value,
                   ci_lo = estimate - 1.96 * std.error,
                   ci_hi = estimate + 1.96 * std.error)
}) %>% arrange(desc(n))
write_csv(forest, file.path(OUT, "city_replication_forest.csv"))
message("Analysis 24 outputs written")
