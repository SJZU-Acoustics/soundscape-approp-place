# Shared helpers for Project 14 (soundscape appropriateness: the
# place-and-stimulus paper). Source from any analysis_XX/code script with an
# explicit relative or absolute path. All analyses read the same clean table,
# the same site typology, and the same outcome / acoustic-indicator metadata.
#
# Scope note: this project runs every substantive analysis in TWO variants —
# "china" (China-only, 12 sites) and "pooled" (China + Europe, 30 sites) — so
# the with/without-Europe decision can be made on evidence. Use load_sa_data()
# with the `arm` argument; never hand-filter the arms in analysis scripts.

suppressPackageStartupMessages({
  library(tidyverse)
  library(lmerTest)
  library(broom)
  library(broom.mixed)
})

# ---- Paths -----------------------------------------------------------------
PROJECT_DIR <- "."  # run everything from the repository root
CLEAN_CSV <- file.path(PROJECT_DIR,
  "analysis_01_appropriateness_inventory/outcome/clean_data/clean_core_analysis.csv")
SITE_TYPOLOGY_CSV <- file.path(PROJECT_DIR, "_shared/site_typology.csv")

# ---- Outcome metadata ------------------------------------------------------
# SA (soundscape appropriateness) is the focal outcome of this project.
# Projects 10 and 12 own the person-side stories (wellbeing, age); here the
# person variables are covariates only and the inference is about places and
# stimuli. isoe/eventfulness is carried for completeness but is a known
# cross-language weak spot (P10 analysis_14).
OUTCOMES <- tribble(
  ~var,                         ~label,                   ~role,
  "soundscape_appropriateness", "Appropriateness (SA)",   "focal",
  "overall_soundscape",         "Overall evaluation",     "comparison",
  "isop",                       "ISO pleasantness",       "comparison",
  "isoe",                       "ISO eventfulness",       "comparison",
  "perceived_loudness",         "Perceived loudness",     "comparison",
  "visit_frequency_current",    "Current visit frequency", "behaviour",
  "visit_frequency_desired",    "Desired visit frequency", "behaviour",
)

ADJECTIVES <- c("pleasant", "vibrant", "eventful", "chaotic",
                "annoying", "monotonous", "uneventful", "calm")

SOURCES <- c("traffic_noise", "human_sounds", "natural_sounds", "other_noise")

# ---- Acoustic indicator metadata -------------------------------------------
# The unified-recompute battery (binaural means, *_a). `family` groups the
# screen for reporting; the screen across indicators is a discovery family and
# must be BH/FDR-corrected (see knowledge/MEMORY.md multiple-comparison rule).
ACOUSTIC <- tribble(
  ~var,               ~label,                      ~family,
  "laeq_a",           "LAeq",                      "level",
  "l10_l90_a",        "L10-L90 (level dynamics)",  "dynamics",
  "loudness_n",       "Loudness N",                "loudness",
  "loudness_n5",      "Loudness N5",               "loudness",
  "loudness_n10_n90", "N10-N90 (loudness range)",  "dynamics",
  "sharpness_s",      "Sharpness S",               "spectral",
  "roughness_r",      "Roughness R",               "temporal",
  "fluctuation_f",    "Fluctuation strength F",    "temporal",
  "tonality_tc",      "Tonality T",                "spectral",
)

# ---- Data loader -----------------------------------------------------------
# arm: "pooled" (China + Europe), "china", or "europe".
# Adds: space_type (green/built) from the P10 analysis_10 typology (all 30
# sites covered), source-composition indices, and z-scores. Two z variants:
#   *_z   pooled z (fine for purely descriptive work)
#   *_zl  within-language z — the project's registered estimand scale for any
#         cross-arm or pooled model (within-language slopes, never absolute
#         cross-language levels; see project README).
load_sa_data <- function(arm = c("pooled", "china", "europe")) {
  arm <- match.arg(arm)
  d <- readr::read_csv(CLEAN_CSV, show_col_types = FALSE)
  typ <- readr::read_csv(SITE_TYPOLOGY_CSV, show_col_types = FALSE) %>%
    select(site_key, space_type, space_class)
  d <- d %>%
    left_join(typ, by = "site_key") %>%
    mutate(
      region = factor(region_world, levels = c("China", "Europe")),
      language = factor(language_name),
      site = factor(site_key),
      space_type = factor(space_type, levels = c("built", "green")),
      gender = factor(gender, levels = c("Female", "Male")),
      who5_z = as.numeric(scale(who5_total)),
      age_dec = (age - 40) / 10,
      # Source-composition indices (items are 1-5 "extent presently heard")
      source_total = traffic_noise + human_sounds + natural_sounds + other_noise,
      natural_share = natural_sounds / source_total,
      noise_load = (traffic_noise + other_noise) / 2,
      mech_vs_natural = (traffic_noise + other_noise) / 2 - natural_sounds
    )
  if (arm == "china") d <- filter(d, region == "China")
  if (arm == "europe") d <- filter(d, region == "Europe")
  zvars <- c(OUTCOMES$var, ADJECTIVES, SOURCES, ACOUSTIC$var,
             "natural_share", "noise_load", "mech_vs_natural")
  for (v in zvars) {
    d[[paste0(v, "_z")]] <- as.numeric(scale(d[[v]]))
    d <- d %>%
      group_by(language) %>%
      mutate(!!paste0(v, "_zl") := as.numeric(scale(.data[[v]]))) %>%
      ungroup()
  }
  d
}

# ---- Stats helpers ---------------------------------------------------------
fdr <- function(p) p.adjust(p, method = "BH")

# Tidy one lmer term with a Satterthwaite p.
tidy_term <- function(fit, term_name) {
  broom.mixed::tidy(fit, effects = "fixed") %>%
    filter(term == term_name) %>%
    select(term, estimate, std.error, statistic, df, p.value)
}
