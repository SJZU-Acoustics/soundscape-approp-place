# Analysis 08 — does appropriateness predict use? The applied payoff: if SA
# carries visit behaviour beyond pleasantness/overall evaluation, "designing
# for fit" earns a behavioural justification. Outcomes: current visit
# frequency, desired visit frequency, and the desire gap (desired - current).
# Coefficient path: SA alone -> + evaluation (OA + ISOP) -> + demographics ->
# + local residency (China code 1 = local, Europe "Local"; Europe has 440
# missing residency and 172 missing age, so n drops are reported per step).
# Cross-sectional: association language only, no causal claims.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_08_sa_behaviour_pathway/outcome")

prep <- function(arm) {
  load_sa_data(arm) %>%
    mutate(
      local_flag = case_when(
        region == "China" ~ as.integer(suppressWarnings(as.numeric(visitor_status_raw)) == 1),
        region == "Europe" ~ as.integer(visitor_status_raw == "Local"),
        TRUE ~ NA_integer_
      ),
      desire_gap = visit_frequency_desired - visit_frequency_current
    ) %>%
    group_by(language) %>%
    mutate(desire_gap_zl = as.numeric(scale(desire_gap))) %>%
    ungroup()
}

run_path <- function(d, arm) {
  rhs_base <- if (arm == "china") "(1 | site)" else "language + (1 | site)"
  steps <- list(
    sa_only = "soundscape_appropriateness_zl",
    plus_evaluation = "soundscape_appropriateness_zl + overall_soundscape_zl + isop_zl",
    plus_demographics = "soundscape_appropriateness_zl + overall_soundscape_zl + isop_zl + age_dec + gender + who5_z",
    plus_residency = "soundscape_appropriateness_zl + overall_soundscape_zl + isop_zl + age_dec + gender + who5_z + local_flag"
  )
  outcomes <- c("visit_frequency_current_zl", "visit_frequency_desired_zl", "desire_gap_zl")
  map_dfr(outcomes, function(outc) {
    imap_dfr(steps, function(rhs, tag) {
      f <- as.formula(paste(outc, "~", rhs, "+", rhs_base))
      vars <- all.vars(f)
      dd <- d %>% drop_na(any_of(setdiff(vars, "site")))
      fit <- lmer(f, data = dd)
      tidy_term(fit, "soundscape_appropriateness_zl") %>%
        transmute(arm = arm, outcome = sub("_zl$", "", outc), step = tag,
                  n = nrow(dd), estimate, std.error, p.value)
    })
  })
}

path <- bind_rows(run_path(prep("pooled"), "pooled"), run_path(prep("china"), "china"))
write_csv(path, file.path(OUT, "sa_behaviour_coefficient_path.csv"))

# Local residency as a moderator: is the SA-use link a residents' phenomenon?
d <- prep("pooled") %>%
  drop_na(visit_frequency_current_zl, soundscape_appropriateness_zl, local_flag)
m_int <- lmer(visit_frequency_current_zl ~ soundscape_appropriateness_zl * local_flag +
                overall_soundscape_zl + isop_zl + language + (1 | site), data = d)
int_tab <- broom.mixed::tidy(m_int, effects = "fixed") %>%
  filter(term != "(Intercept)", !startsWith(term, "language")) %>%
  transmute(n = nrow(d), term, estimate, std.error, p.value)
write_csv(int_tab, file.path(OUT, "sa_use_by_residency_interaction.csv"))

message("Analysis 08 outputs written")
