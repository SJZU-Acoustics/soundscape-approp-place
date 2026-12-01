# Analysis 20 — robustness checks for the two place moderations of the main
# text:
#   M1: natural_share_zl x class4 on SA ("nature is worth most where the place
#       promises it"; analysis 06)
#   M2: human_sounds_zl x class4 on SA ("people sound right where people
#       belong"; analysis 12), with the other sources as main effects.
# Checks per moderation: equal-site weighting, leave-one-site-out sign
# stability of the focal contrasts, site-cluster bootstrap (1,000), and a
# response-style check (ipsatised predictor + scale-use covariates).
# Focal contrasts: M1 = park-vs-civic and park-vs-transport slope differences;
# M2 = civic-vs-park slope difference.

source("_shared/helpers.R")
OUT <- file.path(PROJECT_DIR, "analysis_20_moderation_robustness/outcome")

CLASS4 <- function(space_class) case_when(
  space_class == "park" ~ "park",
  space_class %in% c("civic_square", "civic_cultural") ~ "civic",
  space_class == "heritage_civic" ~ "heritage",
  space_class %in% c("transport_street", "transport_waterside") ~ "transport"
)

d <- load_sa_data("pooled") %>%
  mutate(class4 = factor(CLASS4(space_class),
                         levels = c("park", "civic", "heritage", "transport")),
         src_person_mean = (traffic_noise + human_sounds + natural_sounds +
                              other_noise) / 4,
         natural_ips = natural_sounds - src_person_mean,
         human_ips = human_sounds - src_person_mean,
         adj_mean = rowMeans(across(all_of(ADJECTIVES))),
         adj_sd = apply(across(all_of(ADJECTIVES)), 1, sd)) %>%
  group_by(language) %>%
  mutate(across(c(natural_ips, human_ips, adj_mean, adj_sd),
                ~ as.numeric(scale(.x)), .names = "{.col}_zl")) %>%
  ungroup() %>%
  drop_na(soundscape_appropriateness_zl, all_of(paste0(SOURCES, "_zl")))

M1_RHS <- "natural_share_zl * class4"
M2_RHS <- paste("human_sounds_zl * class4 + traffic_noise_zl + natural_sounds_zl +",
                "other_noise_zl")
FOCAL <- list(
  M1 = c("natural_share_zl:class4civic", "natural_share_zl:class4transport"),
  M2 = c("human_sounds_zl:class4civic")
)
formula_for <- function(m, fe_site = FALSE) {
  rhs <- if (m == "M1") M1_RHS else M2_RHS
  tail <- if (fe_site) "+ site" else "+ language + (1 | site)"
  as.formula(paste("soundscape_appropriateness_zl ~", rhs, tail))
}
get_terms <- function(fit, terms, tag) {
  tt <- if (inherits(fit, "lmerMod") || inherits(fit, "lmerModLmerTest")) {
    broom.mixed::tidy(fit, effects = "fixed")
  } else broom::tidy(fit)
  tt %>% filter(term %in% terms) %>%
    transmute(model = tag, term, estimate, std.error, p.value)
}

results <- list()
for (m in c("M1", "M2")) {
  foc <- FOCAL[[m]]
  # reference
  ref <- lmer(formula_for(m), data = d)
  results[[paste0(m, "_ref")]] <- get_terms(ref, foc, paste0(m, "_reference"))
  ref_est <- get_terms(ref, foc, "ref")$estimate
  # equal-site weights (site FE; class4 collinear with site so drop class main
  # via FE absorption — interactions remain identified)
  d_w <- d %>% group_by(site) %>% mutate(w_eq = 1 / n()) %>% ungroup()
  few <- lm(formula_for(m, fe_site = TRUE), data = d_w, weights = w_eq)
  results[[paste0(m, "_eq")]] <- get_terms(few, foc, paste0(m, "_equal_site_weight"))
  # LOSO sign stability (site FE for speed)
  loso <- map_dfr(unique(as.character(d$site)), function(s) {
    fit <- lm(formula_for(m, fe_site = TRUE), data = filter(d, site != s))
    broom::tidy(fit) %>% filter(term %in% foc) %>%
      transmute(dropped_site = s, term, estimate)
  })
  loso_sum <- loso %>%
    left_join(tibble(term = foc, ref_estimate = ref_est), by = "term") %>%
    group_by(term) %>%
    summarise(min_est = min(estimate), max_est = max(estimate),
              sign_flips = sum(sign(estimate) != sign(ref_estimate)),
              .groups = "drop") %>%
    mutate(model = paste0(m, "_loso"))
  results[[paste0(m, "_loso")]] <- loso_sum
  # site-cluster bootstrap
  sites <- unique(as.character(d$site))
  set.seed(20260610)
  f_b <- update(formula_for(m, fe_site = TRUE), . ~ . - site + site_b)
  cb <- map_dfr(seq_len(1000), function(i) {
    picked <- sample(sites, length(sites), replace = TRUE)
    db <- imap_dfr(picked, ~ d %>% filter(site == .x) %>%
                     mutate(site_b = paste0(.x, "_c", .y)))
    co <- coef(lm(f_b, data = db))
    tibble(term = foc, estimate = unname(co[foc]), draw = i)
  })
  cb_sum <- cb %>% group_by(term) %>%
    summarise(ci_lo = quantile(estimate, 0.025, na.rm = TRUE),
              ci_hi = quantile(estimate, 0.975, na.rm = TRUE),
              excludes_zero = (ci_lo > 0) | (ci_hi < 0), .groups = "drop") %>%
    mutate(model = paste0(m, "_cluster_bootstrap"))
  results[[paste0(m, "_cb")]] <- cb_sum
}

# Response-style variants (ipsatised focal predictor + scale-use covariates)
m1s <- lmer(soundscape_appropriateness_zl ~ natural_ips_zl * class4 + adj_mean_zl +
              adj_sd_zl + language + (1 | site), data = d)
results$M1_style <- get_terms(m1s, c("natural_ips_zl:class4civic",
                                     "natural_ips_zl:class4transport"), "M1_styleproof")
m2s <- lmer(soundscape_appropriateness_zl ~ human_ips_zl * class4 + traffic_noise_zl +
              natural_sounds_zl + other_noise_zl + adj_mean_zl + adj_sd_zl +
              language + (1 | site), data = d)
results$M2_style <- get_terms(m2s, "human_ips_zl:class4civic", "M2_styleproof")

write_csv(bind_rows(results), file.path(OUT, "moderation_robustness_battery.csv"))
message("Analysis 20 outputs written")
