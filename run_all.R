# Master script -- run from the repository root:  Rscript run_all.R
# 1. Builds the pooled analysis-ready table from the public inputs
#    (see data/README.md), applying the current acoustic exclusions.
# 2. Runs every analysis module that feeds a display item.
# 3. Regenerates all main and SI figures and tables.

core <- "analysis_01_appropriateness_inventory/outcome/clean_data/clean_core_analysis.csv"
message("== build/build_core.py (assembling the analysis table)")
status <- system2(Sys.getenv("P14_PYTHON", "python3"), "build/build_core.py")
if (status != 0 || !file.exists(core)) stop("build_core.py failed -- see data/README.md")


dirs <- c("analysis_01_appropriateness_inventory/outcome/audit_tables",
          "analysis_02_sa_divergence/outcome",
          "analysis_03_sa_invariance_gate/outcome",
          "analysis_04_psychoacoustic_dose_response/outcome",
          "analysis_05_source_composition/outcome",
          "analysis_06_space_class_grain/outcome",
          "analysis_07_sharpness_mechanism/outcome",
          "analysis_08_sa_behaviour_pathway/outcome",
          "analysis_09_person_covariate_robustness/outcome",
          "analysis_10_ordinal_and_site_robustness/outcome",
          "analysis_11_expectation_fit_test/outcome",
          "analysis_12_human_forgiveness_by_place/outcome",
          "analysis_13_db_equivalence_and_n5/outcome",
          "analysis_14_place_identity_premium/outcome",
          "analysis_15_sa_premium_structure/outcome",
          "analysis_17_response_style_battery/outcome",
          "analysis_18_mundlak_and_cluster_structure/outcome",
          "analysis_19_composition_coding_multiverse/outcome",
          "analysis_20_moderation_robustness/outcome",
          "analysis_21_eventfulness_fit/outcome",
          "analysis_22_arm_stratified_moderations/outcome",
          "analysis_23_person_generality/outcome",
          "analysis_24_city_replication/outcome",
          "analysis_25_loudness_conditioning/outcome",
          "analysis_26_post_review_checks/outcome",
          "analysis_27_second_review_checks/outcome",
          "analysis_28_landuse_misclassification_and_transfer/outcome")
for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)

scripts <- c(
  "analysis_01_appropriateness_inventory/code/sa_inventory_audit.R",
  "analysis_02_sa_divergence/code/sa_divergence.R",
  "analysis_03_sa_invariance_gate/code/sa_invariance_gate.R",
  "analysis_04_psychoacoustic_dose_response/code/dose_response_screen.R",
  "analysis_05_source_composition/code/source_composition.R",
  "analysis_06_space_class_grain/code/space_class_grain.R",
  "analysis_07_sharpness_mechanism/code/sharpness_mechanism.R",
  "analysis_08_sa_behaviour_pathway/code/sa_behaviour_pathway.R",
  "analysis_09_person_covariate_robustness/code/covariate_ipw_robustness.R",
  "analysis_10_ordinal_and_site_robustness/code/ordinal_site_robustness.R",
  "analysis_11_expectation_fit_test/code/expectation_fit.R",
  "analysis_12_human_forgiveness_by_place/code/human_forgiveness.R",
  "analysis_13_db_equivalence_and_n5/code/db_equivalence_n5.R",
  "analysis_14_place_identity_premium/code/place_premium.R",
  "analysis_15_sa_premium_structure/code/sa_premium_quantile.R",
  "analysis_17_response_style_battery/code/response_style.R",
  "analysis_18_mundlak_and_cluster_structure/code/mundlak_cluster.R",
  "analysis_19_composition_coding_multiverse/code/coding_multiverse.R",
  "analysis_20_moderation_robustness/code/moderation_robustness.R",
  "analysis_21_eventfulness_fit/code/eventfulness_fit.R",
  "analysis_22_arm_stratified_moderations/code/arm_stratified.R",
  "analysis_23_person_generality/code/person_generality.R",
  "analysis_24_city_replication/code/city_replication.R",
  "analysis_25_loudness_conditioning/code/loudness_conditioning.R",
  "analysis_26_post_review_checks/code/post_review_checks.R",
  "analysis_26_post_review_checks/code/loudness_share_bootstrap.R",
  "analysis_27_second_review_checks/code/second_review_checks.R",
  "analysis_28_landuse_misclassification_and_transfer/code/landuse_misclassification_and_transfer.R",
  "display/fig1_composition_vs_level.R",
  "display/fig2_generality.R",
  "display/fig3_natural_by_class.R",
  "display/fig4_human_by_class.R",
  "display/fig5_sa_vs_pleasantness.R",
  "display/si_figs.R",
  "display/tables.R"
)

for (s in scripts) {
  message("== ", s)
  status <- system2("Rscript", s)
  if (status != 0) stop("FAILED: ", s)
}
message("All display items regenerated (figures/, output/ and tables/si/).")
