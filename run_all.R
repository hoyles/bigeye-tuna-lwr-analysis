# Run every script in order, from the repository root. Each script sources
# R/00_setup.R itself. The full set takes about a day; see README.md.

scripts <- c(
  "32_final_model",                      # analysis dataset, Model A and Model C: run first
  "80_gam_refits",                       # before 64_
  "30_specification_cv", "31_gamma_tuning",
  "85_gamma_gam",                        # after 31_; Model A at gamma = 1, read by 40_, 89_, 93_
  "81_table5_cv",                        # before 83_
  "83_cv_spatial_k",
  "61_interaction_cv", "70_hbf_select",
  "50_bait_and_operational", "64_hbf_within_trip",
  "37_scat_vs_gaussian_final", "38_gaussian_counterpart",
  "51_trip_slope_power", "54_trip_slope_replication", "77_observer_trip_slope_reml",
  "48_observer_vs_trip_lw", "56_trip_slope_delivered",
  "60_slope_curvature_leakage", "62_trip_slope_correlates",
  "76_trip_random_smooth", "78_trip_curvature_cv", "93_reml_gamma1",
  "65_residual_correlation", "66_fine_scale_correlation", "67_day_block_re", "68_ar1_within_trip",
  "33_spatial_with_trip", "42_year_splithalf", "63_spatial_description", "34_regional",
  "15_uniform_baseline", "16_rounding_bias_by_size", "17_rounding_bias_by_weight",
  "10_rounding_consequences", "11_rounding_direction",
  "52_dispersion_by_seastate", "53_rounding_vs_seastate",
  "21_sex_vs_observer", "47_setvar_sexratio", "49_sexratio_replication",
  "35_cluster_targeting",                # before 87_ and 92_
  "92_cluster_trips",
  "39_manuscript_tables",                # before 45_
  "45_rgg_supplementary",                # before 46_, 59_, 87_, 88_
  "46_period_bootstrap",                 # before 59_
  "59_period_with_trip_slope",
  "57_regional_with_trip_slope",         # before 74_
  "74_regional_nested_test",
  "87_engine_consistency",               # after 35_ and 45_; before 89_
  "89_gamma1_variance",                  # after 45_, 85_, 87_
  "88_rgg_rgt_cells", "94_time_variation",
  "40_manuscript_figures",               # after 38_ and 85_
  "75_figure1_and_supplementary_s1_s2",
  "71_supplementary_maps", "72_distribution_figure", "73_seasonal_marginal")

stopifnot(all(file.exists(file.path("R", paste0(scripts, ".R")))))
for (s in scripts) {
  message("\n==== ", s, " ====")
  t0 <- Sys.time()
  source(file.path("R", paste0(s, ".R")), local = new.env())
  message(sprintf("==== %s done in %.1f min", s, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
