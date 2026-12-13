# Length–weight relationships from fisheries observer data: Pacific bigeye tuna

R code for

> Hoyle, S.D., Macdonald, J.I. and Chang, S.-K. Good practices in estimating length–weight relationships from fisheries observer data: a case study using Pacific bigeye tuna (*Thunnus obesus*). *Fisheries Research* (in revision, manuscript FISH15752).

The analysis fits generalized additive mixed models (mgcv) to length and weight measurements of bigeye tuna recorded by the Taiwanese longline observer programme (TOP), 2009–2022. The scripts here reproduce the paper's tables and figures and its main results. They also show the procedures the paper recommends:

- measuring clustering before choosing model complexity;
- cross-validating on withheld trips, with the random-effect variance added back to the predictive distribution;
- testing covariates within trips;
- checking that observer and trip effects replicate;
- estimating rounding and its effect on the LWR.

## Data

The observer data are subject to legal restrictions and are not included. Data in compiled form are available from the corresponding author on reasonable request. [data/README.md](data/README.md) describes the input the scripts expect. Only the published length–weight relationships of Supplementary Table S1 are included, as `data/Supplementary_material_1_Table_S1.xlsx`.

## What is included

The scripts that build the analysis dataset, fit the reported models, produce every table and figure, and compute the other numbers reported in the paper and its Supplementary material. Scripts keep the numbers they had during the analysis, so gaps in the numbering are expected.

Two kinds of number are not computed here. The comparison of processing types in the Supplementary material ("Quantifying processing effects") comes from an earlier analysis of the 2014–2015 data, and is available from the authors. Counts that describe the analysis dataset directly, such as the numbers of 5° cells sampled in each month, can be computed from `output/final_dataset.rds`.

| Script | Produces | Paper |
|---|---|---|
| `00_setup.R` | Packages, paths, data, shared helpers | — |
| `32_final_model.R` | Analysis dataset, observer exclusions, Model A and Model C | §2, §3.1, §4.1–4.2, §4.4; Tables 3, 8, 11 |
| `80_gam_refits.R` | Within-set ICC, design effect, effective sample size; the trip effect and HBF with and without it; in-sample support for Table 5 terms; sensitivity to the excluded observers | §2.4, §3.1.1, §4.1, §4.2, §4.4, §4.6.1; Tables 3, 5 |
| `30_specification_cv.R` | ICC of covariates within trip; specification checks | §3.1.2, §4.1, §4.2; Table 4 |
| `31_gamma_tuning.R` | The smoothing multiplier γ by trip-blocked cross-validation | §4.1, §4.5; Supplementary Text S1 |
| `85_gamma_gam.R` | Model A at each value of γ, including γ = 1, the source of the estimated SDs of the random effects | §3.4, §4.1–4.4, §4.6; Supplementary Text S1 |
| `81_table5_cv.R` | Table 5 terms and the spatial basis on withheld trips | §4.1; Table 5 |
| `83_cv_spatial_k.R` | The spatial basis dimension on withheld trips | §3.2, §4.1 |
| `61_interaction_cv.R` | The trip slope and the region × length interaction on withheld trips | §4.3, §4.6.2; Table 5 |
| `70_hbf_select.R` | The linear HBF term under Model A, and a null-space penalty | §4.1, §4.2; Table 5; Supplementary Text S1 |
| `50_bait_and_operational.R` | Bait and operational covariates with and without trip effects | §4.2; Tables 4, 5 |
| `64_hbf_within_trip.R` | Hooks between floats split into trip mean and within-trip departure | §3.6, §4.2 |
| `37_scat_vs_gaussian_final.R` | Scaled-t against Gaussian errors, by cross-validation | §4.5; Table 5 |
| `38_gaussian_counterpart.R` | Gaussian version of Model A | §4.5; Figure 6 |
| `51_trip_slope_power.R` | Model A with and without the trip slope, and the power to detect a trip slope | §4.6.2 |
| `54_trip_slope_replication.R` | Split-half replication of trip slopes | §3.6, §4.6.2 |
| `77_observer_trip_slope_reml.R` | Division of slope variation between trips and observers | §4.6.2 |
| `48_observer_vs_trip_lw.R` | Split-half replication of observer effects; observer and trip SDs, including observers with two or more trips | §3.6, §4.6.1 |
| `56_trip_slope_delivered.R` | Power-law *a* and *b* with and without the trip slope | §4.6.2 |
| `60_slope_curvature_leakage.R` | Whether the trip slope absorbs curvature of the population relationship | §4.6.2 |
| `62_trip_slope_correlates.R` | Recorded trip-level variables against the trip slopes | §4.6.3 |
| `76_trip_random_smooth.R` | Trip-level curvature: a random quadratic and a factor smooth per trip | §3.4, §4.6.2 |
| `78_trip_curvature_cv.R` | Trip slope and trip-level curvature on withheld trips | §4.6.2 |
| `93_reml_gamma1.R` | REML against ML for Model A at γ = 1 | §3.4 |
| `65_residual_correlation.R` | Residual correlation after Model A; a length × year interaction | §4.4; Supplementary Text S4 |
| `66_fine_scale_correlation.R` | Residual correlation between sets of a trip, by distance and days apart | Supplementary Text S1.2 |
| `67_day_block_re.R`, `68_ar1_within_trip.R` | Random effects for blocks of days, and AR1 residuals, within trips | Supplementary Text S1.3 |
| `33_spatial_with_trip.R` | Spatial magnitude and split-half reproducibility | §2.2, §4.3 |
| `42_year_splithalf.R` | Reproducibility of the spatial pattern between halves of the years | Supplementary Text S2.3 |
| `63_spatial_description.R` | Description of the spatial surface and seasonal cycle | §3.2, §4.2, §4.3; Figures 7, 9 |
| `34_regional.R` | Regional power laws against the spatial model | §4.6.2 |
| `15_uniform_baseline.R` | Rounding propensity and direction | §3.1.2, §4.6.5; Table 12 |
| `16_rounding_bias_by_size.R`, `17_rounding_bias_by_weight.R` | Size dependence of rounding and the implied change in *b* | §4.6.5 |
| `10_rounding_consequences.R` | Simulated effect of rounding on *b* | §3.1.2, §4.6.5; Table 13 |
| `11_rounding_direction.R` | Rounding to the nearest multiple against directional rounding | §4.6.5 |
| `52_dispersion_by_seastate.R` | Sea state against the dispersion of residuals | §4.6.4 |
| `53_rounding_vs_seastate.R` | Sea state against the proportion of rounded measurements | §4.6.4; Figure S2 |
| `21_sex_vs_observer.R` | The sex difference in weight at length within sets | §4.7 |
| `47_setvar_sexratio.R`, `49_sexratio_replication.R` | Observer, trip, and set variation in recorded sex ratio, and its replication | §3.6, §4.3; Table 5; Supplementary Text S3 |
| `35_cluster_targeting.R` | The targeting cluster in Model A; HBF by latitude and cluster | §4.8, §5.6 |
| `92_cluster_trips.R` | Targeting clusters within trips; trips per 5° cell | §2.2, §4.8 |
| `39_manuscript_tables.R` | Model tables, including Model B (equation 3) overall and by region | Tables 6–10 |
| `45_rgg_supplementary.R` | The 2009–2014 period under the same approach | §4.9; Supplementary Text S2 |
| `46_period_bootstrap.R` | Uncertainty in *b* by resampling trips within each period | §3.6, §4.6.2, §4.9 |
| `59_period_with_trip_slope.R` | Equation (3) for each period, with and without the trip slope | §4.4, §4.9; Tables 8, 9; Supplementary Text S2.2 |
| `57_regional_with_trip_slope.R` | Regional exponents with trip slopes; the region × length interaction | §4.3; Table 5 |
| `74_regional_nested_test.R` | Each regional exponent against the pooled exponent, allowing for shared fish | §4.3; Table 10 |
| `87_engine_consistency.R` | Estimates by ML for the 2009–2014 SDs, the targeting cluster, and the observer slope | §4.6.2, §4.8, §4.9 |
| `89_gamma1_variance.R` | Estimated SDs of the random effects at γ = 1 for both periods and for the observer slope | §3.4, §4.6, §4.9; Supplementary Text S2.2 |
| `88_rgg_rgt_cells.R` | Cell effects of the two periods compared | Supplementary Text S2.3 |
| `94_time_variation.R` | Regional, annual, and region-by-year variation | Supplementary Text S2.3 |
| `40_manuscript_figures.R` | Figures 2–9 | Figures 2–9 |
| `75_figure1_and_supplementary_s1_s2.R` | Figure 1 and Supplementary Figures S1, S2 | Figure 1; Figures S1, S2 |
| `71_supplementary_maps.R`, `72_distribution_figure.R`, `73_seasonal_marginal.R` | Supplementary figures, and the seasonal marginal effect | Figure 9; Supplementary figures |

Table 1 (variables) and Table 2 (exclusion rules) are not computed. Table 5 summarises results from several scripts: `80_` (in-sample support), `81_`, `61_`, and `37_` (withheld trips), `50_` (bait), `57_` (region × length), and `47_` (sex ratio).

## How to run

1. Install R (4.5.2 was used) and the packages below.
2. Put the observer data where `R/00_setup.R` expects them (see [data/README.md](data/README.md)).
3. Open `bigeye-tuna-lwr-analysis.Rproj`, or set the working directory to the repository root.
4. Run `run_all.R`, or run the scripts individually in the order it lists.

`32_final_model.R` must run first: it writes `output/final_dataset.rds` and `output/final_model.rds`, which most other scripts read. Other scripts read what earlier ones save; `run_all.R` lists them in an order that respects this and notes each dependency.

Results go to `output/` (CSV tables and saved models) and `figures/`. Long-running scripts save each fit as it completes, under `output/*_jobs/`, and resume from there if rerun. Not every cached file name records the model it holds, so delete `output/*_jobs/` after changing a model or the data.

The full set takes about a day on one machine. The longest are the day-block random effects (`67_`, one to two hours), the refits of `80_` (40–100 minutes, dominated by Model A fitted to every fish), the cross-validation of the error distribution (`37_`, 30–90 minutes), Model A at each γ (`85_`, 45–75 minutes), the HBF tests (`70_`, 30–90 minutes), the targeting cluster (`35_`, 30–60 minutes), and the 2009–2014 analysis (`45_`, 35–60 minutes). Several scripts run fits in parallel, with the number of workers set near the top of each. Reduce it to suit the machine.

## Notes on the methods

- Anything reported in the paper is fitted with `gam()`. The faster approximation `bam(discrete = TRUE)` is used only where a model is refitted many times (cross-validation, resampling, permutation), and only differences or correlations from those fits are reported.
- Model A is reported from its maximum likelihood (ML) fit, so that the same fit serves the AIC comparisons. A restricted maximum likelihood (REML) fit changes the estimated standard deviations of the random effects by at most about 1% and predicted weight at length by less than 0.1%.
- Standard deviations of random effects are the estimated ones, the square roots of the fitted variance components, not the spread of the predicted effects, which is smaller where groups hold few fish.
- Scaled-t fits with Model A's smooth terms, including those used for cross-validation and resampling, use the smoothing multiplier γ = 1.4 of Model A. Under REML and ML, γ > 1 also shrinks the estimated variances of random effects, so the estimated SDs of the random effects come from the same models fitted at γ = 1 (`85_`, `89_`, `93_`, `94_`), and equation (3), which has no smooth terms, is fitted at γ = 1 (`39_`, `46_`, `57_`, `59_`).
- In cross-validation, withheld trips and their observers are new to the model. Their random effects are therefore excluded from the predicted mean, and their variance is added to the predictive distribution. Omitting that variance can reverse the ranking of models that differ in random-effect structure.

## Software

R 4.5.2 with mgcv 1.9.4, tidyverse 2.0.0 (dplyr 1.2.1, ggplot2 4.0.3), sf 1.1.2, rnaturalearth 1.2.0 (with rnaturalearthdata), jsonlite 2.0.0, scoringRules 1.1.3, digest 0.6.39, readxl 1.5.0, maps and MASS. The parallel package is part of base R.

## Licence

MIT; see [LICENSE](LICENSE).
