#!/usr/bin/env Rscript

# =============================================================================
# 06-1_validate_synthesis.R -- synthesis-claim and legacy-concordance gate
# =============================================================================
#
# Purpose : Validation gate that assembles the narrative synthesis claim
#           inventory (14 claims, including the external Hu et al. benchmark)
#           and checks the pipeline against a legacy single-county (Tuscaloosa)
#           travel calculation. Legacy and present Tuscaloosa means agree within
#           0.25 minutes, and all 22 stratum point estimates fall inside their
#           1,000-replicate percentile bootstrap CIs.
#
# Phase   : 6 -- Validation
# Reads   : PATH_TUSCALOOSA_TRAVEL (restricted legacy object, not shipped);
#           data/analytic/02_observed_summary.rds, 03_Tex.rds,
#           03_Tex_bootstrap.rds, 03_lp_workplace.rds, 03_maup.rds,
#           04_decay_comparison.rds, 02_bypass.rds
# Writes  : outputs/tables/06_tuscaloosa_validation.csv;
#           provenance/06_synthesis_claim_inventory.csv,
#           06_tuscaloosa_differences.csv; rows in outputs/key_numbers.csv
# Gate    : Tuscaloosa mean/median/p95 within 0.25 min of legacy; 22 bootstrap
#           strata all B=1,000 with point estimates inside their CIs; infant
#           observed mean and T_ex are the age-group maxima
# Run     : Rscript scripts/06-1_validate_synthesis.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

script_id <- "scripts/06-1_validate_synthesis.R"
legacy <- readRDS(PATH_TUSCALOOSA_TRAVEL)
observed <- readRDS(p03_path("data", "analytic", "02_observed_summary.rds"))
tex <- readRDS(p03_path("data", "analytic", "03_Tex.rds"))
bootstrap <- readRDS(p03_path("data", "analytic", "03_Tex_bootstrap.rds"))
dual <- readRDS(p03_path("data", "analytic", "03_lp_workplace.rds"))
maup <- readRDS(p03_path("data", "analytic", "03_maup.rds"))
decay <- readRDS(p03_path("data", "analytic", "04_decay_comparison.rds"))
bypass <- readRDS(p03_path("data", "analytic", "02_bypass.rds"))

legacy_time <- legacy$travel_time_min[is.finite(legacy$travel_time_min)]
legacy_summary <- data.frame(
  source = "Legacy Tuscaloosa travel object",
  n = length(legacy_time),
  mean_min = mean(legacy_time),
  median_min = stats::median(legacy_time),
  p90_min = unname(stats::quantile(legacy_time, 0.90)),
  p95_min = unname(stats::quantile(legacy_time, 0.95)),
  pct_over_30 = 100 * mean(legacy_time > 30),
  pct_over_60 = 100 * mean(legacy_time > 60),
  stringsAsFactors = FALSE
)
current <- observed$county[
  observed$county$level == "Tuscaloosa",
  c("n", "mean_min", "median_min", "p90_min", "p95_min", "pct_over_60")
]
if (nrow(current) != 1L) stop("Current Tuscaloosa county row is missing.")
current$pct_over_30 <- NA_real_
current <- current[, names(legacy_summary)[-1]]
current$source <- "P03 retained dyads, source home county"
current <- current[, names(legacy_summary)]
comparison <- rbind(legacy_summary, current)

differences <- data.frame(
  metric = c("n", "mean_min", "median_min", "p90_min", "p95_min", "pct_over_60"),
  legacy = unlist(legacy_summary[c(
    "n", "mean_min", "median_min", "p90_min", "p95_min", "pct_over_60"
  )]),
  current = unlist(current[c(
    "n", "mean_min", "median_min", "p90_min", "p95_min", "pct_over_60"
  )]),
  stringsAsFactors = FALSE
)
differences$absolute_difference <- abs(differences$current - differences$legacy)

append_rows <- list(
  c("legacy_tuscaloosa_n", legacy_summary$n, "dyads", "Legacy object"),
  c("legacy_tuscaloosa_mean_min", legacy_summary$mean_min, "minutes", "Legacy object"),
  c("legacy_tuscaloosa_median_min", legacy_summary$median_min, "minutes", "Legacy object"),
  c("legacy_tuscaloosa_p95_min", legacy_summary$p95_min, "minutes", "Legacy object"),
  c("p03_tuscaloosa_county_n", current$n, "dyads", "Source home county"),
  c("p03_tuscaloosa_county_mean_min", current$mean_min, "minutes", "Source home county"),
  c("p03_tuscaloosa_county_median_min", current$median_min, "minutes", "Source home county"),
  c("p03_tuscaloosa_county_p95_min", current$p95_min, "minutes", "Source home county")
)
for (values in append_rows) {
  append_key_number(
    values[1], values[2], values[3], script_id, values[4], overwrite = TRUE
  )
}

overall_ci <- bootstrap$ci[bootstrap$ci$dimension == "overall", ]
infant <- tex$age[tex$age$level == "Infant (<1)", ]
toddler <- tex$age[tex$age$level == "Toddler (1-<3)", ]
black_belt <- tex$black_belt[
  tex$black_belt$level == "Black Belt (23 counties)",
]
rest <- tex$black_belt[tex$black_belt$level == "Rest of Alabama", ]
tau10 <- dual$comparison[which(dual$comparison$tau_min == 10), ]

claims <- data.frame(
  claim_id = c(
    "RQ1_overall", "RQ1_within_tract", "RQ1_bypass", "RQ1_dual_anchor",
    "RQ2_age", "RQ2_age_floor", "RQ2_home_area", "RQ2_region",
    "RQ2_funding", "RQ3_decay", "RQ3_cutoff", "robustness_MAUP",
    "external_Hu", "legacy_Tuscaloosa"
  ),
  claim = c(
    sprintf(
      "Overall T_ex %.1f%% (95%% CI %.1f-%.1f), or %.2f excess minutes",
      100 * tex$overall$T_ex, 100 * overall_ci$conf_low,
      100 * overall_ci$conf_high, tex$overall$excess_minutes
    ),
    sprintf(
      "Observed within-tract %.1f%% versus optimal %.1f%%",
      observed$overall$pct_within_home_tract,
      tex$overall$pct_optimal_within_tract
    ),
    sprintf(
      "Mean bypass %.2f minutes; %.1f%% exceed five minutes",
      bypass$summary$overall$mean_bypass_min,
      bypass$summary$overall$pct_bypass_gt_5
    ),
    sprintf(
      "Tau=10 corridor absolute excess %.2f versus %.2f home-only; normalized %.1f%% versus %.1f%%",
      tau10$excess_minutes, tex$overall$excess_minutes,
      100 * tau10$T_ex, 100 * tex$overall$T_ex
    ),
    sprintf(
      "Infants have the highest observed mean %.2f and age T_ex %.1f%%",
      infant$T_obs, 100 * infant$T_ex
    ),
    sprintf(
      "Toddler T_min %.2f slightly exceeds infant T_min %.2f",
      toddler$T_min_home, infant$T_min_home
    ),
    sprintf(
      "Black Belt T_ex %.1f%% is below Rest of Alabama %.1f%%",
      100 * black_belt$T_ex, 100 * rest$T_ex
    ),
    sprintf(
      "Birmingham home-region T_ex %.1f%% is highest; Opelika %.1f%% lowest",
      100 * max(tex$home_region$T_ex), 100 * min(tex$home_region$T_ex)
    ),
    sprintf(
      "Funding T_ex ranges %.1f%% to %.1f%%",
      100 * min(tex$funding$T_ex), 100 * max(tex$funding$T_ex)
    ),
    sprintf(
      "Empirical exponential half-life %.2f minutes and 5%% threshold %.2f minutes",
      decay$recommended$half_life_min, decay$recommended$effective_5pct_min
    ),
    sprintf(
      "%.1f%% of observed trips exceed 15 minutes; empirical weight at 15 is %.3f",
      decay$tail_summary$pct_over_15[decay$tail_summary$home_area == "Overall"],
      exp(-decay$recommended$lambda_per_min * 15)
    ),
    sprintf(
      "Block-group T_ex differs from tract by %.2f percentage points",
      100 * (maup$comparison$T_ex[
        maup$comparison$geography == "Census block group"
      ] - maup$comparison$T_ex[
        maup$comparison$geography == "Census tract"
      ])
    ),
    "Hu et al. report 51.3% distance-based excess, 13% observed versus 41% optimal within tract, and infant dual disadvantage",
    sprintf(
      "Legacy/current Tuscaloosa mean %.2f/%.2f, median %.2f/%.2f, p95 %.2f/%.2f minutes",
      legacy_summary$mean_min, current$mean_min,
      legacy_summary$median_min, current$median_min,
      legacy_summary$p95_min, current$p95_min
    )
  ),
  evidence = c(
    "03_Tex.rds; 03_Tex_bootstrap.rds", "02_observed_summary.rds; 03_Tex.rds",
    "02_bypass.rds", "03_lp_workplace.rds; 03_Tex.rds",
    "03_Tex.rds", "03_Tex.rds", "03_Tex.rds", "03_Tex.rds",
    "03_Tex.rds", "04_decay_comparison.rds", "04_decay_comparison.rds",
    "03_maup.rds", "Hu et al. (2024), JTG 116:103829",
    "df_tuscaloosa_with_travel_metrics.rds; 02_observed_summary.rds"
  ),
  caveat = c(
    "Home-anchored time metric; fixed-capacity conditional bootstrap",
    "Optimal share is a counterfactual lower-bound allocation",
    "Nearest participating age-eligible provider; preferences unobserved",
    "LODES tract proxy, not household workplace observation",
    "Independent age-stratum LP; no causal age effect",
    "Strict Hu-style infant-longest-minimum pattern not reproduced",
    "Official 23-county classification is not synonymous with all rural Alabama",
    "Independent region LPs; ranking CIs overlap outside Birmingham",
    "Descriptive associations; small groups have wider CIs",
    "Opportunity-adjusted descriptive fit; aggregated-bin overdispersion",
    "Observed travel is behavior, not a normative accessibility threshold",
    "Both resolutions use centroid-to-provider routed cost",
    "Hu uses kilometers and enrolled supply; magnitudes are not directly comparable",
    "Legacy/current inclusion differs by 22 records; compare aggregates only"
  ), stringsAsFactors = FALSE
)

if (abs(legacy_summary$mean_min - current$mean_min) > 0.25 ||
    abs(legacy_summary$median_min - current$median_min) > 0.25 ||
    abs(legacy_summary$p95_min - current$p95_min) > 0.25) {
  stop("Tuscaloosa legacy concordance gate failed.", call. = FALSE)
}
if (nrow(bootstrap$ci) != 22L || any(bootstrap$ci$B != 1000L) ||
    any(bootstrap$ci$point_estimate < bootstrap$ci$conf_low |
          bootstrap$ci$point_estimate > bootstrap$ci$conf_high)) {
  stop("Expanded bootstrap gate failed.", call. = FALSE)
}
if (!(infant$T_obs == max(tex$age$T_obs)) ||
    !(infant$T_ex == max(tex$age$T_ex)) ||
    !(toddler$T_min_home > infant$T_min_home)) {
  stop("Age interpretation gate failed.", call. = FALSE)
}

utils::write.csv(
  comparison,
  p03_path("outputs", "tables", "06_tuscaloosa_validation.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  differences,
  p03_path("provenance", "06_tuscaloosa_differences.csv"),
  row.names = FALSE, quote = TRUE
)
utils::write.csv(
  claims,
  p03_path("provenance", "06_synthesis_claim_inventory.csv"),
  row.names = FALSE, quote = TRUE
)

cat("P03 Step 6.1 validation passed. Tuscaloosa concordance:\n")
print(differences)
cat("\nClaim inventory rows:", nrow(claims), "\n")

