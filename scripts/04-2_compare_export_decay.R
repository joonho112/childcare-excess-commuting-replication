#!/usr/bin/env Rscript

# =============================================================================
# 04-2_compare_export_decay.R -- empirical vs. imposed decay; weight export
# =============================================================================
#
# Purpose : Compare the fitted empirical exponential decay with three imposed
#           catchment conventions -- the Luo-Qi three-zone step, a hard 15-min
#           cutoff, and the Davis beta=4 Gaussian -- and export reusable
#           empirical weights (0.35 at 10 min, 0.20 at 15 min, 0.12 at 20 min;
#           5% reach 28.21 min). Also measures the observed travel tail that
#           hard cutoffs discard, statewide and for the Black Belt.
#
# Phase   : 4 -- Decay
# Reads   : data/analytic/04_decay_fits.rds, 01_observed_commute.rds,
#           01_dyad_geography.rds
# Writes  : data/analytic/04_decay_comparison.rds;
#           outputs/tables/04_decay_comparison.csv,
#           04_decay_benchmark_weights.csv, 04_decay_tail_summary.csv;
#           provenance/04_decay_assumption_sources.csv; rows in
#           outputs/decay_params.csv and outputs/key_numbers.csv
# Gate    : all weights in [0,1]; the empirical curve is monotone non-increasing;
#           observed-route rows reconcile to 38,069; the empirical 5% reach
#           exceeds 15 minutes
# Run     : Rscript scripts/04-2_compare_export_decay.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))
source(file.path("R", "fct_decay.R"))

required_packages <- c("data.table")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/04-2_compare_export_decay.R"
fits <- readRDS(p03_path("data", "analytic", "04_decay_fits.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))

overall_best <- fits$fit_summary[
  fits$fit_summary$stratum == "Overall" & fits$fit_summary$best_model,
]
if (nrow(overall_best) != 1L || overall_best$model != "exponential") {
  stop("Expected one overall empirical exponential winner.", call. = FALSE)
}
lambda <- overall_best$decay_parameter

weight_empirical <- function(time) exp(-lambda * time)
weight_luo_qi_p01 <- function(time) {
  ifelse(time <= 5, 1,
         ifelse(time <= 10, 0.68,
                ifelse(time <= 15, 0.22, 0)))
}
weight_hard_15 <- function(time) ifelse(time <= 15, 1, 0)
# Davis, Lee, and Sojourner label this Gaussian; their technical appendix
# states f(t; beta)=exp(-t^beta/1000), beta=4, with a 20-minute catchment.
weight_davis_beta4 <- function(time) {
  ifelse(time <= 20, exp(-(time^4) / 1000), 0)
}

time_grid <- seq(0, 60, by = 0.25)
curves <- data.frame(
  time_min = rep(time_grid, 4),
  specification = rep(
    c(
      "Empirical exponential",
      "Luo-Qi-style step (P01 15-min)",
      "Davis beta=4 (20-min)",
      "Hard cutoff (15-min)"
    ),
    each = length(time_grid)
  ),
  weight = c(
    weight_empirical(time_grid),
    weight_luo_qi_p01(time_grid),
    weight_davis_beta4(time_grid),
    weight_hard_15(time_grid)
  ),
  stringsAsFactors = FALSE
)

benchmark_times <- c(0, 5, 10, 15, 20, 30, 45, 60)
benchmark <- data.frame(
  time_min = benchmark_times,
  empirical_exponential = weight_empirical(benchmark_times),
  luo_qi_style_p01 = weight_luo_qi_p01(benchmark_times),
  davis_beta4 = weight_davis_beta4(benchmark_times),
  hard_cutoff_15 = weight_hard_15(benchmark_times)
)

trapz <- function(x, y) {
  sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)
}
curve_metrics <- data.table::as.data.table(curves)[, .(
  area_0_60 = trapz(time_min, weight),
  area_after_15 = trapz(time_min[time_min >= 15], weight[time_min >= 15]),
  weight_at_10 = weight[time_min == 10],
  weight_at_15 = weight[time_min == 15],
  weight_at_20 = weight[time_min == 20],
  weight_at_30 = weight[time_min == 30],
  first_time_below_0_05 = {
    hit <- time_min[weight <= 0.05]
    if (length(hit)) min(hit) else NA_real_
  }
), by = specification]
curve_metrics[, pct_area_after_15 := 100 * area_after_15 / area_0_60]

# Opportunity-exposure-weighted curve discrepancy over the fitted 0-90 window.
overall_bins <- fits$bins[fits$bins$stratum == "Overall", ]
assumption_at_bins <- data.frame(
  time_mid = overall_bins$time_mid,
  exposure = overall_bins$exposure,
  empirical = weight_empirical(overall_bins$time_mid),
  luo_qi = weight_luo_qi_p01(overall_bins$time_mid),
  davis = weight_davis_beta4(overall_bins$time_mid),
  hard = weight_hard_15(overall_bins$time_mid)
)
weighted_metrics <- do.call(rbind, lapply(
  c("luo_qi", "davis", "hard"), function(name) {
    error <- assumption_at_bins[[name]] - assumption_at_bins$empirical
    data.frame(
      specification = c(
        luo_qi = "Luo-Qi-style step (P01 15-min)",
        davis = "Davis beta=4 (20-min)",
        hard = "Hard cutoff (15-min)"
      )[[name]],
      exposure_weighted_mean_error = stats::weighted.mean(
        error, assumption_at_bins$exposure
      ),
      exposure_weighted_MAE = stats::weighted.mean(
        abs(error), assumption_at_bins$exposure
      ),
      exposure_weighted_assumed_to_empirical_ratio =
        sum(assumption_at_bins$exposure * assumption_at_bins[[name]]) /
        sum(assumption_at_bins$exposure * assumption_at_bins$empirical),
      stringsAsFactors = FALSE
    )
  }
))
curve_metrics <- merge(
  as.data.frame(curve_metrics), weighted_metrics,
  by = "specification", all.x = TRUE
)

# Quantify the observed tail that hard cutoffs omit, using official home-tract
# FIPS for the Black Belt comparison.
routes <- merge(
  observed[, c("dyad_id", "travel_time_min")], geography,
  by = "dyad_id", all.x = TRUE
)
black_belt_fips <- c(
  "005", "011", "013", "023", "025", "035", "041", "047", "063",
  "065", "081", "085", "087", "091", "099", "101", "105", "107",
  "109", "113", "119", "125", "131"
)
routes$home_area <- ifelse(
  substr(routes$tract_geoid, 3, 5) %in% black_belt_fips,
  "Black Belt (23 counties)", "Rest of Alabama"
)
tail_summary <- data.table::as.data.table(routes)[, .(
  n = .N,
  mean_min = mean(travel_time_min),
  pct_over_15 = 100 * mean(travel_time_min > 15),
  pct_over_20 = 100 * mean(travel_time_min > 20),
  pct_over_30 = 100 * mean(travel_time_min > 30),
  pct_over_60 = 100 * mean(travel_time_min > 60)
), by = home_area]
tail_overall <- data.table::as.data.table(routes)[, .(
  home_area = "Overall",
  n = .N,
  mean_min = mean(travel_time_min),
  pct_over_15 = 100 * mean(travel_time_min > 15),
  pct_over_20 = 100 * mean(travel_time_min > 20),
  pct_over_30 = 100 * mean(travel_time_min > 30),
  pct_over_60 = 100 * mean(travel_time_min > 60)
)]
tail_summary <- rbind(tail_overall, tail_summary, fill = TRUE)

effective_5pct_empirical <- -log(0.05) / lambda
stopifnot(
  all(curves$weight >= 0 & curves$weight <= 1),
  all(diff(curves$weight[curves$specification ==
                           "Empirical exponential"]) <= 1e-12),
  abs(weight_davis_beta4(10) - exp(-10^4 / 1000)) < 1e-12,
  abs(weight_empirical(0) - 1) < 1e-12,
  nrow(benchmark) == length(benchmark_times),
  sum(tail_summary$n[tail_summary$home_area != "Overall"]) == 38069L,
  effective_5pct_empirical > 15
)

source_table <- data.frame(
  specification = c(
    "Empirical exponential", "Luo-Qi-style step (P01 15-min)",
    "Davis beta=4 (20-min)", "Hard cutoff (15-min)"
  ),
  formula = c(
    sprintf("exp(-%.12f*t)", lambda),
    "1 if t<=5; 0.68 if 5<t<=10; 0.22 if 10<t<=15; 0 otherwise",
    "exp(-t^4/1000) if t<=20; 0 otherwise",
    "1 if t<=15; 0 otherwise"
  ),
  source = c(
    "P03 opportunity-adjusted revealed-use fit",
    "P01 implementation of Luo-Qi-style three-zone E2SFCA",
    "Davis, Lee & Sojourner IZA DP 11396 technical appendix, pp. 15-16",
    "Conventional unweighted 2SFCA sensitivity"
  ),
  source_url_or_path = c(
    "data/analytic/04_decay_fits.rds",
    "../codebase-P01/scripts/02-3_compute_e2sfca.R",
    "https://docs.iza.org/dp11396.pdf",
    "scripts/04-2_compare_export_decay.R"
  ),
  stringsAsFactors = FALSE
)

save_analytic(
  list(
    curves = curves,
    benchmark = benchmark,
    curve_metrics = curve_metrics,
    tail_summary = as.data.frame(tail_summary),
    sources = source_table,
    recommended = list(
      model = "exponential",
      lambda_per_min = lambda,
      lambda_conf_low = overall_best$decay_conf_low,
      lambda_conf_high = overall_best$decay_conf_high,
      half_life_min = overall_best$half_life_min,
      effective_5pct_min = effective_5pct_empirical,
      hard_cutoff = "No empirically estimated hard cutoff; curve shown to 60 min"
    ),
    interpretation = paste(
      "P01's 15-minute step has similar total 0-60 weight area but reshapes",
      "weight toward 0-10 minutes and assigns zero beyond 15; Davis beta=4",
      "is much steeper. Black Belt-specific observed tails are not larger than",
      "the rest of Alabama, so no rural/Black Belt long-tail claim is made."
    )
  ),
  "04_decay_comparison.rds", subdir = "analytic"
)
utils::write.csv(
  benchmark,
  p03_path("outputs", "tables", "04_decay_benchmark_weights.csv"),
  row.names = FALSE, quote = TRUE
)
utils::write.csv(
  curve_metrics,
  p03_path("outputs", "tables", "04_decay_comparison.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  as.data.frame(tail_summary),
  p03_path("outputs", "tables", "04_decay_tail_summary.csv"),
  row.names = FALSE, quote = TRUE
)
utils::write.csv(
  source_table,
  p03_path("provenance", "04_decay_assumption_sources.csv"),
  row.names = FALSE, quote = TRUE
)

assumed_rows <- list(
  c("assumed_luo_qi_step_p01", "cutoff_min", 15, "minutes",
    "P01 15-minute three-zone implementation"),
  c("assumed_luo_qi_step_p01", "band_0_5", 1, "weight", "right-closed"),
  c("assumed_luo_qi_step_p01", "band_5_10", 0.68, "weight", "right-closed"),
  c("assumed_luo_qi_step_p01", "band_10_15", 0.22, "weight", "right-closed"),
  c("assumed_davis_beta4", "beta", 4, "exponent",
    "f(t)=exp(-t^beta/1000)"),
  c("assumed_davis_beta4", "scale", 1000, "minute^beta",
    "Davis technical appendix"),
  c("assumed_davis_beta4", "cutoff_min", 20, "minutes",
    "Davis technical appendix"),
  c("assumed_hard_cutoff", "cutoff_min", 15, "minutes",
    "P01 primary catchment sensitivity"),
  c("empirical_recommended", "lambda", lambda, "per minute",
    "Opportunity-adjusted exponential AIC winner"),
  c("empirical_recommended", "half_life_min", overall_best$half_life_min,
    "minutes", "Relative weight=0.5"),
  c("empirical_recommended", "effective_5pct_min", effective_5pct_empirical,
    "minutes", "Relative weight=0.05")
)
for (values in assumed_rows) {
  append_decay_param(
    model = values[1], stratum = "Overall", parameter = values[2],
    estimate = values[3], unit = values[4], source_script = script_id,
    note = values[5], overwrite = TRUE
  )
}

append_key_number("decay_empirical_weight_15", weight_empirical(15),
                  "relative weight", script_id, "Overall exponential",
                  overwrite = TRUE)
append_key_number("decay_empirical_weight_20", weight_empirical(20),
                  "relative weight", script_id, "Overall exponential",
                  overwrite = TRUE)
append_key_number("decay_empirical_effective_5pct_min",
                  effective_5pct_empirical, "minutes", script_id,
                  "Overall exponential", overwrite = TRUE)
append_key_number("pct_observed_commutes_over_15",
                  tail_summary$pct_over_15[tail_summary$home_area == "Overall"],
                  "percent", script_id, "Exact attended route",
                  overwrite = TRUE)

cat("P03 Step 4.2 passed. Benchmark weights:\n")
print(benchmark)
cat("Curve metrics:\n")
print(curve_metrics)
cat("Observed tail by official home area:\n")
print(tail_summary)
