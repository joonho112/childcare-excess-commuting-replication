#!/usr/bin/env Rscript

# =============================================================================
# 04-1_fit_decay.R -- opportunity-adjusted travel-time decay of subsidy use
# =============================================================================
#
# Purpose : Fit the empirical travel-time decay of revealed subsidy use,
#           adjusting for the age-eligible opportunities reachable in each
#           5-minute bin. Utilization per opportunity is modeled with a Poisson
#           log-offset GLM, and exponential, power, and Gaussian forms are
#           compared by AIC. The exponential wins overall (half-life 6.53 min);
#           the same fit is repeated for each age stratum.
#
# Phase   : 4 -- Decay
# Reads   : data/analytic/01_dyads.rds, 01_dyad_geography.rds,
#           01_observed_commute.rds, 01_demand_tract.rds, 01_supply.rds,
#           01_od_candidate.rds
# Writes  : data/analytic/04_decay_fits.rds;
#           outputs/tables/04_decay_fit_summary.csv, 04_decay_bin_data.csv;
#           rows in outputs/decay_params.csv and outputs/key_numbers.csv
# Gate    : fit window 0 <= routed minutes < 90; each stratum has exactly one
#           minimum-AIC winner with a positive decay parameter; the fit/tail
#           split reconciles to 38,069 dyads
# Run     : Rscript scripts/04-1_fit_decay.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))
source(file.path("R", "fct_decay.R"))

required_packages <- c("sf", "dplyr", "data.table")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/04-1_fit_decay.R"
FIT_MAX_MIN <- 90
BIN_WIDTH_MIN <- 5

dyads <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_dyads.rds")
))
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
demand <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_demand_tract.rds")
))
supply <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_supply.rds")
))
candidate <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))

age_levels <- c(
  "Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)",
  "School-age (6+)"
)
strata <- c("Overall", age_levels)
bin_ids <- seq.int(0L, FIT_MAX_MIN / BIN_WIDTH_MIN - 1L)

observed_dyad <- merge(
  dyads[, c("dyad_id", "age_band")],
  geography[, c("dyad_id", "tract_geoid")], by = "dyad_id", all.x = TRUE
)
observed_dyad <- merge(
  observed_dyad, observed[, c("dyad_id", "travel_time_min")],
  by = "dyad_id", all.x = TRUE
)
observed_dyad$age_band <- as.character(observed_dyad$age_band)
observed_dyad$in_fit_window <- observed_dyad$travel_time_min < FIT_MAX_MIN
observed_dyad$bin_id <- floor(observed_dyad$travel_time_min / BIN_WIDTH_MIN)

nodes <- demand |>
  dplyr::group_by(origin_id, age_band) |>
  dplyr::summarise(demand_n = sum(demand_n), .groups = "drop")
nodes$age_band <- as.character(nodes$age_band)
nodes <- data.table::as.data.table(nodes)

candidate <- candidate[
  origin_level == "tract" & routing_status == "ok" &
    travel_time_min < FIT_MAX_MIN
]
candidate[, bin_id := floor(travel_time_min / BIN_WIDTH_MIN)]
eligibility <- list(
  `Infant (<1)` = supply$facility_id[supply$eligible_infant_toddler],
  `Toddler (1-<3)` = supply$facility_id[supply$eligible_infant_toddler],
  `Preschool (3-<6)` = supply$facility_id[supply$eligible_preschool],
  `School-age (6+)` = supply$facility_id[supply$eligible_school_age]
)

# Opportunity exposure per 5-minute bin: sum origin-age demand over every
# age-eligible routed provider reachable from each origin. This denominator
# converts raw attended-provider counts into a utilization-per-opportunity rate.
exposure_list <- lapply(age_levels, function(age_label) {
  age_nodes <- nodes[age_band == age_label, .(origin_id, demand_n)]
  age_candidate <- candidate[facility_id %in% eligibility[[age_label]],
                             .(origin_id, bin_id)]
  joined <- merge(age_candidate, age_nodes, by = "origin_id", all = FALSE)
  out <- joined[, .(
    exposure = sum(demand_n),
    opportunity_pairs = .N,
    demand_origins = data.table::uniqueN(origin_id)
  ), by = bin_id]
  out[, stratum := age_label]
  out
})
exposure_age <- data.table::rbindlist(exposure_list)
exposure_overall <- exposure_age[, .(
  exposure = sum(exposure),
  opportunity_pairs = sum(opportunity_pairs),
  demand_origins = NA_integer_
), by = bin_id]
exposure_overall[, stratum := "Overall"]
exposure <- rbind(exposure_overall, exposure_age, fill = TRUE)

observed_list <- lapply(strata, function(stratum_label) {
  subset <- observed_dyad[
    observed_dyad$in_fit_window &
      (stratum_label == "Overall" |
         observed_dyad$age_band == stratum_label),
  ]
  out <- data.table::as.data.table(subset)[, .(observed_n = .N), by = bin_id]
  out[, stratum := stratum_label]
  out
})
observed_bins <- data.table::rbindlist(observed_list)

grid <- data.table::CJ(stratum = strata, bin_id = bin_ids, unique = TRUE)
bins <- merge(grid, exposure, by = c("stratum", "bin_id"), all.x = TRUE)
bins <- merge(bins, observed_bins, by = c("stratum", "bin_id"), all.x = TRUE)
bins[is.na(observed_n), observed_n := 0L]
bins[is.na(exposure), exposure := 0]
bins[, time_mid := (bin_id + 0.5) * BIN_WIDTH_MIN]
bins[, utilization_rate := observed_n / exposure]
bins[, observed_share := observed_n / sum(observed_n), by = stratum]
if (any(bins$exposure <= 0)) {
  stop("At least one fitted stratum-bin lacks opportunity exposure.")
}

fit_one <- function(stratum_label, model_name) {
  data <- as.data.frame(bins[stratum == stratum_label])
  formula <- switch(
    model_name,
    exponential = observed_n ~ time_mid + offset(log(exposure)),
    power = observed_n ~ log(time_mid + 1) + offset(log(exposure)),
    gaussian = observed_n ~ I(time_mid^2) + offset(log(exposure))
  )
  fit <- stats::glm(formula, data = data, family = stats::poisson())
  slope <- stats::coef(fit)[2]
  dispersion <- sum(stats::residuals(fit, type = "pearson")^2) /
    stats::df.residual(fit)
  slope_se <- sqrt(stats::vcov(fit)[2, 2]) * sqrt(max(1, dispersion))
  decay <- -unname(slope)
  decay_low <- -(slope + stats::qnorm(0.975) * slope_se)
  decay_high <- -(slope - stats::qnorm(0.975) * slope_se)
  if (!is.finite(decay) || decay <= 0) {
    stop("Non-decaying fit for ", stratum_label, "/", model_name)
  }
  fitted_rate <- stats::predict(
    fit, newdata = transform(data, exposure = 1), type = "response"
  )
  observed_log_rate <- log((data$observed_n + 0.5) / data$exposure)
  rmse_log_rate <- sqrt(mean((observed_log_rate - log(fitted_rate))^2))
  list(
    fit = fit,
    row = data.frame(
      stratum = stratum_label,
      model = model_name,
      amplitude = exp(stats::coef(fit)[1]),
      decay_parameter = decay,
      decay_conf_low = decay_low,
      decay_conf_high = decay_high,
      half_life_min = decay_half_life(model_name, decay),
      half_life_conf_low = decay_half_life(model_name, decay_high),
      half_life_conf_high = decay_half_life(model_name, decay_low),
      AIC = stats::AIC(fit),
      rmse_log_rate = rmse_log_rate,
      dispersion = dispersion,
      observed_in_fit = sum(data$observed_n),
      exposure_in_fit = sum(data$exposure),
      bins = nrow(data),
      stringsAsFactors = FALSE
    )
  )
}

fit_objects <- list()
summary_rows <- list()
counter <- 1L
for (stratum_label in strata) {
  for (model_name in c("exponential", "power", "gaussian")) {
    result <- fit_one(stratum_label, model_name)
    fit_objects[[paste(stratum_label, model_name, sep = "|")]] <- result$fit
    summary_rows[[counter]] <- result$row
    counter <- counter + 1L
  }
}
fit_summary <- data.table::rbindlist(summary_rows)
fit_summary[, delta_AIC := AIC - min(AIC), by = stratum]
fit_summary[, best_model := delta_AIC < 1e-8]

curve_grid <- data.table::CJ(
  stratum = strata,
  model = c("exponential", "power", "gaussian"),
  time_min = seq(0, 120, by = 0.5),
  unique = TRUE
)
curve_grid <- merge(
  curve_grid,
  fit_summary[, .(stratum, model, decay_parameter, amplitude,
                  best_model, delta_AIC)],
  by = c("stratum", "model"), all.x = TRUE
)
curve_grid[, relative_weight := mapply(
  decay_relative_weight, model, time_min, decay_parameter
)]
curve_grid[, predicted_utilization_rate := amplitude * relative_weight]

excluded <- data.table::data.table(
  stratum = "Overall",
  excluded_n = sum(observed_dyad$travel_time_min >= FIT_MAX_MIN),
  excluded_pct = 100 *
    mean(observed_dyad$travel_time_min >= FIT_MAX_MIN)
)
excluded_age <- data.table::as.data.table(observed_dyad)[
  travel_time_min >= FIT_MAX_MIN,
  .(excluded_n = .N,
    excluded_pct = 100 * .N /
      sum(observed_dyad$age_band == unique(age_band))),
  by = .(stratum = age_band)
]
excluded <- rbind(excluded, excluded_age, fill = TRUE)

stopifnot(
  nrow(fit_summary) == length(strata) * 3L,
  all(fit_summary$decay_parameter > 0),
  all(is.finite(fit_summary$AIC)),
  all(fit_summary[, sum(best_model), by = stratum]$V1 == 1L),
  sum(observed_dyad$travel_time_min < FIT_MAX_MIN) +
    sum(observed_dyad$travel_time_min >= FIT_MAX_MIN) == 38069L,
  all(curve_grid$relative_weight > 0 & curve_grid$relative_weight <= 1)
)

save_analytic(
  list(
    bins = as.data.frame(bins),
    fit_summary = as.data.frame(fit_summary),
    curves = as.data.frame(curve_grid),
    fits = fit_objects,
    excluded_tail = as.data.frame(excluded),
    definition = list(
      fit_window = "0 <= routed minutes < 90",
      bins = "5-minute bins; midpoint used in model",
      observed = "Exact-home to attended-provider fixed OSRM time",
      exposure = paste(
        "Sum of origin-age dyad demand across age-eligible routed provider",
        "opportunities in each tract-centroid time bin"
      ),
      likelihood = paste(
        "Poisson GLM with log(exposure) offset; coefficient SE scaled by",
        "Pearson overdispersion; AIC remains Poisson likelihood AIC"
      ),
      tail = paste(
        "Fit excludes >=90 minutes because the 165-km straight-line candidate",
        "prefilter was only proven complete for routed times <=90 minutes"
      )
    )
  ),
  "04_decay_fits.rds", subdir = "analytic"
)
utils::write.csv(
  as.data.frame(fit_summary),
  p03_path("outputs", "tables", "04_decay_fit_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
# Disclosure: the long right-tail bins can hold fewer than P03_MIN_PUBLIC_CELL
# observed dyads. Suppress the small-cell observed count and everything derived
# from it in the released bin table; the aggregate opportunity denominators
# (exposure, opportunity_pairs, demand_origins) are retained.
bins_public <- as.data.frame(bins)
.small_bin <- is.na(bins_public$observed_n) |
  bins_public$observed_n < P03_MIN_PUBLIC_CELL
bins_public$suppressed <- .small_bin
for (.col in c("observed_n", "utilization_rate", "observed_share")) {
  bins_public[[.col]][.small_bin] <- NA
}
utils::write.csv(
  bins_public,
  p03_path("outputs", "tables", "04_decay_bin_data.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

for (index in seq_len(nrow(fit_summary))) {
  row <- fit_summary[index]
  append_decay_param(
    model = paste0("empirical_", row$model),
    stratum = row$stratum,
    parameter = "decay_parameter",
    estimate = row$decay_parameter,
    conf_low = row$decay_conf_low,
    conf_high = row$decay_conf_high,
    unit = ifelse(row$model == "gaussian", "per minute^2",
                  ifelse(row$model == "exponential", "per minute", "exponent")),
    source_script = script_id,
    note = paste0("Opportunity-adjusted Poisson; delta AIC=",
                  round(row$delta_AIC, 3)),
    overwrite = TRUE
  )
  append_decay_param(
    model = paste0("empirical_", row$model),
    stratum = row$stratum,
    parameter = "half_life_min",
    estimate = row$half_life_min,
    conf_low = row$half_life_conf_low,
    conf_high = row$half_life_conf_high,
    unit = "minutes",
    source_script = script_id,
    note = "Time at relative utilization weight 0.5",
    overwrite = TRUE
  )
}

best_overall <- fit_summary[stratum == "Overall" & best_model]
append_key_number("decay_best_model_overall", best_overall$model, "model",
                  script_id, "Minimum Poisson AIC", overwrite = TRUE)
append_key_number("decay_half_life_overall", best_overall$half_life_min,
                  "minutes", script_id, best_overall$model, overwrite = TRUE)
append_key_number("decay_fit_tail_excluded_n",
                  sum(observed_dyad$travel_time_min >= FIT_MAX_MIN),
                  "dyads", script_id, ">=90 minutes", overwrite = TRUE)

cat("P03 Step 4.1 passed. Overall fit ranking:\n")
print(fit_summary[stratum == "Overall"][order(AIC)])
cat("Best model and half-life by stratum:\n")
print(fit_summary[best_model == TRUE, .(
  stratum, model, decay_parameter, half_life_min, AIC, dispersion
)])
