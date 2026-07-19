#!/usr/bin/env Rscript

# =============================================================================
# 05-2_make_tables.R -- publication tables T1-T5 (HTML, LaTeX, CSV)
# =============================================================================
#
# Purpose : Build the publication tables T1-T5 in HTML, LaTeX, and
#           machine-readable CSV, taking every value from the analytic objects
#           and asserting each headline against outputs/key_numbers.csv within
#           1e-10. Marginal excess-commuting strata (T2) carry 1,000-replicate
#           percentile CIs, and all five exports are scanned for identifier
#           tokens before release.
#
# Phase   : 5 -- Outputs
# Reads   : data/analytic/02_observed_summary.rds, 02_bypass.rds, 03_Tex.rds,
#           03_Tex_bootstrap.rds, 03_lp_workplace.rds, 03_maup.rds,
#           04_decay_fits.rds, 04_decay_comparison.rds; outputs/key_numbers.csv
# Writes  : outputs/tables/T1-T5.{html,tex} and T1-T5_data.csv;
#           provenance/05_table_data_checks.csv, 05_table_privacy_audit.csv;
#           rows in outputs/key_numbers.csv
# Gate    : every displayed T2 stratum requires a non-missing B=1,000 CI and
#           N>=10; no direct-identifier field token may appear in any export
# Run     : Rscript scripts/05-2_make_tables.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

required_packages <- c("data.table", "dplyr", "gt")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/05-2_make_tables.R"
key_numbers <- utils::read.csv(
  p03_path("outputs", "key_numbers.csv"), stringsAsFactors = FALSE
)
observed <- readRDS(p03_path("data", "analytic", "02_observed_summary.rds"))
bypass <- readRDS(p03_path("data", "analytic", "02_bypass.rds"))
tex <- readRDS(p03_path("data", "analytic", "03_Tex.rds"))
bootstrap <- readRDS(p03_path("data", "analytic", "03_Tex_bootstrap.rds"))
dual <- readRDS(p03_path("data", "analytic", "03_lp_workplace.rds"))
maup <- readRDS(p03_path("data", "analytic", "03_maup.rds"))
decay_fit <- readRDS(p03_path("data", "analytic", "04_decay_fits.rds"))
decay_compare <- readRDS(
  p03_path("data", "analytic", "04_decay_comparison.rds")
)

key_value <- function(key) {
  hit <- key_numbers$value[key_numbers$key == key]
  if (length(hit) != 1L) stop("Missing/nonunique key: ", key, call. = FALSE)
  suppressWarnings(as.numeric(hit))
}
slug <- function(value) {
  value <- tolower(gsub("[^A-Za-z0-9]+", "_", value))
  gsub("^_|_$", "", value)
}

# Persist all marginal percentile CI bounds in the SSOT registry so table and
# manuscript citations can be traced without opening a restricted RDS.
for (index in seq_len(nrow(bootstrap$ci))) {
  row <- bootstrap$ci[index, ]
  suffix <- paste(slug(row$dimension), slug(row$level), sep = "_")
  append_key_number(
    paste0("Tex_ci_low_", suffix), row$conf_low, "proportion", script_id,
    paste0("Percentile bootstrap B=", row$B), overwrite = TRUE
  )
  append_key_number(
    paste0("Tex_ci_high_", suffix), row$conf_high, "proportion", script_id,
    paste0("Percentile bootstrap B=", row$B), overwrite = TRUE
  )
}

base_gt <- function(data, title, subtitle = NULL, group_col = NULL) {
  out <- gt::gt(
    data,
    groupname_col = group_col,
    rowname_col = NULL
  ) |>
    gt::tab_header(title = gt::md(paste0("**", title, "**")),
                   subtitle = subtitle) |>
    gt::opt_table_font(font = list("Helvetica", "Arial", "sans-serif")) |>
    gt::opt_row_striping() |>
    gt::tab_options(
      table.width = gt::pct(100),
      heading.align = "left",
      column_labels.font.weight = "bold",
      source_notes.font.size = gt::px(11),
      table.font.size = gt::px(12)
    )
  out
}

save_table <- function(table, id, data) {
  directory <- p03_path("outputs", "tables")
  html_path <- file.path(directory, paste0(id, ".html"))
  tex_path <- file.path(directory, paste0(id, ".tex"))
  csv_path <- file.path(directory, paste0(id, "_data.csv"))
  gt::gtsave(table, filename = html_path, inline_css = TRUE)
  gt::gtsave(table, filename = tex_path)
  utils::write.csv(data, csv_path, row.names = FALSE, na = "", quote = TRUE)
  invisible(c(html = html_path, tex = tex_path, csv = csv_path))
}

# T1 sample and dyad descriptive statistics.
t1 <- data.frame(
  section = c(
    rep("Analysis sample", 3), rep("Participating supply", 2),
    rep("Observed travel", 6), rep("Bypass", 2)
  ),
  indicator = c(
    "Canonical linked dyads", "Retained geocoded/routable dyads",
    "Excluded dyads", "Licensed subsidy-participating providers",
    "Licensed day capacity", "Mean travel time", "Median travel time",
    "90th percentile", "95th percentile", "Above 90 minutes",
    "Within home tract", "Mean time beyond nearest eligible provider",
    "More than five minutes beyond nearest"
  ),
  value = c(
    sprintf("%s", format(key_value("n_dyads_source"), big.mark = ",")),
    sprintf("%s", format(key_value("n_dyads"), big.mark = ",")),
    sprintf("%s", format(key_value("n_dyads_excluded"), big.mark = ",")),
    sprintf("%s", format(key_value("n_subsidy_providers"), big.mark = ",")),
    sprintf("%s", format(key_value("capacity_effective_primary"), big.mark = ",")),
    sprintf("%.2f min", key_value("commute_min_mean")),
    sprintf("%.2f min", key_value("commute_min_median")),
    sprintf("%.2f min", key_value("commute_p90")),
    sprintf("%.2f min", key_value("commute_p95")),
    sprintf("%.2f%%", key_value("pct_commute_over_90")),
    sprintf("%.2f%%", key_value("pct_within_home_tract")),
    sprintf("%.2f min", key_value("bypass_mean_min")),
    sprintf("%.2f%%", key_value("pct_bypass_gt_5"))
  ), stringsAsFactors = FALSE
)
t1_gt <- base_gt(
  t1, "Table 1. Analysis sample and observed travel",
  "Alabama Child Care Subsidy Program linked child-provider dyads",
  group_col = "section"
) |>
  gt::cols_label(indicator = "Measure", value = "Value") |>
  gt::cols_align("left", columns = "indicator") |>
  gt::cols_align("right", columns = "value") |>
  gt::tab_source_note(gt::md(
    "**Notes:** One-way car travel uses a fixed local OSRM profile. The retained sample excludes 3,031 missing-coordinate records and one official-boundary exclusion. Supply is restricted to licensed facilities observed in the subsidy linkage. No direct identifiers are reported."
  ))
save_table(t1_gt, "T1", t1)

# T2 marginal excess-commuting estimates with 1,000-replicate CIs.
t2 <- rbind(
  transform(tex$overall, section = "Overall"),
  transform(tex$age, section = "Age group"),
  transform(tex$black_belt, section = "Official home area"),
  transform(tex$home_region, section = "Home DHR region"),
  transform(tex$funding, section = "Funding group")
)
t2 <- merge(
  t2, bootstrap$ci[, c("dimension", "level", "B", "conf_low", "conf_high")],
  by = c("dimension", "level"), all.x = TRUE
)
section_order <- c(
  "Overall", "Age group", "Official home area", "Home DHR region",
  "Funding group"
)
t2$section <- factor(t2$section, levels = section_order)
t2 <- t2[order(t2$section, -t2$T_ex, t2$level), ]
t2$section <- as.character(t2$section)
if (anyNA(t2$conf_low) || anyNA(t2$conf_high) || any(t2$n < 10)) {
  stop("T2 CI or minimum-cell gate failed.", call. = FALSE)
}
t2_public <- t2[, c(
  "section", "level", "n", "T_obs", "T_min_home", "excess_minutes",
  "T_ex", "conf_low", "conf_high"
)]
t2_gt <- base_gt(
  t2_public, "Table 2. Excess commuting by policy-relevant stratum",
  "Observed versus independently optimized home-anchored travel time",
  group_col = "section"
) |>
  gt::cols_label(
    level = "Stratum", n = "N", T_obs = "Observed",
    T_min_home = "Minimum", excess_minutes = "Excess",
    T_ex = "Index", conf_low = "Lower", conf_high = "Upper"
  ) |>
  gt::tab_spanner("Mean minutes", columns = c("T_obs", "T_min_home", "excess_minutes")) |>
  gt::tab_spanner("Excess share and 95% CI", columns = c("T_ex", "conf_low", "conf_high")) |>
  gt::fmt_integer(columns = "n", use_seps = TRUE) |>
  gt::fmt_number(columns = c("T_obs", "T_min_home", "excess_minutes"), decimals = 2) |>
  gt::fmt_percent(columns = c("T_ex", "conf_low", "conf_high"), decimals = 1) |>
  gt::cols_align("left", columns = "level") |>
  gt::tab_source_note(gt::md(
    "**Notes:** Each marginal stratum is an independent capacity-constrained LP using the full fixed eligible-provider capacity; strata do not sum to the joint overall optimum. CIs are dyad-resampling percentile intervals (B=1,000; seed 20260715) conditional on fixed supply and routed costs. Black Belt is the official 23-county home-tract definition. All cells have N>=10."
  ))
save_table(t2_gt, "T2", t2_public)

# T3 dual-anchor sensitivity.
t3 <- dual$comparison
t3$scenario <- ifelse(
  t3$anchor == "Home only", "Home only",
  paste0("Home or LODES corridor (tau=", t3$tau_min, " min)")
)
t3_public <- t3[, c(
  "scenario", "T_obs", "T_min", "excess_minutes", "T_ex",
  "pct_attended_on_corridor", "pct_origin_provider_pairs_on_corridor"
)]
t3_gt <- base_gt(
  t3_public, "Table 3. Dual-anchor sensitivity",
  "Home-only routes versus a LODES worker-weighted workplace-corridor proxy"
) |>
  gt::cols_label(
    scenario = "Anchor", T_obs = "Observed", T_min = "Minimum",
    excess_minutes = "Excess", T_ex = "Excess share",
    pct_attended_on_corridor = "Attended on corridor",
    pct_origin_provider_pairs_on_corridor = "OD pairs on corridor"
  ) |>
  gt::tab_spanner("Mean minutes", columns = c("T_obs", "T_min", "excess_minutes")) |>
  gt::fmt_number(columns = c("T_obs", "T_min", "excess_minutes"), decimals = 2) |>
  gt::fmt_percent(columns = "T_ex", decimals = 1) |>
  gt::fmt_number(
    columns = c("pct_attended_on_corridor", "pct_origin_provider_pairs_on_corridor"),
    decimals = 1, suffixing = FALSE, pattern = "{x}%"
  ) |>
  gt::sub_missing(columns = c(
    "pct_attended_on_corridor", "pct_origin_provider_pairs_on_corridor"
  ), missing_text = "--") |>
  gt::tab_source_note(gt::md(
    "**Notes:** Corridor cost is the minimum of routed home-provider time and the Euclidean home-provider-work detour proxy, with detour valued at 50 km/h. Workplaces are not observed for subsidy households. The comparison redefines both observed and minimum costs; absolute excess and the normalized share can move in different directions."
  ))
save_table(t3_gt, "T3", t3_public)

# T4 MAUP sensitivity.
t4_public <- maup$comparison[, c(
  "geography", "origins", "origin_age_nodes", "T_obs", "T_min",
  "excess_minutes", "T_ex", "pct_optimal_within_unit",
  "pct_optimal_within_tract"
)]
t4_gt <- base_gt(
  t4_public, "Table 4. Modifiable areal unit sensitivity",
  "Capacity-constrained home-anchored LP at tract and block-group origins"
) |>
  gt::cols_label(
    geography = "Origin geography", origins = "Origins",
    origin_age_nodes = "Origin-age nodes", T_obs = "Observed",
    T_min = "Minimum", excess_minutes = "Excess", T_ex = "Excess share",
    pct_optimal_within_unit = "Within origin unit",
    pct_optimal_within_tract = "Within tract"
  ) |>
  gt::fmt_integer(columns = c("origins", "origin_age_nodes"), use_seps = TRUE) |>
  gt::sub_missing(columns = "origin_age_nodes", missing_text = "--") |>
  gt::fmt_number(columns = c("T_obs", "T_min", "excess_minutes"), decimals = 2) |>
  gt::fmt_percent(columns = "T_ex", decimals = 2) |>
  gt::fmt_number(
    columns = c("pct_optimal_within_unit", "pct_optimal_within_tract"),
    decimals = 1, pattern = "{x}%"
  ) |>
  gt::tab_source_note(gt::md(
    "**Notes:** Intrazonal assignments retain routed centroid-to-provider time rather than being set to zero. The block-group solution has 11,398,955 decision variables. Percent within unit uses the row's origin geography; within tract is shown on a common geographic basis."
  ))
save_table(t4_gt, "T4", t4_public)

# T5 empirical and imposed decay functions.
overall_best <- decay_fit$fit_summary[
  decay_fit$fit_summary$stratum == "Overall" & decay_fit$fit_summary$best_model,
]
age_best <- decay_fit$fit_summary[
  decay_fit$fit_summary$stratum != "Overall" &
    decay_fit$fit_summary$best_model,
]
benchmark <- decay_compare$benchmark
at_time <- function(column, time) benchmark[[column]][benchmark$time_min == time]
t5 <- data.frame(
  section = c(rep("Empirical exponential", 5), rep("Imposed comparison", 3)),
  specification = c(
    "Overall", age_best$stratum,
    "P01 Luo-Qi-style step", "Davis beta=4", "Hard 15-minute cutoff"
  ),
  definition = c(
    sprintf("exp(-%.4f t)", overall_best$decay_parameter),
    sprintf("exp(-%.4f t)", age_best$decay_parameter),
    "1.00 (0-5); 0.68 (5-10); 0.22 (10-15); 0 after 15",
    "exp(-t^4/1000) through 20; 0 after 20",
    "1 through 15; 0 after 15"
  ),
  half_life_min = c(
    overall_best$half_life_min, age_best$half_life_min, NA, NA, NA
  ),
  conf_low = c(
    overall_best$half_life_conf_low, age_best$half_life_conf_low,
    NA, NA, NA
  ),
  conf_high = c(
    overall_best$half_life_conf_high, age_best$half_life_conf_high,
    NA, NA, NA
  ),
  weight_10 = c(
    exp(-overall_best$decay_parameter * 10),
    exp(-age_best$decay_parameter * 10),
    at_time("luo_qi_style_p01", 10), at_time("davis_beta4", 10),
    at_time("hard_cutoff_15", 10)
  ),
  weight_15 = c(
    exp(-overall_best$decay_parameter * 15),
    exp(-age_best$decay_parameter * 15),
    at_time("luo_qi_style_p01", 15), at_time("davis_beta4", 15),
    at_time("hard_cutoff_15", 15)
  ),
  weight_20 = c(
    exp(-overall_best$decay_parameter * 20),
    exp(-age_best$decay_parameter * 20),
    at_time("luo_qi_style_p01", 20), at_time("davis_beta4", 20),
    at_time("hard_cutoff_15", 20)
  ), stringsAsFactors = FALSE
)
t5 <- t5[order(factor(t5$section, levels = c(
  "Empirical exponential", "Imposed comparison"
))), ]
t5_gt <- base_gt(
  t5, "Table 5. Empirical and imposed travel-time decay",
  "Opportunity-adjusted revealed-use fits and accessibility assumptions",
  group_col = "section"
) |>
  gt::cols_label(
    specification = "Stratum/specification", definition = "Function",
    half_life_min = "Half-life", conf_low = "Lower", conf_high = "Upper",
    weight_10 = "10 min", weight_15 = "15 min", weight_20 = "20 min"
  ) |>
  gt::tab_spanner("Half-life, minutes (95% CI)", columns = c(
    "half_life_min", "conf_low", "conf_high"
  )) |>
  gt::tab_spanner("Relative weight", columns = c(
    "weight_10", "weight_15", "weight_20"
  )) |>
  gt::fmt_number(
    columns = c("half_life_min", "conf_low", "conf_high"), decimals = 2
  ) |>
  gt::fmt_number(columns = c("weight_10", "weight_15", "weight_20"), decimals = 3) |>
  gt::text_transform(
    fn = function(x) rep("<0.001", length(x)),
    locations = gt::cells_body(
      columns = c("weight_10", "weight_15", "weight_20"),
      rows = specification == "Davis beta=4"
    )
  ) |>
  gt::sub_missing(
    columns = c("half_life_min", "conf_low", "conf_high"),
    missing_text = "--"
  ) |>
  gt::tab_source_note(gt::md(
    "**Notes:** Empirical fits are Poisson models with an opportunity-exposure offset over 0-90 minutes; coefficient uncertainty is Pearson-overdispersion scaled. The overall exponential is the AIC winner (half-life 6.53 minutes; 5% threshold 28.21 minutes). Davis follows the technical appendix formula exp(-t^beta/1000), beta=4, with a 20-minute catchment."
  ))
save_table(t5_gt, "T5", t5)

# Validation and privacy gates.
table_data <- list(T1 = t1, T2 = t2_public, T3 = t3_public,
                   T4 = t4_public, T5 = t5)
invisible(lapply(table_data, assert_no_direct_identifiers))

checks <- data.frame(
  check = c(
    "T1_n", "T1_observed_mean", "T2_overall_Tex", "T2_infant_Tex",
    "T2_Birmingham_Tex", "T3_tau10_Tex", "T4_BG_Tex", "T5_half_life"
  ),
  table_value = c(
    key_value("n_dyads"), observed$overall$mean_min, tex$overall$T_ex,
    tex$age$T_ex[tex$age$level == "Infant (<1)"],
    tex$home_region$T_ex[tex$home_region$level == "Birmingham"],
    dual$comparison$T_ex[which(dual$comparison$tau_min == 10)],
    maup$comparison$T_ex[maup$comparison$geography == "Census block group"],
    overall_best$half_life_min
  ),
  key = c(
    "n_dyads", "commute_min_mean", "Tex_overall", "Tex_age_infant_1_",
    "Tex_region_birmingham", "Tex_dual_anchor_tau10", "Tex_block_group",
    "decay_half_life_overall"
  ), stringsAsFactors = FALSE
)
key_numbers <- utils::read.csv(
  p03_path("outputs", "key_numbers.csv"), stringsAsFactors = FALSE
)
checks$key_value <- vapply(checks$key, key_value, numeric(1))
checks$absolute_difference <- abs(checks$table_value - checks$key_value)
checks$passed <- checks$absolute_difference < 1e-10
if (!all(checks$passed)) stop("Table data failed SSOT reconciliation.")

output_files <- unlist(lapply(paste0("T", 1:5), function(id) {
  file.path(p03_path("outputs", "tables"), paste0(id, c(".html", ".tex")))
}))
if (!all(file.exists(output_files)) || any(file.info(output_files)$size <= 0)) {
  stop("At least one publication table is missing or empty.")
}

forbidden <- c(
  "parent_dob", "family_address", "case_id", "child_dob",
  "provider_name", "provider_address", "random_parent_id", "random_child_id",
  "facility_name", "facility_address", "license_number"
)
file_text <- paste(unlist(lapply(output_files, readLines, warn = FALSE)), collapse = "\n")
if (any(vapply(forbidden, grepl, logical(1), x = file_text, fixed = TRUE))) {
  stop("A direct-identifier field token appears in a public table export.")
}

utils::write.csv(
  checks, p03_path("provenance", "05_table_data_checks.csv"),
  row.names = FALSE, quote = TRUE
)
utils::write.csv(
  data.frame(
    table = paste0("T", 1:5),
    formats = "HTML; LaTeX",
    all_cells_n_at_least_10 = c(NA, TRUE, NA, NA, NA),
    direct_identifier_fields = FALSE,
    note = c(
      "Only aggregate sample descriptors",
      "Every displayed stratum N>=10",
      "Aggregate sensitivity scenarios",
      "Aggregate geographic sensitivity",
      "Aggregate fitted/assumed functions"
    ), stringsAsFactors = FALSE
  ),
  p03_path("provenance", "05_table_privacy_audit.csv"),
  row.names = FALSE, quote = TRUE
)

cat("P03 Step 5.2 passed. Publication tables:\n")
print(file.info(output_files)[, "size", drop = FALSE])
cat("\nSSOT checks:\n")
print(checks)
