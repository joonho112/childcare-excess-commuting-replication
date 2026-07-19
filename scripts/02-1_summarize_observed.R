#!/usr/bin/env Rscript
# =============================================================================
# 02-1_summarize_observed.R -- observed commute distribution and Black Belt map
# =============================================================================
#
# Purpose : Aggregate the observed one-way OSRM travel-time distribution both
#           overall and by age band, funding group, DHR service region, and
#           Black Belt versus the rest of Alabama, and record the 23-county
#           Black Belt definition reused across P03. The distribution it
#           characterizes has mean 13.43 min, median 10.04, and p95 33.47,
#           with 12.2 percent of trips staying inside the home census tract.
#           No child-level value is written outside ignored data/ paths.
#
# Phase   : 2 -- Descriptive
# Reads   : data/analytic/01_dyads.rds, 01_observed_commute.rds,
#           01_dyad_geography.rds, 01_supply.rds;
#           data/interim/01_tiger2020_geographies.rds (TIGER 2020 cache)
# Writes  : data/analytic/02_observed_summary.rds (restricted);
#           outputs/tables/02_observed_distribution.csv;
#           provenance/02_black_belt_definition.csv;
#           headline keys in outputs/key_numbers.csv
# Gate    : public cells with n < 10 suppressed on release; every grouping
#           dimension reconciles to 38,069 dyads; reported quantiles monotone
# Run     : Rscript scripts/02-1_summarize_observed.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

for (package in c("sf", "dplyr", "data.table")) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package required: ", package, call. = FALSE)
  }
}

script_id <- "scripts/02-1_summarize_observed.R"

# Alabama Legislature HJR139 (2025), 23-county inclusive definition.
# https://alison.legislature.state.al.us/files/pdf/SearchableInstruments/2025RS/HJR139-int.pdf
black_belt_counties <- c(
  "Barbour", "Bullock", "Butler", "Choctaw", "Clarke", "Conecuh",
  "Crenshaw", "Dallas", "Greene", "Hale", "Lee", "Lowndes", "Macon",
  "Marengo", "Monroe", "Montgomery", "Perry", "Pickens", "Pike",
  "Russell", "Sumter", "Tuscaloosa", "Wilcox"
)

dyads <- readRDS(p03_path("data", "analytic", "01_dyads.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
tiger <- readRDS(p03_path("data", "interim", "01_tiger2020_geographies.rds"))

# Tag each participating provider with the official 2020 tract that contains
# it, so a trip can later be flagged as staying inside the child's home tract.
provider_index <- sf::st_within(supply, tiger$tracts)
if (any(lengths(provider_index) != 1L)) {
  stop("Every participating provider must match exactly one 2020 tract.",
       call. = FALSE)
}
provider_geography <- data.frame(
  facility_id = as.character(supply$facility_id),
  provider_tract_geoid = as.character(
    tiger$tracts$GEOID[unlist(provider_index, use.names = FALSE)]
  ),
  stringsAsFactors = FALSE
)

analysis <- Reduce(
  function(x, y) merge(x, y, by = "dyad_id", all = FALSE, sort = FALSE),
  list(
    sf::st_drop_geometry(dyads)[, c(
      "dyad_id", "facility_id", "age_band", "funding_group", "home_county",
      "region"
    )],
    observed,
    geography[, c("dyad_id", "tract_geoid")]
  )
)
analysis <- merge(analysis, provider_geography, by = "facility_id",
                  all.x = TRUE, sort = FALSE)
analysis$within_home_tract <- analysis$tract_geoid == analysis$provider_tract_geoid
analysis$black_belt <- ifelse(
  analysis$home_county %in% black_belt_counties,
  "Black Belt (23 counties)", "Rest of Alabama"
)

summarize_group <- function(data, group_name, group_values) {
  work <- data.table::as.data.table(data)
  work[, group_value := as.character(group_values)]
  work[, dimension_value := group_name]
  work[, .(
    n = .N,
    mean_min = mean(travel_time_min),
    sd_min = stats::sd(travel_time_min),
    median_min = stats::median(travel_time_min),
    p75_min = stats::quantile(travel_time_min, .75),
    p90_min = stats::quantile(travel_time_min, .90),
    p95_min = stats::quantile(travel_time_min, .95),
    p99_min = stats::quantile(travel_time_min, .99),
    max_min = max(travel_time_min),
    mean_route_km = mean(route_km),
    pct_over_60 = mean(travel_time_min > 60) * 100,
    pct_over_90 = mean(travel_time_min > 90) * 100,
    pct_over_120 = mean(travel_time_min > 120) * 100,
    pct_within_home_tract = mean(within_home_tract) * 100
  ), by = .(dimension = dimension_value, level = group_value)]
}

overall <- summarize_group(analysis, "overall", rep("All dyads", nrow(analysis)))
by_age <- summarize_group(analysis, "age_band", analysis$age_band)
by_region <- summarize_group(analysis, "DHR_region", analysis$region)
by_funding <- summarize_group(analysis, "funding_group", analysis$funding_group)
by_black_belt <- summarize_group(analysis, "black_belt", analysis$black_belt)
by_county <- summarize_group(analysis, "home_county", analysis$home_county)

observed_summary <- list(
  overall = as.data.frame(overall),
  age = as.data.frame(by_age),
  region = as.data.frame(by_region),
  funding = as.data.frame(by_funding),
  black_belt = as.data.frame(by_black_belt),
  county = as.data.frame(by_county),
  black_belt_definition = black_belt_counties
)

all_summaries <- data.table::rbindlist(
  list(overall, by_age, by_region, by_funding, by_black_belt, by_county),
  use.names = TRUE
)
# Disclosure gate: blank every measure in any cell built from fewer than
# P03_MIN_PUBLIC_CELL (10) children before the table can be released publicly.
public_summary <- as.data.frame(all_summaries)
public_summary$suppressed <- public_summary$n < P03_MIN_PUBLIC_CELL
measure_columns <- setdiff(
  names(public_summary), c("dimension", "level", "n", "suppressed")
)
for (column in measure_columns) {
  public_summary[[column]][public_summary$suppressed] <- NA
}

stopifnot(
  nrow(analysis) == nrow(dyads),
  !anyNA(analysis$provider_tract_geoid),
  sum(overall$n) == nrow(dyads),
  sum(by_age$n) == nrow(dyads),
  sum(by_region$n) == nrow(dyads),
  sum(by_funding$n) == nrow(dyads),
  sum(by_black_belt$n) == nrow(dyads),
  all(overall$median_min <= overall$p90_min),
  all(overall$p90_min <= overall$p95_min),
  all(overall$p95_min <= overall$p99_min)
)

save_analytic(observed_summary, "02_observed_summary.rds", subdir = "analytic")
utils::write.csv(
  public_summary,
  p03_path("outputs", "tables", "02_observed_distribution.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  data.frame(
    county = black_belt_counties,
    definition = "Alabama Legislature HJR139 (2025), inclusive 23-county list",
    source = paste0(
      "https://alison.legislature.state.al.us/files/pdf/",
      "SearchableInstruments/2025RS/HJR139-int.pdf"
    )
  ),
  p03_path("provenance", "02_black_belt_definition.csv"),
  row.names = FALSE, quote = TRUE
)

key_values <- list(
  commute_min_mean = overall$mean_min,
  commute_min_median = overall$median_min,
  commute_p90 = overall$p90_min,
  commute_p95 = overall$p95_min,
  commute_p99 = overall$p99_min,
  commute_max = overall$max_min,
  pct_commute_over_90 = overall$pct_over_90,
  pct_commute_over_120 = overall$pct_over_120,
  pct_within_home_tract = overall$pct_within_home_tract
)
for (key in names(key_values)) {
  unit <- if (grepl("^pct_", key)) "percent" else "minutes"
  append_key_number(key, key_values[[key]], unit, script_id,
                    "Observed fixed-OSRM commute distribution", overwrite = TRUE)
}
for (index in seq_len(nrow(by_age))) {
  key <- paste0(
    "commute_mean_age_",
    gsub("[^a-z0-9]+", "_", tolower(by_age$level[index]))
  )
  append_key_number(key, by_age$mean_min[index], "minutes", script_id,
                    by_age$level[index], overwrite = TRUE)
}

cat("P03 Step 2.1 passed: median/p95/max observed commute =",
    round(overall$median_min, 2), "/", round(overall$p95_min, 2), "/",
    round(overall$max_min, 2), "minutes; within-home-tract =",
    round(overall$pct_within_home_tract, 2), "%.\n")
cat("Age mean minutes:", paste(
  paste(by_age$level, round(by_age$mean_min, 2), sep = "="), collapse = "; "
), "\n")
