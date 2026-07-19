#!/usr/bin/env Rscript
# =============================================================================
# 03-2_compute_excess_commuting.R -- excess-commuting index T_ex by stratum
# =============================================================================
#
# Purpose : Combine observed commutes with the home-anchored LP floor to form
#           the excess-commuting index T_ex = (T_obs - T_min) / T_obs,
#           statewide and by age, funding group, DHR region, and Black Belt.
#           Statewide T_ex is 59.80 percent (8.03 excess minutes). Each
#           stratum is solved as an INDEPENDENT marginal LP -- its own demand
#           against the full fixed provider capacity -- rather than a split of
#           the joint optimum, so every stratum's T_min is identifiable and
#           aligns with the bootstrap estimand in Step 3.5.
#
# Phase   : 3 -- Excess commuting
# Reads   : data/analytic/03_lp_home.rds, 01_demand_tract.rds, 01_dyads.rds,
#           01_dyad_geography.rds, 01_observed_commute.rds,
#           02_observed_summary.rds, 01_supply.rds, 01_od_candidate.rds;
#           data/interim/01_tiger2020_geographies.rds
# Writes  : data/analytic/03_Tex.rds (restricted);
#           outputs/tables/03_Tex_strata.csv,
#           03_Tex_cross_public.csv (cells with n < 10 masked);
#           headline keys in outputs/key_numbers.csv
# Gate    : observed and optimal counts reconcile in every marginal stratum;
#           the proportional funding decomposition preserves each origin-age
#           LP flow exactly; every marginal T_ex lies in [0,1]; public cross
#           cells with n < 10 masked
# Run     : Rscript scripts/03-2_compute_excess_commuting.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

required_packages <- c("sf", "dplyr", "data.table", "transport")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/03-2_compute_excess_commuting.R"

lp <- readRDS(p03_path("data", "analytic", "03_lp_home.rds"))
demand <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_demand_tract.rds")
))
dyads <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_dyads.rds")
))
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
observed_summary <- readRDS(
  p03_path("data", "analytic", "02_observed_summary.rds")
)
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
candidate <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))
tiger <- readRDS(p03_path("data", "interim", "01_tiger2020_geographies.rds"))

black_belt_fips <- c(
  "005", "011", "013", "023", "025", "035", "041", "047", "063",
  "065", "081", "085", "087", "091", "099", "101", "105", "107",
  "109", "113", "119", "125", "131"
)

tex <- function(observed_minutes, minimum_minutes) {
  (observed_minutes - minimum_minutes) / observed_minutes
}

summarise_optimal <- function(data, dimension, level) {
  data.frame(
    dimension = dimension,
    level = level,
    n = sum(data$assigned_n),
    T_min_home = sum(data$total_minutes) / sum(data$assigned_n),
    pct_optimal_within_tract = 100 *
      sum(data$assigned_n[data$within_origin_tract]) / sum(data$assigned_n),
    stringsAsFactors = FALSE
  )
}

# The LP node is origin x age. Funding does not enter either eligibility or
# cost, so each node's optimal flows can be decomposed exactly in proportion
# to its observed funding mix without altering the objective or capacity use.
node_funding <- demand |>
  dplyr::group_by(origin_id, age_band, funding_group) |>
  dplyr::summarise(demand_n = sum(demand_n), .groups = "drop") |>
  dplyr::group_by(origin_id, age_band) |>
  dplyr::mutate(node_n = sum(demand_n), funding_share = demand_n / node_n) |>
  dplyr::ungroup()

assignment <- data.table::as.data.table(lp$assignment)
assignment_funding <- merge(
  assignment, data.table::as.data.table(node_funding),
  by = c("origin_id", "age_band"), allow.cartesian = TRUE
)
assignment_funding[, assigned_n_original := assigned_n]
assignment_funding[, assigned_n := assigned_n_original * funding_share]
assignment_funding[, total_minutes := assigned_n * travel_time_min]

# DHR region labels in the dyad source are provider-region labels. Map each
# home county through the observed county-to-region crosswalk for a home anchor.
dyad_geo <- merge(
  dyads[, c("dyad_id", "home_county", "provider_county", "region",
            "age_band", "funding_group")],
  geography, by = "dyad_id", all.x = TRUE
)
county_region <- unique(dyad_geo[, c("provider_county", "region")])
names(county_region)[1] <- "home_county"
county_region <- county_region[!is.na(county_region$home_county) &
                                 !is.na(county_region$region), ]
if (anyDuplicated(county_region$home_county)) {
  stop("County-to-DHR-region crosswalk is not unique.", call. = FALSE)
}
# A small number of source county labels disagree with the official spatial
# tract at county borders. Use the modal source label within each official
# 2020 tract solely to obtain the human-readable county/region label; the
# Black Belt classification itself uses the official tract county FIPS.
origin_home <- data.table::as.data.table(dyad_geo)[,
  .N, by = .(tract_geoid, home_county)
][order(tract_geoid, -N, home_county), .SD[1L], by = tract_geoid]
origin_home$N <- NULL
origin_home <- as.data.frame(origin_home)
origin_home <- merge(origin_home, county_region, by = "home_county", all.x = TRUE)
# No retained dyad attends a provider in Choctaw or St. Clair, so those two
# counties are absent from the empirical provider-county crosswalk. Complete
# the DHR service-region lookup explicitly for home-region stratification.
origin_home$region[origin_home$home_county == "Choctaw" &
                     is.na(origin_home$region)] <- "Mobile"
origin_home$region[origin_home$home_county == "St. Clair" &
                     is.na(origin_home$region)] <- "Birmingham"
origin_home$black_belt <- ifelse(
  substr(origin_home$tract_geoid, 3, 5) %in% black_belt_fips,
  "Black Belt (23 counties)", "Rest of Alabama"
)
names(origin_home)[names(origin_home) == "tract_geoid"] <- "origin_id"
if (anyNA(origin_home$region)) {
  stop("At least one home tract lacks a DHR-region mapping.", call. = FALSE)
}

# Marginal strata use independent counterfactual LPs. A joint optimum can have
# multiple equally optimal allocations across strata even though its overall
# objective is unique; independent objectives make each stratum's T_min
# identifiable and align the point estimates with the bootstrap estimand.
lp_nodes <- demand |>
  dplyr::group_by(origin_id, age_band) |>
  dplyr::summarise(demand_n = sum(demand_n), .groups = "drop") |>
  dplyr::arrange(origin_id, age_band)
lp_nodes$age_band <- as.character(lp_nodes$age_band)
origin_ids <- sort(unique(lp_nodes$origin_id))
supply <- supply[order(supply$facility_id), ]
provider_ids <- as.character(supply$facility_id)
capacity <- as.integer(supply$capacity_effective_primary)
cost_origin <- matrix(
  10000,
  nrow = length(origin_ids), ncol = length(provider_ids),
  dimnames = list(origin_ids, provider_ids)
)
candidate <- candidate[origin_level == "tract" & routing_status == "ok"]
positions <- cbind(
  match(candidate$origin_id, origin_ids),
  match(candidate$facility_id, provider_ids)
)
if (anyNA(positions)) stop("Stratum LP candidate linkage failed.")
cost_origin[positions] <- candidate$travel_time_min
cost_age <- cost_origin[match(lp_nodes$origin_id, origin_ids), , drop = FALSE]
ineligible_columns <- list(
  `Infant (<1)` = which(!supply$eligible_infant_toddler),
  `Toddler (1-<3)` = which(!supply$eligible_infant_toddler),
  `Preschool (3-<6)` = which(!supply$eligible_preschool),
  `School-age (6+)` = which(!supply$eligible_school_age)
)
for (age_label in names(ineligible_columns)) {
  rows <- which(lp_nodes$age_band == age_label)
  columns <- ineligible_columns[[age_label]]
  if (length(rows) && length(columns)) cost_age[rows, columns] <- 10000
}
# transport::transport() requires total supply to equal total demand. Append a
# zero-cost dummy demand row that absorbs surplus capacity (total capacity
# minus stratum demand); flows out of this dummy row are dropped afterward.
balanced_cost <- rbind(cost_age, rep(0, length(capacity)))
dummy_row <- nrow(balanced_cost)
provider_tract_index <- sf::st_within(supply, tiger$tracts)
if (any(lengths(provider_tract_index) != 1L)) {
  stop("Provider tract linkage failed for stratum LPs.")
}
provider_tract <- as.character(tiger$tracts$GEOID[
  unlist(provider_tract_index, use.names = FALSE)
])

# Solve one stratum as an independent transportation LP against the full fixed
# capacity and return its size, minimum mean time, and within-home-tract share.
# This is the marginal-stratum estimand, not a split of the joint optimum.
solve_stratum <- function(node_demand) {
  node_demand <- as.integer(node_demand)
  a <- c(node_demand, as.integer(sum(capacity) - sum(node_demand)))
  invisible(utils::capture.output(
    plan <- transport::transport(
      a = a, b = capacity, costm = balanced_cost,
      method = "shortsimplex", fullreturn = FALSE
    ),
    type = "output"
  ))
  real <- plan$from != dummy_row & plan$mass > 0
  flow <- plan[real, , drop = FALSE]
  flow_cost <- balanced_cost[cbind(flow$from, flow$to)]
  if (any(flow_cost >= 10000)) stop("Stratum LP used a big-M edge.")
  n <- sum(flow$mass)
  within <- lp_nodes$origin_id[flow$from] == provider_tract[flow$to]
  c(
    n = n,
    T_min_home = sum(flow$mass * flow_cost) / n,
    pct_optimal_within_tract = 100 * sum(flow$mass[within]) / n
  )
}

solve_group_matrix <- function(demand_matrix, dimension, levels) {
  rows <- lapply(seq_along(levels), function(index) {
    result <- solve_stratum(demand_matrix[, index])
    data.frame(
      dimension = dimension,
      level = levels[index],
      n = unname(result["n"]),
      T_min_home = unname(result["T_min_home"]),
      pct_optimal_within_tract =
        unname(result["pct_optimal_within_tract"]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

assignment_funding <- merge(
  assignment_funding, data.table::as.data.table(origin_home),
  by = "origin_id", all.x = TRUE
)

obs_dyad <- merge(
  dyad_geo, observed[, c("dyad_id", "travel_time_min")],
  by = "dyad_id", all.x = TRUE
)
obs_dyad$black_belt <- ifelse(
  substr(obs_dyad$tract_geoid, 3, 5) %in% black_belt_fips,
  "Black Belt (23 counties)", "Rest of Alabama"
)
region_by_tract <- origin_home[, c("origin_id", "region")]
names(region_by_tract) <- c("tract_geoid", "region_home")
obs_dyad <- merge(
  obs_dyad, region_by_tract,
  by = "tract_geoid", all.x = TRUE
)

join_tex <- function(optimal, observed_table) {
  out <- merge(
    optimal, observed_table[, c("dimension", "level", "n", "T_obs")],
    by = c("dimension", "level"), all.x = TRUE,
    suffixes = c("_optimal", "_observed")
  )
  if (any(abs(out$n_optimal - out$n_observed) > 1e-6)) {
    bad <- out[abs(out$n_optimal - out$n_observed) > 1e-6,
               c("dimension", "level", "n_optimal", "n_observed")]
    stop("Observed and optimal stratum counts do not reconcile: ",
         paste(apply(bad, 1, paste, collapse = "/"), collapse = "; "),
         call. = FALSE)
  }
  out$n <- out$n_observed
  out$T_ex <- tex(out$T_obs, out$T_min_home)
  out$excess_minutes <- out$T_obs - out$T_min_home
  out[, c("dimension", "level", "n", "T_obs", "T_min_home",
          "excess_minutes", "T_ex", "pct_optimal_within_tract")]
}

overall_opt <- summarise_optimal(assignment, "overall", "All dyads")
overall_obs <- data.frame(
  dimension = "overall", level = "All dyads",
  n = observed_summary$overall$n,
  T_obs = observed_summary$overall$mean_min
)
overall <- join_tex(overall_opt, overall_obs)

age_levels <- observed_summary$age$level
age_demand_matrix <- vapply(age_levels, function(level) {
  ifelse(lp_nodes$age_band == level, lp_nodes$demand_n, 0)
}, numeric(nrow(lp_nodes)))
age_opt <- solve_group_matrix(age_demand_matrix, "age_band", age_levels)
age_obs <- data.frame(
  dimension = "age_band", level = observed_summary$age$level,
  n = observed_summary$age$n, T_obs = observed_summary$age$mean_min
)
age <- join_tex(age_opt, age_obs)

funding_levels <- observed_summary$funding$level
funding_demand_matrix <- matrix(
  0, nrow = nrow(lp_nodes), ncol = length(funding_levels),
  dimnames = list(NULL, funding_levels)
)
node_funding_index <- match(
  paste(node_funding$origin_id, node_funding$age_band, sep = "|"),
  paste(lp_nodes$origin_id, lp_nodes$age_band, sep = "|")
)
funding_index <- match(as.character(node_funding$funding_group), funding_levels)
funding_demand_matrix[cbind(node_funding_index, funding_index)] <-
  node_funding$demand_n
funding_opt <- solve_group_matrix(
  funding_demand_matrix, "funding_group", funding_levels
)
funding_obs <- data.frame(
  dimension = "funding_group", level = observed_summary$funding$level,
  n = observed_summary$funding$n, T_obs = observed_summary$funding$mean_min
)
funding <- join_tex(funding_opt, funding_obs)

node_home <- origin_home[match(lp_nodes$origin_id, origin_home$origin_id), ]
bb_levels <- c("Black Belt (23 counties)", "Rest of Alabama")
bb_demand_matrix <- vapply(bb_levels, function(level) {
  ifelse(node_home$black_belt == level, lp_nodes$demand_n, 0)
}, numeric(nrow(lp_nodes)))
bb_opt <- solve_group_matrix(bb_demand_matrix, "black_belt", bb_levels)
bb_obs <- data.table::as.data.table(obs_dyad)[, .(
  n = .N, T_obs = mean(travel_time_min)
), by = .(level = black_belt)]
bb_obs[, dimension := "black_belt"]
data.table::setcolorder(bb_obs, c("dimension", "level"))
black_belt <- join_tex(bb_opt, as.data.frame(bb_obs))

region_levels <- sort(unique(node_home$region))
region_demand_matrix <- vapply(region_levels, function(level) {
  ifelse(node_home$region == level, lp_nodes$demand_n, 0)
}, numeric(nrow(lp_nodes)))
region_opt <- solve_group_matrix(
  region_demand_matrix, "home_DHR_region", region_levels
)
region_obs <- data.table::as.data.table(obs_dyad)[, .(
  n = .N, T_obs = mean(travel_time_min)
), by = .(level = region_home)]
region_obs[, dimension := "home_DHR_region"]
data.table::setcolorder(region_obs, c("dimension", "level"))
region <- join_tex(region_opt, as.data.frame(region_obs))

# Full cross decomposition remains restricted; public CSV masks cells n < 10.
cross_opt <- assignment_funding[, .(
  n = sum(assigned_n),
  T_min_home = sum(total_minutes) / sum(assigned_n),
  pct_optimal_within_tract = 100 *
    sum(assigned_n[within_origin_tract]) / sum(assigned_n)
), by = .(age_band, black_belt, funding_group)]
cross_obs <- data.table::as.data.table(obs_dyad)[, .(
  n_observed = .N,
  T_obs = mean(travel_time_min)
), by = .(age_band, black_belt, funding_group)]
cross <- merge(
  cross_opt, cross_obs,
  by = c("age_band", "black_belt", "funding_group"), all = TRUE
)
cross[, `:=`(
  excess_minutes = T_obs - T_min_home,
  T_ex = tex(T_obs, T_min_home)
)]

all_marginal <- rbind(overall, age, funding, black_belt, region)
all_marginal <- all_marginal[order(
  match(all_marginal$dimension,
        c("overall", "age_band", "black_belt", "home_DHR_region",
          "funding_group")),
  all_marginal$level
), ]
public_cross <- suppress_small_cells(
  as.data.frame(cross), count_col = "n_observed",
  value_cols = c("T_obs", "T_min_home", "excess_minutes", "T_ex",
                 "pct_optimal_within_tract")
)

funding_check <- assignment_funding[, .(allocated = sum(assigned_n)),
                                     by = .(origin_id, age_band)]
assignment_check <- assignment[, .(allocated = sum(assigned_n)),
                                by = .(origin_id, age_band)]
funding_check <- merge(funding_check, assignment_check,
                       by = c("origin_id", "age_band"),
                       suffixes = c("_funding", "_original"))
stopifnot(
  nrow(overall) == 1L,
  abs(overall$n - 38069) < 1e-6,
  all(all_marginal$T_ex >= 0 & all_marginal$T_ex <= 1),
  abs(sum(funding$n) - 38069) < 1e-6,
  abs(sum(black_belt$n) - 38069) < 1e-6,
  abs(sum(region$n) - 38069) < 1e-6,
  max(abs(funding_check$allocated_funding -
            funding_check$allocated_original)) < 1e-6
)

save_analytic(
  list(
    overall = overall,
    age = age,
    funding = funding,
    black_belt = black_belt,
    home_region = region,
    cross = as.data.frame(cross),
    definition = list(
      formula = "T_ex = (T_obs - T_min_home) / T_obs",
      marginal_stratum_estimand = paste(
        "Each age, Black Belt area, home region, and funding group is solved",
        "as an independent capacity-constrained counterfactual using full",
        "fixed provider capacity; stratum objectives do not aggregate to the",
        "joint overall objective."
      ),
      cross_decomposition = paste(
        "The restricted age x Black Belt x funding exploratory table remains",
        "a proportional decomposition of one joint optimum and is not the",
        "primary marginal-stratum estimand."
      ),
      region_anchor = "Home county mapped to DHR region",
      black_belt = "23-county Alabama Legislature HJR139 (2025) definition"
    )
  ),
  "03_Tex.rds", subdir = "analytic"
)
utils::write.csv(
  all_marginal, p03_path("outputs", "tables", "03_Tex_strata.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  public_cross, p03_path("outputs", "tables", "03_Tex_cross_public.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

append_key_number("Tex_overall", overall$T_ex, "proportion", script_id,
                  "Home-anchored transportation LP", overwrite = TRUE)
append_key_number("excess_commuting_minutes_overall", overall$excess_minutes,
                  "minutes", script_id,
                  "T_obs minus home-anchored T_min", overwrite = TRUE)
append_key_number("within_tract_gap_percentage_points",
                  overall$pct_optimal_within_tract -
                    observed_summary$overall$pct_within_home_tract,
                  "percentage points", script_id,
                  "Optimal minus observed within-home-tract share",
                  overwrite = TRUE)
for (index in seq_len(nrow(age))) {
  suffix <- gsub("[^a-z0-9]+", "_", tolower(age$level[index]))
  key <- paste0("Tex_age_", suffix)
  append_key_number(key, age$T_ex[index], "proportion", script_id,
                    paste(age$level[index], "independent stratum LP"),
                    overwrite = TRUE)
  append_key_number(paste0("T_min_home_age_", suffix),
                    age$T_min_home[index], "minutes", script_id,
                    paste(age$level[index], "independent stratum LP"),
                    overwrite = TRUE)
}
for (index in seq_len(nrow(region))) {
  key <- paste0("Tex_region_", gsub("[^a-z0-9]+", "_",
                                     tolower(region$level[index])))
  append_key_number(key, region$T_ex[index], "proportion", script_id,
                    paste(region$level[index], "independent stratum LP"),
                    overwrite = TRUE)
}
for (index in seq_len(nrow(funding))) {
  key <- paste0("Tex_funding_", gsub("[^a-z0-9]+", "_",
                                      tolower(funding$level[index])))
  append_key_number(key, funding$T_ex[index], "proportion", script_id,
                    paste(funding$level[index], "independent stratum LP"),
                    overwrite = TRUE)
}
for (index in seq_len(nrow(black_belt))) {
  key <- paste0("Tex_area_", gsub("[^a-z0-9]+", "_",
                                   tolower(black_belt$level[index])))
  append_key_number(key, black_belt$T_ex[index], "proportion", script_id,
                    paste(black_belt$level[index], "independent stratum LP"),
                    overwrite = TRUE)
}

cat("P03 Step 3.2 passed: overall T_ex =",
    round(overall$T_ex, 6), "(", round(100 * overall$T_ex, 2), "%).\n")
cat("Observed/optimal within-tract =",
    round(observed_summary$overall$pct_within_home_tract, 2), "/",
    round(overall$pct_optimal_within_tract, 2), "%; gap =",
    round(overall$pct_optimal_within_tract -
            observed_summary$overall$pct_within_home_tract, 2), "pp.\n")
print(all_marginal)
