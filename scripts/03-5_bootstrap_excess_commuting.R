#!/usr/bin/env Rscript

# =============================================================================
# 03-5_bootstrap_excess_commuting.R -- bootstrap CIs for the excess index
# =============================================================================
#
# Purpose : Quantify sampling uncertainty in the excess-commuting index by
#           resampling retained dyads with replacement and re-solving the full
#           statewide LP and 21 stratum LPs across B = 1,000 replicates
#           (transport::shortsimplex solver, run in parallel via future.apply).
#           Produces the headline statewide 95% percentile CI, 59.18-60.14%,
#           plus marginal CIs for all 22 strata (age, area, region, funding).
#
# Phase   : 3 -- Excess commuting (inference)
# Reads   : data/analytic/01_demand_tract.rds, 01_supply.rds,
#           01_od_candidate.rds, 01_dyads.rds, 01_dyad_geography.rds,
#           01_observed_commute.rds, 03_lp_home.rds, 03_Tex.rds
# Writes  : data/analytic/03_Tex_bootstrap.rds;
#           outputs/tables/03_Tex_bootstrap_ci.csv;
#           provenance/03_bootstrap_metadata.csv; three rows in
#           outputs/key_numbers.csv
# Gate    : seed = P03_SEED (20260715); B = 1,000; WORKERS = 3; the fast solver
#           must match the validated lpSolve objective (tolerance 1e-6, observed
#           agreement ~8e-15) and every replicate T_ex must lie in [0,1]
# Run     : Rscript scripts/03-5_bootstrap_excess_commuting.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

required_packages <- c(
  "sf", "dplyr", "data.table", "transport", "future", "future.apply"
)
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/03-5_bootstrap_excess_commuting.R"
BIG_M_MINUTES <- 10000
B <- as.integer(Sys.getenv("P03_BOOTSTRAP_B", unset = "1000"))
WORKERS <- as.integer(Sys.getenv("P03_BOOTSTRAP_WORKERS", unset = "3"))
if (!is.finite(B) || B < 1L) stop("P03_BOOTSTRAP_B must be positive.")
if (!is.finite(WORKERS) || WORKERS < 1L) {
  stop("P03_BOOTSTRAP_WORKERS must be positive.")
}

demand <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_demand_tract.rds")
))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
candidate <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))
dyads <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_dyads.rds")
))
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
lp_reference <- readRDS(p03_path("data", "analytic", "03_lp_home.rds"))
tex_reference <- readRDS(p03_path("data", "analytic", "03_Tex.rds"))

nodes <- demand |>
  dplyr::group_by(origin_id, age_band) |>
  dplyr::summarise(demand_n = sum(demand_n), .groups = "drop") |>
  dplyr::arrange(origin_id, age_band)
nodes$age_band <- as.character(nodes$age_band)
origin_ids <- sort(unique(nodes$origin_id))
supply <- supply[order(supply$facility_id), ]
provider_ids <- as.character(supply$facility_id)
capacity <- as.integer(supply$capacity_effective_primary)

# Dense origin-by-provider minute cost. Unreachable pairs and age-ineligible
# provider columns take a big-M penalty so the optimizer never routes real
# demand through them; a zero-cost dummy source (below) absorbs slack capacity.
cost_origin <- matrix(
  BIG_M_MINUTES,
  nrow = length(origin_ids), ncol = length(provider_ids),
  dimnames = list(origin_ids, provider_ids)
)
candidate <- candidate[origin_level == "tract" & routing_status == "ok"]
positions <- cbind(
  match(candidate$origin_id, origin_ids),
  match(candidate$facility_id, provider_ids)
)
if (anyNA(positions)) stop("Bootstrap candidate linkage failed.")
cost_origin[positions] <- candidate$travel_time_min
cost_age <- cost_origin[match(nodes$origin_id, origin_ids), , drop = FALSE]
ineligible_columns <- list(
  `Infant (<1)` = which(!supply$eligible_infant_toddler),
  `Toddler (1-<3)` = which(!supply$eligible_infant_toddler),
  `Preschool (3-<6)` = which(!supply$eligible_preschool),
  `School-age (6+)` = which(!supply$eligible_school_age)
)
for (age in names(ineligible_columns)) {
  rows <- which(nodes$age_band == age)
  columns <- ineligible_columns[[age]]
  if (length(rows) && length(columns)) cost_age[rows, columns] <- BIG_M_MINUTES
}

# Balance unused capacity with a zero-cost dummy source. For real demand this
# is exactly the same capacitated transportation problem as lp.transport.
unused_capacity <- sum(capacity) - sum(nodes$demand_n)
if (unused_capacity < 0) stop("Total capacity is below demand.")
balanced_cost <- rbind(cost_age, rep(0, length(capacity)))
dummy_row <- nrow(balanced_cost)

solve_transport <- function(node_demand) {
  a <- c(as.integer(node_demand), as.integer(sum(capacity) - sum(node_demand)))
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
  if (any(flow_cost >= BIG_M_MINUTES)) {
    stop("Bootstrap solution used a big-M edge.")
  }
  list(
    flow = flow,
    flow_cost = flow_cost,
    objective = sum(flow$mass * flow_cost),
    allocated = sum(flow$mass)
  )
}

# Exact engine equivalence gate before the randomized run.
benchmark_started <- proc.time()[[3]]
benchmark <- solve_transport(nodes$demand_n)
benchmark_seconds <- proc.time()[[3]] - benchmark_started
benchmark_tmin <- benchmark$objective / sum(nodes$demand_n)
if (abs(benchmark_tmin - lp_reference$overall$T_min_home) > 1e-6) {
  stop(
    "transport::shortsimplex does not match the validated lpSolve objective: ",
    benchmark_tmin, " vs ", lp_reference$overall$T_min_home,
    call. = FALSE
  )
}

# Dyad-to-node and stratum indices. Official tract county FIPS defines BB.
analysis_dyad <- merge(
  dyads[, c(
    "dyad_id", "age_band", "funding_group", "home_county",
    "provider_county", "region"
  )],
  geography[, c("dyad_id", "tract_geoid")], by = "dyad_id", all.x = TRUE
)
analysis_dyad <- merge(
  analysis_dyad, observed[, c("dyad_id", "travel_time_min")],
  by = "dyad_id", all.x = TRUE
)
node_key <- paste(nodes$origin_id, nodes$age_band, sep = "|")
analysis_dyad$node_index <- match(
  paste(analysis_dyad$tract_geoid, analysis_dyad$age_band, sep = "|"),
  node_key
)
if (anyNA(analysis_dyad$node_index) ||
    anyNA(analysis_dyad$travel_time_min)) {
  stop("Bootstrap dyad linkage failed.")
}

age_levels <- c(
  "Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)",
  "School-age (6+)"
)
funding_levels <- c(
  "At Risk", "Protective Services", "Foster Care", "JOBS",
  "Early Head Start", "Other"
)
bb_levels <- c("Black Belt (23 counties)", "Rest of Alabama")
black_belt_fips <- c(
  "005", "011", "013", "023", "025", "035", "041", "047", "063",
  "065", "081", "085", "087", "091", "099", "101", "105", "107",
  "109", "113", "119", "125", "131"
)
analysis_dyad$black_belt <- ifelse(
  substr(analysis_dyad$tract_geoid, 3, 5) %in% black_belt_fips,
  bb_levels[1], bb_levels[2]
)

# DHR source region labels are provider regions. Derive the home region using
# the same county service crosswalk and modal tract home-county linkage as the
# point-estimate script.
county_region <- unique(
  dyads[, c("provider_county", "region")]
)
names(county_region)[1] <- "home_county"
county_region <- county_region[
  !is.na(county_region$home_county) & !is.na(county_region$region),
]
if (anyDuplicated(county_region$home_county)) {
  stop("Bootstrap county-to-region crosswalk is not unique.")
}
origin_home <- data.table::as.data.table(analysis_dyad)[
  , .N, by = .(tract_geoid, home_county)
][order(tract_geoid, -N, home_county), .SD[1L], by = tract_geoid]
origin_home$N <- NULL
origin_home <- merge(
  as.data.frame(origin_home), county_region, by = "home_county", all.x = TRUE
)
origin_home$region[origin_home$home_county == "Choctaw" &
                     is.na(origin_home$region)] <- "Mobile"
origin_home$region[origin_home$home_county == "St. Clair" &
                     is.na(origin_home$region)] <- "Birmingham"
if (anyNA(origin_home$region)) stop("Bootstrap home-region linkage failed.")
region_lookup <- origin_home[, c("tract_geoid", "region")]
names(region_lookup)[2] <- "home_region"
analysis_dyad <- merge(
  analysis_dyad, region_lookup, by = "tract_geoid", all.x = TRUE
)

region_levels <- sort(unique(origin_home$region))
analysis_dyad$age_index <- match(as.character(analysis_dyad$age_band), age_levels)
analysis_dyad$funding_index <- match(
  as.character(analysis_dyad$funding_group), funding_levels
)
analysis_dyad$bb_index <- match(analysis_dyad$black_belt, bb_levels)
analysis_dyad$region_index <- match(analysis_dyad$home_region, region_levels)
node_age_index <- match(nodes$age_band, age_levels)
node_bb_index <- match(
  ifelse(substr(nodes$origin_id, 3, 5) %in% black_belt_fips,
         bb_levels[1], bb_levels[2]),
  bb_levels
)
node_region_index <- match(
  origin_home$region[match(nodes$origin_id, origin_home$tract_geoid)],
  region_levels
)
if (anyNA(analysis_dyad$region_index) || anyNA(node_region_index)) {
  stop("Bootstrap DHR-region indices are incomplete.")
}

weighted_tabulate <- function(groups, values, n_groups) {
  out <- numeric(n_groups)
  sums <- rowsum(values, groups, reorder = FALSE)
  out[as.integer(rownames(sums))] <- as.numeric(sums)
  out
}

weighted_group_mean <- function(values, groups, n_groups) {
  counts <- tabulate(groups, nbins = n_groups)
  totals <- weighted_tabulate(groups, values, n_groups)
  totals / counts
}

evaluate_sample <- function(sampled, replicate_id) {
  sampled_node <- analysis_dyad$node_index[sampled]
  node_demand <- tabulate(sampled_node, nbins = nrow(nodes))
  solution <- solve_transport(node_demand)

  obs_time <- analysis_dyad$travel_time_min[sampled]
  age_index <- analysis_dyad$age_index[sampled]
  funding_index <- analysis_dyad$funding_index[sampled]
  bb_index <- analysis_dyad$bb_index[sampled]
  region_index <- analysis_dyad$region_index[sampled]

  age_n <- tabulate(age_index, nbins = length(age_levels))
  age_tobs <- weighted_group_mean(obs_time, age_index, length(age_levels))
  age_tmin <- vapply(seq_along(age_levels), function(group) {
    stratum_demand <- node_demand
    stratum_demand[node_age_index != group] <- 0L
    solve_transport(stratum_demand)$objective / age_n[group]
  }, numeric(1))

  bb_n <- tabulate(bb_index, nbins = length(bb_levels))
  bb_tobs <- weighted_group_mean(obs_time, bb_index, length(bb_levels))
  bb_tmin <- vapply(seq_along(bb_levels), function(group) {
    stratum_demand <- node_demand
    stratum_demand[node_bb_index != group] <- 0L
    solve_transport(stratum_demand)$objective / bb_n[group]
  }, numeric(1))

  region_n <- tabulate(region_index, nbins = length(region_levels))
  region_tobs <- weighted_group_mean(
    obs_time, region_index, length(region_levels)
  )
  region_tmin <- vapply(seq_along(region_levels), function(group) {
    stratum_demand <- node_demand
    stratum_demand[node_region_index != group] <- 0L
    solve_transport(stratum_demand)$objective / region_n[group]
  }, numeric(1))

  # Each stratum receives its own capacity-constrained counterfactual. This
  # makes stratum objectives identifiable even when a joint optimum has
  # multiple allocations with the same overall objective.
  node_funding_counts <- matrix(
    tabulate(
      sampled_node + (funding_index - 1L) * nrow(nodes),
      nbins = nrow(nodes) * length(funding_levels)
    ),
    nrow = nrow(nodes), ncol = length(funding_levels)
  )
  funding_n <- colSums(node_funding_counts)
  funding_tmin <- vapply(seq_along(funding_levels), function(group) {
    solve_transport(node_funding_counts[, group])$objective / funding_n[group]
  }, numeric(1))
  funding_tobs <- weighted_group_mean(
    obs_time, funding_index, length(funding_levels)
  )

  make_rows <- function(dimension, levels, n, tobs, tmin) {
    data.frame(
      replicate = replicate_id,
      dimension = dimension,
      level = levels,
      n = n,
      T_obs = tobs,
      T_min = tmin,
      T_ex = (tobs - tmin) / tobs,
      stringsAsFactors = FALSE
    )
  }
  rbind(
    make_rows(
      "overall", "All dyads", length(sampled), mean(obs_time),
      solution$objective / length(sampled)
    ),
    make_rows("age_band", age_levels, age_n, age_tobs, age_tmin),
    make_rows("black_belt", bb_levels, bb_n, bb_tobs, bb_tmin),
    make_rows(
      "home_DHR_region", region_levels, region_n, region_tobs, region_tmin
    ),
    make_rows(
      "funding_group", funding_levels, funding_n, funding_tobs, funding_tmin
    )
  )
}

bootstrap_one <- function(replicate_id) {
  sampled <- sample.int(nrow(analysis_dyad), nrow(analysis_dyad), replace = TRUE)
  evaluate_sample(sampled, replicate_id)
}

# Point estimates for marginal strata use independent stratum LPs. The joint
# lpSolve allocation is not used for stratum minima because the overall
# optimum can have multiple equally optimal cross-stratum allocations.
point_reference <- evaluate_sample(seq_len(nrow(analysis_dyad)), 0L)

set.seed(P03_SEED)
started <- proc.time()[[3]]
if (WORKERS == 1L) {
  future::plan(future::sequential)
} else {
  future::plan(future::multisession, workers = WORKERS)
}
on.exit(future::plan(future::sequential), add = TRUE)
replicate_list <- future.apply::future_lapply(
  seq_len(B), bootstrap_one,
  future.seed = P03_SEED,
  future.packages = "transport"
)
bootstrap_seconds <- proc.time()[[3]] - started
future::plan(future::sequential)
replicates <- data.table::rbindlist(replicate_list)

ci <- replicates[, .(
  B = .N,
  estimate_mean = mean(T_ex),
  bootstrap_se = stats::sd(T_ex),
  conf_low = unname(stats::quantile(T_ex, 0.025)),
  conf_high = unname(stats::quantile(T_ex, 0.975)),
  T_obs_mean = mean(T_obs),
  T_min_mean = mean(T_min),
  n_mean = mean(n)
), by = .(dimension, level)]

reference <- point_reference[, c("dimension", "level", "T_ex")]
names(reference)[3] <- "point_estimate"
joint_decomposition <- rbind(
  tex_reference$overall[, c("dimension", "level", "T_ex")],
  tex_reference$age[, c("dimension", "level", "T_ex")],
  tex_reference$black_belt[, c("dimension", "level", "T_ex")],
  tex_reference$home_region[, c("dimension", "level", "T_ex")],
  tex_reference$funding[, c("dimension", "level", "T_ex")]
)
names(joint_decomposition)[3] <- "joint_lp_allocation_T_ex"
ci <- merge(ci, reference, by = c("dimension", "level"), all.x = TRUE)
ci <- merge(ci, joint_decomposition,
            by = c("dimension", "level"), all.x = TRUE)
ci$bias <- ci$estimate_mean - ci$point_estimate
ci <- ci[, c(
  "dimension", "level", "B", "point_estimate",
  "joint_lp_allocation_T_ex", "estimate_mean", "bias",
  "bootstrap_se", "conf_low", "conf_high", "T_obs_mean", "T_min_mean",
  "n_mean"
)]

if (any(!is.finite(replicates$T_ex)) ||
    any(replicates$T_ex < 0 | replicates$T_ex > 1)) {
  stop("At least one bootstrap T_ex is nonfinite or outside [0,1].")
}
if (any(ci$point_estimate < ci$conf_low |
        ci$point_estimate > ci$conf_high)) {
  warning("At least one point estimate falls outside its percentile CI.")
}

save_analytic(
  list(
    replicates = as.data.frame(replicates),
    ci = as.data.frame(ci),
    point_reference = point_reference,
    metadata = list(
      B = B, seed = P03_SEED, workers = WORKERS,
      resampling_unit = "individual retained dyad",
      recomputed = "T_obs, origin-age demand, capacity-constrained LP, T_ex",
      engine = "transport::transport(method='shortsimplex')",
      benchmark_tmin = benchmark_tmin,
      lpSolve_reference_tmin = lp_reference$overall$T_min_home,
      benchmark_absolute_difference = abs(
        benchmark_tmin - lp_reference$overall$T_min_home
      ),
      benchmark_seconds = benchmark_seconds,
      bootstrap_seconds = bootstrap_seconds,
      stratum_estimand = paste(
        "Each age, Black Belt area, DHR home region, and funding group is",
        "solved as an",
        "independent capacity-constrained counterfactual using the full fixed",
        "provider capacity; stratum objectives therefore need not aggregate",
        "to the joint overall objective."
      )
    )
  ),
  "03_Tex_bootstrap.rds", subdir = "analytic"
)
utils::write.csv(
  as.data.frame(ci),
  p03_path("outputs", "tables", "03_Tex_bootstrap_ci.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  data.frame(
    field = c(
      "B", "seed", "workers", "engine", "benchmark_tmin",
      "lpSolve_reference_tmin", "benchmark_absolute_difference",
      "benchmark_seconds", "bootstrap_seconds"
    ),
    value = c(
      B, P03_SEED, WORKERS, "transport::shortsimplex", benchmark_tmin,
      lp_reference$overall$T_min_home,
      abs(benchmark_tmin - lp_reference$overall$T_min_home),
      benchmark_seconds, bootstrap_seconds
    )
  ),
  p03_path("provenance", "03_bootstrap_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

overall_ci <- ci[ci$dimension == "overall", ]
append_key_number("Tex_overall_ci_low", overall_ci$conf_low, "proportion",
                  script_id, paste0("Percentile bootstrap B=", B),
                  overwrite = TRUE)
append_key_number("Tex_overall_ci_high", overall_ci$conf_high, "proportion",
                  script_id, paste0("Percentile bootstrap B=", B),
                  overwrite = TRUE)
append_key_number("Tex_bootstrap_B", B, "replicates", script_id,
                  paste0("Seed ", P03_SEED), overwrite = TRUE)

cat("P03 Step 3.5 passed: B =", B, "; workers =", WORKERS,
    "; benchmark T_min diff =",
    format(abs(benchmark_tmin - lp_reference$overall$T_min_home),
           scientific = TRUE),
    "; bootstrap seconds =", round(bootstrap_seconds, 2), ".\n")
print(ci)
