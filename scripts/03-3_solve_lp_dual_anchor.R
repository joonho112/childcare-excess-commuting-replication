#!/usr/bin/env Rscript
# =============================================================================
# 03-3_solve_lp_dual_anchor.R -- LODES workplace-corridor anchor sensitivity
# =============================================================================
#
# Purpose : Test whether the home-only anchor overstates excess commuting by
#           granting each child a second plausible anchor along the home-to-
#           work corridor. A worker-weighted workplace centroid per home tract
#           is built from LODES8 2023; providers whose H->P->W detour is small
#           are priced as nearly free (tolerance tau in {5,10,15} min) and the
#           LP is re-solved. Absolute excess stays 7.4-8.2 min across tau, with
#           tau=10 the primary scenario. The LODES centroid and the Euclidean
#           detour are proxies -- neither is an observed commute path.
#
# Phase   : 3 -- Excess commuting
# Reads   : data/analytic/01_demand_tract.rds, 01_supply.rds,
#           01_od_candidate.rds, 01_analytic_master.rds (LODES work centroids),
#           03_lp_home.rds, 03_Tex.rds, 01_dyad_geography.rds, 01_dyads.rds,
#           01_observed_commute.rds
# Writes  : data/analytic/03_lp_workplace.rds (restricted);
#           outputs/tables/03_dual_anchor_comparison.csv;
#           provenance/03_dual_anchor_solver_metadata.csv;
#           headline keys in outputs/key_numbers.csv
# Gate    : tau 5/10/15 LPs optimal and integral; demand, capacity, and age
#           gates pass; no big-M flow; each dual-anchor T_min never exceeds the
#           home-only T_min; redefined T_ex lies in [0,1]
# Run     : Rscript scripts/03-3_solve_lp_dual_anchor.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

required_packages <- c("sf", "dplyr", "data.table", "lpSolve")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/03-3_solve_lp_dual_anchor.R"
BIG_M_MINUTES <- 10000
ASSUMED_SPEED_KMH <- 50
TAU_MINUTES <- c(5, 10, 15)

demand <- readRDS(p03_path("data", "analytic", "01_demand_tract.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
candidate <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))
master <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_analytic_master.rds")
))
home_lp <- readRDS(p03_path("data", "analytic", "03_lp_home.rds"))
tex_home <- readRDS(p03_path("data", "analytic", "03_Tex.rds"))
dyad_geo <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
dyads <- sf::st_drop_geometry(readRDS(
  p03_path("data", "analytic", "01_dyads.rds")
))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))

demand_plain <- sf::st_drop_geometry(demand)
nodes <- demand_plain |>
  dplyr::group_by(origin_id, age_band) |>
  dplyr::summarise(demand_n = sum(demand_n), .groups = "drop") |>
  dplyr::arrange(origin_id, age_band)
nodes$age_band <- as.character(nodes$age_band)

origin_ids <- sort(unique(nodes$origin_id))
supply <- supply[order(supply$facility_id), ]
provider_ids <- as.character(supply$facility_id)
capacity <- as.numeric(supply$capacity_effective_primary)

# Exact same routed home matrix as Step 3.1.
cost_home_origin <- matrix(
  BIG_M_MINUTES,
  nrow = length(origin_ids), ncol = length(provider_ids),
  dimnames = list(origin_ids, provider_ids)
)
candidate <- candidate[origin_level == "tract" & routing_status == "ok"]
positions <- cbind(
  match(candidate$origin_id, origin_ids),
  match(candidate$facility_id, provider_ids)
)
if (anyNA(positions)) stop("Candidate linkage failed.", call. = FALSE)
cost_home_origin[positions] <- candidate$travel_time_min

# Home centroid and weighted LODES work centroid in the national equal-area
# metre CRS. The work point is a tract-level proxy, not an observed workplace.
home_points <- demand[match(origin_ids, demand$origin_id), ]
if (anyNA(match(origin_ids, home_points$origin_id))) {
  stop("Home centroid linkage failed.", call. = FALSE)
}
home_5070 <- sf::st_coordinates(sf::st_transform(home_points, 5070))
supply_5070 <- sf::st_coordinates(sf::st_transform(supply, 5070))
work_lookup <- unique(master[, c(
  "origin_id", "lodes_work_x_5070", "lodes_work_y_5070",
  "lodes_total_workers", "lodes_crossborder_share"
)])
work_lookup <- work_lookup[match(origin_ids, work_lookup$origin_id), ]
if (anyNA(work_lookup$lodes_work_x_5070) ||
    anyNA(work_lookup$lodes_work_y_5070)) {
  stop("At least one origin lacks a LODES work proxy.", call. = FALSE)
}

# Euclidean additional distance for H -> P -> W relative to H -> W. Convert
# to minutes using a declared 50 km/h scenario speed. This is a detour burden
# proxy; it is not claimed to be a routed or individually observed commute.
home_provider_m <- sqrt(
  outer(home_5070[, 1], supply_5070[, 1], "-")^2 +
    outer(home_5070[, 2], supply_5070[, 2], "-")^2
)
provider_work_m <- sqrt(
  outer(work_lookup$lodes_work_x_5070, supply_5070[, 1], "-")^2 +
    outer(work_lookup$lodes_work_y_5070, supply_5070[, 2], "-")^2
)
home_work_m <- sqrt(
  (home_5070[, 1] - work_lookup$lodes_work_x_5070)^2 +
    (home_5070[, 2] - work_lookup$lodes_work_y_5070)^2
)
detour_m <- home_provider_m + provider_work_m - home_work_m
detour_m[detour_m < 0] <- 0
detour_min_origin <- detour_m / 1000 / ASSUMED_SPEED_KMH * 60
dimnames(detour_min_origin) <- list(origin_ids, provider_ids)

ineligible_columns <- list(
  `Infant (<1)` = which(!supply$eligible_infant_toddler),
  `Toddler (1-<3)` = which(!supply$eligible_infant_toddler),
  `Preschool (3-<6)` = which(!supply$eligible_preschool),
  `School-age (6+)` = which(!supply$eligible_school_age)
)

solve_scenario <- function(tau) {
  # Home OR plausible corridor: all home candidates remain available; a
  # provider with detour <= tau receives the smaller detour burden proxy.
  cost_origin <- cost_home_origin
  corridor <- detour_min_origin <= tau
  cost_origin[corridor] <- pmin(
    cost_origin[corridor], detour_min_origin[corridor]
  )
  cost_age <- cost_origin[match(nodes$origin_id, origin_ids), , drop = FALSE]
  for (age in names(ineligible_columns)) {
    rows <- which(nodes$age_band == age)
    columns <- ineligible_columns[[age]]
    if (length(rows) && length(columns)) cost_age[rows, columns] <- BIG_M_MINUTES
  }

  started <- proc.time()[[3]]
  solution <- lpSolve::lp.transport(
    cost.mat = cost_age,
    direction = "min",
    row.signs = rep("=", nrow(nodes)),
    row.rhs = nodes$demand_n,
    col.signs = rep("<=", length(capacity)),
    col.rhs = capacity,
    presolve = 1,
    compute.sens = 0,
    integers = NULL
  )
  solve_seconds <- proc.time()[[3]] - started
  if (solution$status != 0L) {
    stop("Dual-anchor LP failed for tau=", tau, "; status=",
         solution$status, call. = FALSE)
  }
  allocation <- solution$solution
  positive <- which(allocation > 1e-8, arr.ind = TRUE)
  assignment <- data.frame(
    node_index = positive[, "row"],
    provider_index = positive[, "col"],
    origin_id = nodes$origin_id[positive[, "row"]],
    age_band = nodes$age_band[positive[, "row"]],
    facility_id = provider_ids[positive[, "col"]],
    assigned_n = allocation[positive],
    burden_min = cost_age[positive],
    stringsAsFactors = FALSE
  )
  assignment$total_burden_minutes <-
    assignment$assigned_n * assignment$burden_min

  list(
    tau_min = tau,
    assignment = assignment,
    column_allocated = colSums(allocation),
    row_allocated = rowSums(allocation),
    T_min_dual = sum(assignment$total_burden_minutes) /
      sum(assignment$assigned_n),
    solver_status = solution$status,
    solve_seconds = solve_seconds,
    positive_allocations = nrow(assignment),
    big_m_assigned = sum(allocation[cost_age >= BIG_M_MINUTES]),
    integral_solution = all(abs(assignment$assigned_n -
                                  round(assignment$assigned_n)) < 1e-7),
    corridor_pairs = sum(corridor),
    corridor_share = mean(corridor)
  )
}

# Observed attended-provider burden under the same origin-level proxy.
observed_dyad <- merge(
  dyads[, c("dyad_id", "facility_id", "age_band")],
  dyad_geo[, c("dyad_id", "tract_geoid")], by = "dyad_id", all.x = TRUE
)
observed_dyad <- merge(
  observed_dyad, observed[, c("dyad_id", "travel_time_min")],
  by = "dyad_id", all.x = TRUE
)
obs_positions <- cbind(
  match(observed_dyad$tract_geoid, origin_ids),
  match(observed_dyad$facility_id, provider_ids)
)
if (anyNA(obs_positions)) stop("Observed detour linkage failed.", call. = FALSE)
observed_dyad$detour_proxy_min <- detour_min_origin[obs_positions]

results <- lapply(TAU_MINUTES, solve_scenario)
names(results) <- paste0("tau", TAU_MINUTES)

# Recompute T_obs under the same corridor rule: an attended trip on-corridor
# also takes the min of its routed time and detour proxy. T_ex here therefore
# reflects both a redefined observed burden and a redefined minimum burden, so
# the direction of its change relative to the home anchor is empirical.
scenario_rows <- lapply(results, function(result) {
  tau <- result$tau_min
  attended_corridor <- observed_dyad$detour_proxy_min <= tau
  observed_burden <- observed_dyad$travel_time_min
  observed_burden[attended_corridor] <- pmin(
    observed_burden[attended_corridor],
    observed_dyad$detour_proxy_min[attended_corridor]
  )
  T_obs_dual <- mean(observed_burden)
  T_ex_dual <- (T_obs_dual - result$T_min_dual) / T_obs_dual

  result$observed_burden <- observed_burden
  result$T_obs_dual <- T_obs_dual
  result$T_ex_dual <- T_ex_dual
  result$pct_attended_on_corridor <- 100 * mean(attended_corridor)
  result$home_T_obs <- tex_home$overall$T_obs
  result$home_T_min <- tex_home$overall$T_min_home
  result$home_T_ex <- tex_home$overall$T_ex
  result
})
names(scenario_rows) <- names(results)

comparison <- do.call(rbind, lapply(scenario_rows, function(result) {
  data.frame(
    anchor = "Home or LODES corridor",
    tau_min = result$tau_min,
    assumed_speed_kmh = ASSUMED_SPEED_KMH,
    T_obs = result$T_obs_dual,
    T_min = result$T_min_dual,
    excess_minutes = result$T_obs_dual - result$T_min_dual,
    T_ex = result$T_ex_dual,
    pct_attended_on_corridor = result$pct_attended_on_corridor,
    eligible_corridor_pairs = result$corridor_pairs,
    pct_origin_provider_pairs_on_corridor = 100 * result$corridor_share,
    solver_seconds = result$solve_seconds,
    stringsAsFactors = FALSE
  )
}))
home_row <- data.frame(
  anchor = "Home only", tau_min = NA_real_, assumed_speed_kmh = NA_real_,
  T_obs = tex_home$overall$T_obs,
  T_min = tex_home$overall$T_min_home,
  excess_minutes = tex_home$overall$excess_minutes,
  T_ex = tex_home$overall$T_ex,
  pct_attended_on_corridor = NA_real_, eligible_corridor_pairs = NA_real_,
  pct_origin_provider_pairs_on_corridor = NA_real_, solver_seconds = NA_real_
)
comparison <- rbind(home_row, comparison)

for (result in scenario_rows) {
  stopifnot(
    abs(sum(result$assignment$assigned_n) - 38069) < 1e-6,
    max(abs(result$row_allocated - nodes$demand_n)) < 1e-6,
    all(result$column_allocated <= capacity + 1e-6),
    result$big_m_assigned < 1e-8,
    result$integral_solution,
    result$T_min_dual <= home_lp$overall$T_min_home + 1e-8,
    result$T_min_dual <= result$T_obs_dual,
    result$T_ex_dual >= 0,
    result$T_ex_dual <= 1
  )
}

# Keep only aggregate observed burden and sparse assignment in the restricted
# RDS; no exact home or workplace location is written to public outputs.
save_results <- lapply(scenario_rows, function(result) {
  result$observed_burden_summary <- c(
    n = length(result$observed_burden),
    mean = mean(result$observed_burden),
    median = stats::median(result$observed_burden),
    p95 = unname(stats::quantile(result$observed_burden, 0.95))
  )
  result$observed_burden <- NULL
  result$row_allocated <- NULL
  result$column_allocated <- NULL
  result
})
save_analytic(
  list(
    scenarios = save_results,
    comparison = comparison,
    definition = list(
      work_proxy = paste(
        "LODES8 2023 worker-weighted work-tract centroid by home tract;",
        "not individual subsidy-family workplace"
      ),
      detour_formula = "(|H-P| + |P-W| - |H-W|) at 50 km/h",
      dual_cost = paste(
        "minimum of routed home-provider time and Euclidean detour proxy when",
        "detour <= tau; otherwise home-provider time"
      ),
      tau_minutes = TAU_MINUTES,
      caveat = paste(
        "LODES proxy and Euclidean detour do not establish an actual commute",
        "path; direction of T_ex change is empirical because both T_obs and",
        "T_min are redefined."
      )
    )
  ),
  "03_lp_workplace.rds", subdir = "analytic"
)
utils::write.csv(
  comparison,
  p03_path("outputs", "tables", "03_dual_anchor_comparison.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  do.call(rbind, lapply(save_results, function(result) data.frame(
    tau_min = result$tau_min,
    engine = "lpSolve::lp.transport/lp_solve",
    status = result$solver_status,
    solve_seconds = result$solve_seconds,
    positive_allocations = result$positive_allocations,
    big_m_assigned = result$big_m_assigned,
    integral_solution = result$integral_solution,
    stringsAsFactors = FALSE
  ))),
  p03_path("provenance", "03_dual_anchor_solver_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

primary <- save_results[["tau10"]]
append_key_number("T_obs_dual_anchor_tau10", primary$T_obs_dual, "minutes",
                  script_id, "LODES corridor proxy, tau=10", overwrite = TRUE)
append_key_number("T_min_dual_anchor_tau10", primary$T_min_dual, "minutes",
                  script_id, "LODES corridor proxy, tau=10", overwrite = TRUE)
append_key_number("Tex_dual_anchor_tau10", primary$T_ex_dual, "proportion",
                  script_id, "LODES corridor proxy, tau=10", overwrite = TRUE)
append_key_number("excess_minutes_dual_anchor_tau10",
                  primary$T_obs_dual - primary$T_min_dual, "minutes",
                  script_id, "LODES corridor proxy, tau=10", overwrite = TRUE)
append_key_number("excess_minutes_home_minus_dual_tau10",
                  tex_home$overall$excess_minutes -
                    (primary$T_obs_dual - primary$T_min_dual), "minutes",
                  script_id, "Positive means home-only absolute excess is larger",
                  overwrite = TRUE)
append_key_number("Tex_home_minus_dual_tau10",
                  tex_home$overall$T_ex - primary$T_ex_dual, "proportion",
                  script_id, "Positive means home-only index is larger",
                  overwrite = TRUE)

cat("P03 Step 3.3 passed. Dual-anchor scenarios:\n")
print(comparison)
