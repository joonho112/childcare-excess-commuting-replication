#!/usr/bin/env Rscript
# =============================================================================
# 03-1_solve_lp_home.R -- capacity-constrained home-anchored transportation LP
# =============================================================================
#
# Purpose : Solve the core capacity-constrained, home-anchored transportation
#           linear program that routes every child to a licensed, age-eligible
#           provider at minimum total travel time, yielding the minimum
#           feasible mean commute T_min. The primary tract problem pairs 4,565
#           origin-age demand nodes with 1,237 providers (5,646,905 decision
#           variables) and returns T_min = 5.397 min -- the floor against
#           which observed excess commuting is measured in later steps.
#
# Phase   : 3 -- Excess commuting
# Reads   : data/analytic/01_demand_tract.rds, 01_supply.rds,
#           01_od_candidate.rds, 02_observed_summary.rds;
#           data/interim/01_tiger2020_geographies.rds
# Writes  : data/analytic/03_lp_home.rds (restricted sparse assignment);
#           outputs/tables/03_lp_home_summary.csv;
#           provenance/03_lp_solver_metadata.csv;
#           headline keys in outputs/key_numbers.csv
# Gate    : solver reaches a feasible optimum; all 38,069 children allocated;
#           provider capacity and age eligibility respected; no big-M arc
#           carries flow at the optimum; continuous solution integral to
#           1e-7; T_min <= T_obs overall and within every age band
# Run     : Rscript scripts/03-1_solve_lp_home.R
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

script_id <- "scripts/03-1_solve_lp_home.R"
BIG_M_MINUTES <- 10000

demand <- readRDS(p03_path("data", "analytic", "01_demand_tract.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
candidate <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))
observed_summary <- readRDS(
  p03_path("data", "analytic", "02_observed_summary.rds")
)
tiger <- readRDS(p03_path("data", "interim", "01_tiger2020_geographies.rds"))

demand_plain <- sf::st_drop_geometry(demand)
nodes <- demand_plain |>
  dplyr::group_by(origin_id, age_band) |>
  dplyr::summarise(demand_n = sum(demand_n), .groups = "drop") |>
  dplyr::arrange(origin_id, age_band)
nodes$age_band <- as.character(nodes$age_band)

origin_ids <- sort(unique(nodes$origin_id))
supply <- supply[order(supply$facility_id), ]
provider_ids <- as.character(supply$facility_id)

# Build the origin x provider cost matrix in minutes. Every cell starts at the
# big-M sentinel (10000); routed OSRM times overwrite only the OD pairs that
# resolved, so any unroutable pair remains effectively forbidden to the LP.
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
if (anyNA(positions)) {
  stop("Candidate OD failed LP universe linkage.", call. = FALSE)
}
cost_origin[positions] <- candidate$travel_time_min

cost_age <- cost_origin[match(nodes$origin_id, origin_ids), , drop = FALSE]
row_age <- nodes$age_band
ineligible_columns <- list(
  `Infant (<1)` = which(!supply$eligible_infant_toddler),
  `Toddler (1-<3)` = which(!supply$eligible_infant_toddler),
  `Preschool (3-<6)` = which(!supply$eligible_preschool),
  `School-age (6+)` = which(!supply$eligible_school_age)
)
# Forbid age-ineligible arcs by resetting them to big-M: infants and toddlers
# to providers without infant-toddler licensing, preschool and school-age to
# providers not licensed for their band. The optimum must never use these.
for (age in names(ineligible_columns)) {
  rows <- which(row_age == age)
  columns <- ineligible_columns[[age]]
  if (length(rows) && length(columns)) cost_age[rows, columns] <- BIG_M_MINUTES
}

capacity <- as.numeric(supply$capacity_effective_primary)
eligible_capacity_by_node <- vapply(seq_len(nrow(cost_age)), function(row) {
  sum(capacity[cost_age[row, ] < BIG_M_MINUTES])
}, numeric(1))
if (any(eligible_capacity_by_node < nodes$demand_n)) {
  stop("At least one origin-age node lacks sufficient eligible candidates.",
       call. = FALSE)
}

# Transportation LP: demand met exactly (row.signs "="), provider capacity
# never exceeded (col.signs "<="), total routed child-minutes minimized. The
# big-M mass is checked below to confirm no forbidden arc carries flow.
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
  stop("Home-anchored transportation LP did not reach an optimum; status ",
       solution$status, call. = FALSE)
}

allocation_matrix <- solution$solution
positive <- which(allocation_matrix > 1e-8, arr.ind = TRUE)
assignment <- data.frame(
  node_index = positive[, "row"],
  provider_index = positive[, "col"],
  origin_id = nodes$origin_id[positive[, "row"]],
  age_band = nodes$age_band[positive[, "row"]],
  facility_id = provider_ids[positive[, "col"]],
  assigned_n = allocation_matrix[positive],
  travel_time_min = cost_age[positive],
  stringsAsFactors = FALSE
)
assignment$total_minutes <- assignment$assigned_n * assignment$travel_time_min

provider_index <- sf::st_within(supply, tiger$tracts)
if (any(lengths(provider_index) != 1L)) {
  stop("Provider tract assignment failed in LP QA.", call. = FALSE)
}
provider_tract <- stats::setNames(
  as.character(tiger$tracts$GEOID[unlist(provider_index, use.names = FALSE)]),
  supply$facility_id
)
assignment$provider_tract <- unname(provider_tract[assignment$facility_id])
assignment$within_origin_tract <- assignment$origin_id == assignment$provider_tract

row_allocated <- rowSums(allocation_matrix)
column_allocated <- colSums(allocation_matrix)
big_m_assigned <- sum(allocation_matrix[cost_age >= BIG_M_MINUTES])
t_min_home <- sum(assignment$total_minutes) / sum(assignment$assigned_n)
t_obs <- observed_summary$overall$mean_min

age_summary <- data.table::as.data.table(assignment)[, .(
  demand_n = sum(assigned_n),
  total_minutes = sum(total_minutes),
  T_min_home = sum(total_minutes) / sum(assigned_n),
  pct_optimal_within_tract = 100 * sum(assigned_n[within_origin_tract]) /
    sum(assigned_n)
), by = age_band]
observed_age <- observed_summary$age[, c("level", "mean_min")]
names(observed_age) <- c("age_band", "T_obs")
age_summary <- merge(age_summary, observed_age, by = "age_band", all.x = TRUE)

overall <- data.frame(
  stratum = "Overall",
  demand_n = sum(assignment$assigned_n),
  T_obs = t_obs,
  T_min_home = t_min_home,
  pct_optimal_within_tract = 100 * sum(
    assignment$assigned_n[assignment$within_origin_tract]
  ) / sum(assignment$assigned_n),
  stringsAsFactors = FALSE
)
summary_table <- rbind(
  overall,
  data.frame(
    stratum = age_summary$age_band,
    demand_n = age_summary$demand_n,
    T_obs = age_summary$T_obs,
    T_min_home = age_summary$T_min_home,
    pct_optimal_within_tract = age_summary$pct_optimal_within_tract
  )
)

stopifnot(
  sum(nodes$demand_n) == 38069L,
  abs(sum(assignment$assigned_n) - sum(nodes$demand_n)) < 1e-6,
  max(abs(as.numeric(row_allocated) - nodes$demand_n)) < 1e-6,
  all(column_allocated <= capacity + 1e-6),
  big_m_assigned < 1e-8,
  t_min_home <= t_obs,
  all(age_summary$T_min_home <= age_summary$T_obs),
  all(abs(assignment$assigned_n - round(assignment$assigned_n)) < 1e-7)
)

save_analytic(
  list(
    assignment = assignment,
    overall = overall,
    age = as.data.frame(age_summary),
    provider_allocated = data.frame(
      facility_id = provider_ids,
      allocated_n = column_allocated,
      capacity = capacity,
      utilization = column_allocated / capacity
    ),
    solver = list(
      engine = "lpSolve::lp.transport/lp_solve",
      status = solution$status,
      solve_seconds = solve_seconds,
      objective_total_minutes = sum(assignment$total_minutes),
      big_m_minutes = BIG_M_MINUTES,
      big_m_assigned = big_m_assigned,
      continuous_relaxation = TRUE,
      integral_solution = TRUE
    )
  ),
  "03_lp_home.rds", subdir = "analytic"
)
utils::write.csv(
  summary_table, p03_path("outputs", "tables", "03_lp_home_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  data.frame(
    field = c(
      "engine", "status", "origin_age_nodes", "providers", "variables",
      "positive_allocations", "solve_seconds", "big_m_minutes",
      "big_m_assigned", "maximum_capacity_violation",
      "maximum_demand_violation", "integral_solution"
    ),
    value = c(
      "lpSolve::lp.transport/lp_solve", solution$status, nrow(nodes),
      length(provider_ids), length(cost_age), nrow(assignment), solve_seconds,
      BIG_M_MINUTES, big_m_assigned,
      max(column_allocated - capacity),
      max(abs(as.numeric(row_allocated) - nodes$demand_n)), TRUE
    )
  ),
  p03_path("provenance", "03_lp_solver_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

append_key_number("T_min_home", t_min_home, "minutes", script_id,
                  "Tract-age home-anchored LP; primary licensed capacity",
                  overwrite = TRUE)
append_key_number("pct_optimal_within_home_tract",
                  overall$pct_optimal_within_tract, "percent", script_id,
                  "Share of optimal assigned children within origin tract",
                  overwrite = TRUE)
for (index in seq_len(nrow(age_summary))) {
  key <- paste0(
    "T_min_home_age_",
    gsub("[^a-z0-9]+", "_", tolower(age_summary$age_band[index]))
  )
  append_key_number(key, age_summary$T_min_home[index], "minutes", script_id,
                    age_summary$age_band[index], overwrite = TRUE)
}

cat("P03 Step 3.1 passed: T_min_home =", round(t_min_home, 4),
    "minutes vs T_obs =", round(t_obs, 4), "; solver seconds =",
    round(solve_seconds, 2), ".\n")
cat("LP nodes/variables/positive allocations:", nrow(nodes), "/",
    length(cost_age), "/", nrow(assignment), "; big-M assigned =",
    big_m_assigned, ".\n")
