#!/usr/bin/env Rscript
# =============================================================================
# 03-4_solve_lp_maup.R -- tract versus block-group MAUP scale sensitivity
# =============================================================================
#
# Purpose : Re-solve the home-anchored transportation LP at census block-group
#           origins to gauge modifiable-areal-unit-problem (MAUP) sensitivity
#           of the excess-commuting index. The finer problem pairs 9,215
#           origin-age nodes with 1,237 providers (11,398,955 variables) and
#           yields T_min = 5.470 min; the index shifts only about 0.54 pp from
#           tract to block group. Intrazonal assignments keep the routed
#           centroid-to-provider time and are never zeroed.
#
# Phase   : 3 -- Excess commuting
# Reads   : data/analytic/01_demand_bg.rds, 01_supply.rds, 01_od_candidate.rds,
#           03_lp_home.rds, 03_Tex.rds, 02_observed_summary.rds;
#           data/interim/01_tiger2020_geographies.rds
# Writes  : data/analytic/03_maup.rds (restricted);
#           outputs/tables/03_maup_comparison.csv,
#           03_maup_age_comparison.csv;
#           provenance/03_maup_solver_metadata.csv;
#           headline keys in outputs/key_numbers.csv
# Gate    : optimal integral solution; all 38,069 children allocated; capacity
#           and age gates pass; no big-M flow; block-group T_min <= T_obs
#           overall and by age; T_ex lies in [0,1]
# Run     : Rscript scripts/03-4_solve_lp_maup.R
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

script_id <- "scripts/03-4_solve_lp_maup.R"
BIG_M_MINUTES <- 10000

demand <- readRDS(p03_path("data", "analytic", "01_demand_bg.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
candidate <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))
tiger <- readRDS(p03_path("data", "interim", "01_tiger2020_geographies.rds"))
home_lp <- readRDS(p03_path("data", "analytic", "03_lp_home.rds"))
tex_home <- readRDS(p03_path("data", "analytic", "03_Tex.rds"))
observed_summary <- readRDS(
  p03_path("data", "analytic", "02_observed_summary.rds")
)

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

# Same big-M cost-matrix and age-eligibility construction as Step 3.1, now at
# block-group origin scale rather than tract.
cost_origin <- matrix(
  BIG_M_MINUTES,
  nrow = length(origin_ids), ncol = length(provider_ids),
  dimnames = list(origin_ids, provider_ids)
)
candidate <- candidate[origin_level == "block_group" & routing_status == "ok"]
positions <- cbind(
  match(candidate$origin_id, origin_ids),
  match(candidate$facility_id, provider_ids)
)
if (anyNA(positions)) stop("BG candidate linkage failed.", call. = FALSE)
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

eligible_capacity <- vapply(seq_len(nrow(cost_age)), function(row) {
  sum(capacity[cost_age[row, ] < BIG_M_MINUTES])
}, numeric(1))
if (any(eligible_capacity < nodes$demand_n)) {
  stop("At least one BG-age node lacks eligible capacity.", call. = FALSE)
}

started <- proc.time()[[3]]
solution <- lpSolve::lp.transport(
  cost.mat = cost_age,
  direction = "min",
  row.signs = rep("=", nrow(nodes)), row.rhs = nodes$demand_n,
  col.signs = rep("<=", length(capacity)), col.rhs = capacity,
  presolve = 1, compute.sens = 0, integers = NULL
)
solve_seconds <- proc.time()[[3]] - started
if (solution$status != 0L) {
  stop("BG transportation LP failed; status ", solution$status,
       call. = FALSE)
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
  travel_time_min = cost_age[positive],
  stringsAsFactors = FALSE
)
assignment$total_minutes <- assignment$assigned_n * assignment$travel_time_min

provider_bg_index <- sf::st_within(supply, tiger$block_groups)
if (any(lengths(provider_bg_index) != 1L)) {
  stop("Provider BG assignment failed.", call. = FALSE)
}
provider_bg <- stats::setNames(
  as.character(tiger$block_groups$GEOID[
    unlist(provider_bg_index, use.names = FALSE)
  ]),
  supply$facility_id
)
# Intrazonal flags only: the assigned travel time is always the routed
# centroid-to-provider minute value, never zeroed for a same-BG provider.
# within_origin_tract compares the shared 11-character tract prefix.
assignment$provider_bg <- unname(provider_bg[assignment$facility_id])
assignment$within_origin_bg <- assignment$origin_id == assignment$provider_bg
assignment$within_origin_tract <- substr(assignment$origin_id, 1, 11) ==
  substr(assignment$provider_bg, 1, 11)

t_min_bg <- sum(assignment$total_minutes) / sum(assignment$assigned_n)
t_obs <- observed_summary$overall$mean_min
t_ex_bg <- (t_obs - t_min_bg) / t_obs

age <- data.table::as.data.table(assignment)[, .(
  n = sum(assigned_n),
  T_min = sum(total_minutes) / sum(assigned_n),
  pct_optimal_within_bg = 100 *
    sum(assigned_n[within_origin_bg]) / sum(assigned_n),
  pct_optimal_within_tract = 100 *
    sum(assigned_n[within_origin_tract]) / sum(assigned_n)
), by = age_band]
age_observed <- observed_summary$age[, c("level", "mean_min")]
names(age_observed) <- c("age_band", "T_obs")
age <- merge(age, age_observed, by = "age_band", all.x = TRUE)
age$T_ex <- (age$T_obs - age$T_min) / age$T_obs

comparison <- data.frame(
  geography = c("Census tract", "Census block group"),
  origins = c(length(unique(substr(nodes$origin_id, 1, 11))),
              length(origin_ids)),
  origin_age_nodes = c(NA_integer_, nrow(nodes)),
  variables = c(NA_real_, length(cost_age)),
  T_obs = c(t_obs, t_obs),
  T_min = c(home_lp$overall$T_min_home, t_min_bg),
  excess_minutes = c(
    t_obs - home_lp$overall$T_min_home,
    t_obs - t_min_bg
  ),
  T_ex = c(tex_home$overall$T_ex, t_ex_bg),
  pct_optimal_within_unit = c(
    home_lp$overall$pct_optimal_within_tract,
    100 * sum(assignment$assigned_n[assignment$within_origin_bg]) /
      sum(assignment$assigned_n)
  ),
  pct_optimal_within_tract = c(
    home_lp$overall$pct_optimal_within_tract,
    100 * sum(assignment$assigned_n[assignment$within_origin_tract]) /
      sum(assignment$assigned_n)
  ),
  stringsAsFactors = FALSE
)

row_allocated <- rowSums(allocation)
column_allocated <- colSums(allocation)
big_m_assigned <- sum(allocation[cost_age >= BIG_M_MINUTES])
integral <- all(abs(assignment$assigned_n - round(assignment$assigned_n)) < 1e-7)
stopifnot(
  abs(sum(assignment$assigned_n) - 38069) < 1e-6,
  max(abs(row_allocated - nodes$demand_n)) < 1e-6,
  all(column_allocated <= capacity + 1e-6),
  big_m_assigned < 1e-8,
  integral,
  t_min_bg <= t_obs,
  t_ex_bg >= 0, t_ex_bg <= 1,
  all(age$T_min <= age$T_obs),
  all(age$T_ex >= 0 & age$T_ex <= 1)
)

save_analytic(
  list(
    assignment = assignment,
    comparison = comparison,
    age = as.data.frame(age),
    solver = list(
      engine = "lpSolve::lp.transport/lp_solve",
      status = solution$status,
      solve_seconds = solve_seconds,
      big_m_minutes = BIG_M_MINUTES,
      big_m_assigned = big_m_assigned,
      integral_solution = integral,
      positive_allocations = nrow(assignment)
    ),
    intrazonal_rule = paste(
      "BG centroid-to-provider routed time retained; providers in the same BG",
      "are not assigned zero time. Within-unit shares use official 2020 BG."
    )
  ),
  "03_maup.rds", subdir = "analytic"
)
utils::write.csv(
  comparison, p03_path("outputs", "tables", "03_maup_comparison.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  as.data.frame(age),
  p03_path("outputs", "tables", "03_maup_age_comparison.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  data.frame(
    engine = "lpSolve::lp.transport/lp_solve",
    status = solution$status,
    origin_age_nodes = nrow(nodes),
    providers = length(provider_ids),
    variables = length(cost_age),
    positive_allocations = nrow(assignment),
    solve_seconds = solve_seconds,
    big_m_assigned = big_m_assigned,
    integral_solution = integral
  ),
  p03_path("provenance", "03_maup_solver_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

append_key_number("T_min_block_group", t_min_bg, "minutes", script_id,
                  "Block-group age transportation LP", overwrite = TRUE)
append_key_number("Tex_block_group", t_ex_bg, "proportion", script_id,
                  "Block-group age transportation LP", overwrite = TRUE)
append_key_number("Tex_bg_minus_tract", t_ex_bg - tex_home$overall$T_ex,
                  "proportion", script_id,
                  "Positive means BG excess index is larger", overwrite = TRUE)
append_key_number("pct_optimal_within_home_bg",
                  comparison$pct_optimal_within_unit[2], "percent", script_id,
                  "Optimal BG assignment within origin BG", overwrite = TRUE)

cat("P03 Step 3.4 passed: tract/BG T_min =",
    round(comparison$T_min[1], 5), "/", round(comparison$T_min[2], 5),
    "; T_ex =", round(comparison$T_ex[1], 5), "/",
    round(comparison$T_ex[2], 5), "; solve seconds =",
    round(solve_seconds, 2), ".\n")
print(comparison)
