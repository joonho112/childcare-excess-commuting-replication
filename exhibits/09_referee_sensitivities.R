# =============================================================================
# exhibits/09_referee_sensitivities.R -- review-round-1 sensitivity analyses
# =============================================================================
#
# Purpose : Three sensitivities added in peer review, each drawing on the frozen
#           analytic objects:
#             (1) Reconciled-capacity LP -- the primary tract problem re-solved
#                 with capacity_effective_reconciled = max(licensed day slots,
#                 observed dyads); yields T_ex = 60.14% (Table 2 reconciled row).
#                 A gate re-solves the primary problem and checks T_min against
#                 5.39705534687016 to 1e-9 before reporting.
#             (2) Paired-difference bootstrap CIs from the existing 1,000
#                 replicates (infant vs other ages; rest vs Black Belt;
#                 Birmingham vs Mobile) -- OSM Table E.2.
#             (3) Centroid-based observed mean -- grain-asymmetry concordance
#                 (exact-home vs tract-centroid routing).
#
# Reads   : data/analytic/01_demand_tract.rds, 01_supply.rds, 01_od_candidate.rds,
#           02_observed_summary.rds, 03_Tex_bootstrap.rds, 01_observed_commute.rds,
#           01_dyad_geography.rds, 01_dyads.rds
# Writes  : outputs/tables/09_referee_sensitivities.csv (+ console log)
# Run     : Rscript exhibits/09_referee_sensitivities.R   (from the repo root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(sf); library(lpSolve)
})

# Portable repository root: read the analytic objects and write the sensitivity
# table inside the package's own tree (run from the repository root).
P03 <- normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE)
OUT <- file.path(P03, "outputs", "tables", "09_referee_sensitivities.csv")
p <- function(...) file.path(P03, ...)
if (!dir.exists(p("data", "analytic"))) {
  stop("No analytic objects in data/analytic/. This script re-solves the LP from ",
       "the pipeline's objects; obtain the data (DATA_ACCESS.md) and run ",
       "scripts/01-1 ... 06-1 first.", call. = FALSE)
}
BIG_M <- 10000

results <- list()

## (1) Reconciled-capacity LP --------------------------------------------------
demand <- sf::st_drop_geometry(readRDS(p("data", "analytic", "01_demand_tract.rds")))
supply <- readRDS(p("data", "analytic", "01_supply.rds"))
candidate <- as.data.table(readRDS(p("data", "analytic", "01_od_candidate.rds")))
obs_sum <- readRDS(p("data", "analytic", "02_observed_summary.rds"))

nodes <- demand |>
  group_by(origin_id, age_band) |>
  summarise(demand_n = sum(demand_n), .groups = "drop") |>
  arrange(origin_id, age_band)
nodes$age_band <- as.character(nodes$age_band)

origin_ids <- sort(unique(nodes$origin_id))
supply <- supply[order(supply$facility_id), ]
provider_ids <- as.character(supply$facility_id)

cost_origin <- matrix(BIG_M, nrow = length(origin_ids),
                      ncol = length(provider_ids),
                      dimnames = list(origin_ids, provider_ids))
candidate <- candidate[origin_level == "tract" & routing_status == "ok"]
pos <- cbind(match(candidate$origin_id, origin_ids),
             match(candidate$facility_id, provider_ids))
stopifnot(!anyNA(pos))
cost_origin[pos] <- candidate$travel_time_min

cost_age <- cost_origin[match(nodes$origin_id, origin_ids), , drop = FALSE]
row_age <- nodes$age_band
inelig <- list(
  `Infant (<1)` = which(!supply$eligible_infant_toddler),
  `Toddler (1-<3)` = which(!supply$eligible_infant_toddler),
  `Preschool (3-<6)` = which(!supply$eligible_preschool),
  `School-age (6+)` = which(!supply$eligible_school_age)
)
for (age in names(inelig)) {
  rows <- which(row_age == age); cols <- inelig[[age]]
  if (length(rows) && length(cols)) cost_age[rows, cols] <- BIG_M
}

solve_lp <- function(capacity) {
  sol <- lpSolve::lp.transport(
    cost.mat = cost_age, direction = "min",
    row.signs = rep("=", nrow(nodes)), row.rhs = nodes$demand_n,
    col.signs = rep("<=", length(capacity)), col.rhs = capacity,
    presolve = 1, compute.sens = 0, integers = NULL
  )
  stopifnot(sol$status == 0L)
  alloc <- sol$solution
  used <- alloc > 1e-8
  stopifnot(max(abs(alloc[used] - round(alloc[used]))) < 1e-6)
  stopifnot(all(cost_age[which(used, arr.ind = TRUE)] < BIG_M))
  sum(alloc * cost_age) / sum(nodes$demand_n)
}

cap_primary <- as.numeric(supply$capacity_effective_primary)
cap_recon <- as.numeric(supply$capacity_effective_reconciled)
stopifnot(sum(cap_primary) == 81055L, sum(cap_recon) == 82363L)

t0 <- proc.time()[[3]]
tmin_primary_check <- solve_lp(cap_primary)
t1 <- proc.time()[[3]]
tmin_recon <- solve_lp(cap_recon)
t2 <- proc.time()[[3]]

T_obs <- obs_sum$overall$mean_min
stopifnot(abs(tmin_primary_check - 5.39705534687016) < 1e-9)  # replication gate
tex_recon <- (T_obs - tmin_recon) / T_obs

results$lp <- data.frame(
  quantity = c("T_min_primary_replication", "T_min_reconciled",
               "Tex_reconciled", "excess_min_reconciled",
               "solve_s_primary", "solve_s_reconciled"),
  value = c(tmin_primary_check, tmin_recon, tex_recon, T_obs - tmin_recon,
            t1 - t0, t2 - t1)
)
cat(sprintf("Reconciled capacity: T_min %.6f (primary %.6f), Tex %.6f\n",
            tmin_recon, tmin_primary_check, tex_recon))

## (2) Paired-difference bootstrap CIs -----------------------------------------
boot <- readRDS(p("data", "analytic", "03_Tex_bootstrap.rds"))
reps <- as.data.table(boot$replicates)
wide <- dcast(reps, replicate ~ level, value.var = "T_ex")

pair_ci <- function(a, b, label) {
  d <- wide[[a]] - wide[[b]]
  q <- quantile(d, c(0.025, 0.975), names = FALSE)
  data.frame(contrast = label, mean_diff = mean(d),
             ci_low = q[1], ci_high = q[2],
             pct_positive = mean(d > 0))
}
pairs <- rbind(
  pair_ci("Infant (<1)", "Toddler (1-<3)", "infant_minus_toddler"),
  pair_ci("Infant (<1)", "Preschool (3-<6)", "infant_minus_preschool"),
  pair_ci("Infant (<1)", "School-age (6+)", "infant_minus_schoolage"),
  pair_ci("Rest of Alabama", "Black Belt (23 counties)", "rest_minus_blackbelt"),
  pair_ci("Birmingham", "Mobile", "birmingham_minus_mobile")
)
print(pairs)
results$pairs <- data.frame(
  quantity = paste0(
    rep(pairs$contrast, each = 4),
    c("_mean", "_lo", "_hi", "_pctpos")
  ),
  value = as.vector(t(as.matrix(pairs[, c("mean_diff", "ci_low",
                                          "ci_high", "pct_positive")])))
)

## (3) Centroid-based observed mean ---------------------------------------------
observed <- readRDS(p("data", "analytic", "01_observed_commute.rds"))
geography <- readRDS(p("data", "analytic", "01_dyad_geography.rds"))
dyads_fac <- as.data.table(sf::st_drop_geometry(
  readRDS(p("data", "analytic", "01_dyads.rds"))
))[, .(dyad_id, facility_id)]
obs_dt <- as.data.table(observed)[, .(dyad_id, travel_time_min)]
obs_dt <- merge(obs_dt, dyads_fac, by = "dyad_id")
obs_dt <- merge(obs_dt, as.data.table(geography)[, .(dyad_id, tract_geoid)],
                by = "dyad_id")
cand_key <- candidate[, .(origin_id, facility_id, cand_min = travel_time_min)]
obs_dt <- merge(obs_dt, cand_key,
                by.x = c("tract_geoid", "facility_id"),
                by.y = c("origin_id", "facility_id"), all.x = TRUE)
n_match <- sum(!is.na(obs_dt$cand_min))
centroid_mean <- mean(obs_dt$cand_min, na.rm = TRUE)
exact_matched <- mean(obs_dt$travel_time_min[!is.na(obs_dt$cand_min)])
results$grain <- data.frame(
  quantity = c("n_dyads_with_centroid_cost", "share_matched",
               "centroid_observed_mean_matched", "exact_observed_mean_matched",
               "exact_observed_mean_all"),
  value = c(n_match, n_match / nrow(obs_dt), centroid_mean, exact_matched,
            mean(obs_dt$travel_time_min))
)
cat(sprintf(
  "Centroid observed mean %.4f vs exact (matched) %.4f (matched %d of %d)\n",
  centroid_mean, exact_matched, n_match, nrow(obs_dt)
))

out <- do.call(rbind, results)
write.csv(out, OUT, row.names = FALSE)
cat("Wrote", OUT, "\n")
