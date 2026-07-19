#!/usr/bin/env Rscript

# =============================================================================
# 01-4_route_commutes.R -- route observed trips and the candidate OD matrix
# =============================================================================
#
# Purpose : Route every observed home-to-attended-provider trip (38,069 dyads)
#           and the tract/block-group-origin-to-provider candidate OD matrix on
#           the LOCAL Alabama OSRM road network, returning travel time and road
#           distance. The candidate matrix is prefiltered to a 165 km Euclidean
#           radius; a completeness check proves that prefilter discards no route
#           of 90 minutes or less. Restricted coordinates never leave localhost.
#
# Phase   : 1 -- Data build
# Reads   : data/analytic/01_dyads.rds, 01_supply.rds, 01_demand_tract.rds,
#           01_demand_bg.rds; PATH_OSRM_PBF (pinned graph); PATH_TUSCALOOSA_TRAVEL
#           (aggregate QA comparison)
# Writes  : data/analytic/01_observed_commute.rds, 01_od_candidate.rds;
#           data/interim/01_routing_{observed,candidate}_chunks/ (resumable
#           caches); provenance/01_routing_metadata.csv;
#           outputs/tables/01_routing_qa_summary.csv
# Gate    : OSRM PBF md5 + sha256 and engine version pinned; localhost-only
#           routing (assert_local_osrm); no <=90 min route excluded by prefilter
# Run     : Rscript scripts/01-4_route_commutes.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1, timeout = 300)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))
source(file.path("R", "fct_routing.R"))

required_packages <- c("sf", "dplyr", "curl", "jsonlite", "digest", "data.table")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/01-4_route_commutes.R"
PREFILTER_KM <- 165
MAX_REQUIRED_MINUTES <- 90
OSRM_VERSION <- "v26.7.3"
PBF_MD5 <- "04347a351cbf464e507978720d61a797"
PBF_SHA256 <- "7a570fa1db7c5d9ce83cad9c02f9ed1f9093beef0d9738d4d9f5a9c5c6b2477c"
# libcurl handles inherited through forked R processes can cross-contaminate
# responses. Use one process for routing; the local OSRM backend itself uses 12
# threads. This was confirmed by exact one-to-one reroute spot checks.
workers <- 1L
routing_executor <- "sequential_curl_osrm12"

if (!identical(unname(tools::md5sum(PATH_OSRM_PBF)), PBF_MD5) ||
    !identical(digest::digest(PATH_OSRM_PBF, algo = "sha256", file = TRUE,
                             serialize = FALSE), PBF_SHA256)) {
  stop("Fixed Alabama PBF hash mismatch.", call. = FALSE)
}
version <- trimws(system2("osrm-routed", "--version", stdout = TRUE))[[1]]
if (!identical(version, OSRM_VERSION)) {
  stop("OSRM version mismatch.", call. = FALSE)
}
assert_local_osrm(P03_OSRM_URL)

dyads <- readRDS(p03_path("data", "analytic", "01_dyads.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
demand_tract <- readRDS(p03_path("data", "analytic", "01_demand_tract.rds"))
demand_bg <- readRDS(p03_path("data", "analytic", "01_demand_bg.rds"))

if (nrow(dyads) != 38069L || nrow(supply) != 1237L) {
  stop("Canonical dyad/supply universe changed.", call. = FALSE)
}

route_task_batches <- function(tasks, origin_xy, destination_xy,
                               fingerprint, batch_size = 120L) {
  groups <- split(seq_along(tasks), ceiling(seq_along(tasks) / batch_size))
  out <- vector("list", length(tasks))
  started <- proc.time()[[3]]
  for (group_number in seq_along(groups)) {
    indexes <- groups[[group_number]]
    results <- lapply(
      tasks[indexes], route_cached_block,
      origin_xy = origin_xy, destination_xy = destination_xy,
      base_url = P03_OSRM_URL, fingerprint = fingerprint
    )
    if (any(vapply(results, inherits, logical(1), what = "try-error"))) {
      stop("At least one local routing task failed.", call. = FALSE)
    }
    out[indexes] <- results
    message(
      "Routing task batch ", group_number, "/", length(groups),
      " complete (", max(indexes), "/", length(tasks), " requests)."
    )
  }
  attr(out, "elapsed_seconds") <- proc.time()[[3]] - started
  out
}

# A. Individual observed home-to-attended-provider routes --------------------
dyad_plain <- sf::st_drop_geometry(dyads)
observed_origin_xy <- as.matrix(dyad_plain[, c("home_longitude", "home_latitude")])
observed_destination_xy <- as.matrix(
  dyad_plain[, c("provider_longitude", "provider_latitude")]
)
pair_blocks <- split(seq_len(nrow(dyads)), ceiling(seq_len(nrow(dyads)) / 50L))
observed_cache <- p03_path("data", "interim", "01_routing_observed_chunks")
dir.create(observed_cache, recursive = TRUE, showWarnings = FALSE)
observed_fingerprint <- digest::digest(
  list(
    dyad_id = dyads$dyad_id,
    origins = round(observed_origin_xy, 7),
    destinations = round(observed_destination_xy, 7),
    pbf = PBF_SHA256,
    osrm = OSRM_VERSION,
    profile = "car",
    routing_executor = routing_executor
  ),
  algo = "sha256", serialize = TRUE
)
observed_tasks <- lapply(seq_along(pair_blocks), function(index) {
  ids <- pair_blocks[[index]]
  list(
    origin_index = ids,
    destination_index = ids,
    origin_block = index,
    destination_block = index,
    cache_path = file.path(observed_cache, sprintf("pair_%04d.rds", index))
  )
})
observed_chunks <- route_task_batches(
  observed_tasks, observed_origin_xy, observed_destination_xy,
  observed_fingerprint, batch_size = 120L
)

# Each observed block routes the same index set as both origins and
# destinations, so the matched home-to-attended-provider trip is the diagonal.
observed_rows <- lapply(seq_along(observed_chunks), function(index) {
  chunk <- observed_chunks[[index]]
  positions <- seq_along(chunk$origin_index)
  data.frame(
    dyad_id = dyads$dyad_id[chunk$origin_index],
    travel_time_min = diag(chunk$durations_s) / 60,
    route_km = diag(chunk$distances_m) / 1000,
    stringsAsFactors = FALSE
  )
})
observed <- data.table::rbindlist(observed_rows)
home_xy_projected <- sf::st_coordinates(dyads)
observed[, euclid_km := sqrt(
  (home_xy_projected[, 1] - dyads$provider_x_26930)^2 +
    (home_xy_projected[, 2] - dyads$provider_y_26930)^2
) / 1000]
observed[, routing_status := data.table::fifelse(
  is.na(travel_time_min) | is.na(route_km), "unreachable", "ok"
)]
data.table::setorder(observed, dyad_id)

# B. Tract and BG centroid-to-provider candidate OD --------------------------
unique_origins <- function(demand, level) {
  keep <- !duplicated(demand$origin_id)
  out <- demand[keep, c("origin_id", "origin_n", "geometry")]
  out$origin_level <- level
  out
}
origins <- rbind(
  unique_origins(demand_tract, "tract"),
  unique_origins(demand_bg, "block_group")
)
origins <- origins[order(origins$origin_level, origins$origin_id), ]
supply <- supply[order(supply$facility_id), ]
origins_wgs84 <- sf::st_transform(origins, 4326)
supply_wgs84 <- sf::st_transform(supply, 4326)
origin_xy_wgs84 <- sf::st_coordinates(origins_wgs84)
provider_xy_wgs84 <- sf::st_coordinates(supply_wgs84)
origin_xy_projected <- sf::st_coordinates(origins)
provider_xy_projected <- sf::st_coordinates(supply)

candidate_cache <- p03_path("data", "interim", "01_routing_candidate_chunks")
dir.create(candidate_cache, recursive = TRUE, showWarnings = FALSE)
candidate_fingerprint <- digest::digest(
  list(
    origin_level = origins$origin_level,
    origin_id = origins$origin_id,
    origin_xy = round(origin_xy_wgs84, 7),
    facility_id = supply$facility_id,
    provider_xy = round(provider_xy_wgs84, 7),
    prefilter_km = PREFILTER_KM,
    pbf = PBF_SHA256,
    osrm = OSRM_VERSION,
    profile = "car",
    routing_executor = routing_executor
  ),
  algo = "sha256", serialize = TRUE
)
candidate_tasks <- make_block_tasks(
  nrow(origins), nrow(supply), candidate_cache, 50L, 50L
)
candidate_chunks <- route_task_batches(
  candidate_tasks, origin_xy_wgs84, provider_xy_wgs84,
  candidate_fingerprint, batch_size = 120L
)

candidate_rows <- vector("list", length(candidate_chunks))
outer_le_90 <- 0L
all_pairs <- 0L
prefilter_pairs <- 0L
unreachable_prefilter <- 0L
# For each routed block: keep only OD pairs inside the 165 km Euclidean
# prefilter, and separately tally any DROPPED pair that still routes in <=90
# minutes (outer_le_90). The final gate requires that tally to be zero, proving
# the prefilter discards no trip within the analysis time horizon.
for (index in seq_along(candidate_chunks)) {
  chunk <- candidate_chunks[[index]]
  oi <- chunk$origin_index
  di <- chunk$destination_index
  dx <- outer(origin_xy_projected[oi, 1], provider_xy_projected[di, 1], "-")
  dy <- outer(origin_xy_projected[oi, 2], provider_xy_projected[di, 2], "-")
  euclid_km <- sqrt(dx^2 + dy^2) / 1000
  durations_min <- chunk$durations_s / 60
  route_km <- chunk$distances_m / 1000
  in_prefilter <- euclid_km <= PREFILTER_KM
  positions <- which(in_prefilter, arr.ind = TRUE)
  all_pairs <- all_pairs + length(euclid_km)
  prefilter_pairs <- prefilter_pairs + nrow(positions)
  outer_le_90 <- outer_le_90 + sum(
    !in_prefilter & is.finite(durations_min) &
      durations_min <= MAX_REQUIRED_MINUTES,
    na.rm = TRUE
  )
  unreachable_prefilter <- unreachable_prefilter + sum(
    in_prefilter & (!is.finite(durations_min) | !is.finite(route_km))
  )
  candidate_rows[[index]] <- data.table::data.table(
    origin_level = as.character(origins$origin_level[oi[positions[, "row"]]]),
    origin_id = as.character(origins$origin_id[oi[positions[, "row"]]]),
    facility_id = as.character(supply$facility_id[di[positions[, "col"]]]),
    travel_time_min = durations_min[positions],
    route_km = route_km[positions],
    euclid_km = euclid_km[positions],
    routing_status = data.table::fifelse(
      is.finite(durations_min[positions]) & is.finite(route_km[positions]),
      "ok", "unreachable"
    )
  )
}
candidate_od <- data.table::rbindlist(candidate_rows, use.names = TRUE)
data.table::setorder(candidate_od, origin_level, origin_id, facility_id)

origin_candidate_counts <- candidate_od[routing_status == "ok", .N,
  by = .(origin_level, origin_id)
]
all_origin_keys <- paste(origins$origin_level, origins$origin_id)
routed_origin_keys <- paste(
  origin_candidate_counts$origin_level, origin_candidate_counts$origin_id
)

stopifnot(
  nrow(observed) == nrow(dyads),
  !anyDuplicated(observed$dyad_id),
  all(observed$travel_time_min >= 0, na.rm = TRUE),
  all(observed$route_km >= 0, na.rm = TRUE),
  all_pairs == nrow(origins) * nrow(supply),
  nrow(candidate_od) == prefilter_pairs,
  !anyDuplicated(candidate_od, by = c("origin_level", "origin_id", "facility_id")),
  setequal(all_origin_keys, routed_origin_keys),
  max(candidate_od$euclid_km) <= PREFILTER_KM + 1e-8,
  outer_le_90 == 0L
)

save_analytic(as.data.frame(observed), "01_observed_commute.rds", subdir = "analytic")
save_analytic(as.data.frame(candidate_od), "01_od_candidate.rds", subdir = "analytic")

# Aggregate-only routing QA and comparison; no row-level values.
tuscaloosa <- readRDS(PATH_TUSCALOOSA_TRAVEL)
quantiles <- c(0.5, 0.9, 0.95, 0.99, 1)
qa_summary <- data.frame(
  dataset = c("P03 statewide observed", "Legacy Tuscaloosa comparison"),
  n = c(nrow(observed), nrow(tuscaloosa)),
  n_routed = c(sum(observed$routing_status == "ok"),
               sum(!is.na(tuscaloosa$travel_time_min))),
  mean_min = c(mean(observed$travel_time_min, na.rm = TRUE),
               mean(tuscaloosa$travel_time_min, na.rm = TRUE)),
  median_min = c(stats::median(observed$travel_time_min, na.rm = TRUE),
                 stats::median(tuscaloosa$travel_time_min, na.rm = TRUE)),
  p90_min = c(stats::quantile(observed$travel_time_min, .90, na.rm = TRUE),
              stats::quantile(tuscaloosa$travel_time_min, .90, na.rm = TRUE)),
  p95_min = c(stats::quantile(observed$travel_time_min, .95, na.rm = TRUE),
              stats::quantile(tuscaloosa$travel_time_min, .95, na.rm = TRUE)),
  p99_min = c(stats::quantile(observed$travel_time_min, .99, na.rm = TRUE),
              stats::quantile(tuscaloosa$travel_time_min, .99, na.rm = TRUE)),
  max_min = c(max(observed$travel_time_min, na.rm = TRUE),
              max(tuscaloosa$travel_time_min, na.rm = TRUE)),
  stringsAsFactors = FALSE
)
utils::write.csv(
  qa_summary, p03_path("outputs", "tables", "01_routing_qa_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

observed_elapsed <- attr(observed_chunks, "elapsed_seconds")
candidate_elapsed <- attr(candidate_chunks, "elapsed_seconds")
routing_metadata <- data.frame(
  field = c(
    "engine", "algorithm", "profile", "endpoint", "pbf_md5", "pbf_sha256",
    "prefilter_km", "outside_prefilter_pairs_le_90min", "observed_requests",
    "candidate_requests", "candidate_all_pairs", "candidate_prefilter_pairs",
    "candidate_unreachable_prefilter", "routing_executor", "routing_workers", "observed_seconds",
    "candidate_seconds"
  ),
  value = as.character(c(
    OSRM_VERSION, "MLD", "car", P03_OSRM_URL, PBF_MD5, PBF_SHA256,
    PREFILTER_KM, outer_le_90, length(observed_tasks), length(candidate_tasks),
    all_pairs, prefilter_pairs, unreachable_prefilter, routing_executor, workers,
    observed_elapsed, candidate_elapsed
  )),
  stringsAsFactors = FALSE
)
utils::write.csv(
  routing_metadata, p03_path("provenance", "01_routing_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

append_key_number("n_observed_routes_ok", sum(observed$routing_status == "ok"),
                  "dyads", script_id, "Fixed local OSRM car profile",
                  overwrite = TRUE)
append_key_number("routing_observed_median_min",
                  stats::median(observed$travel_time_min, na.rm = TRUE),
                  "minutes", script_id, "Preliminary routing QA",
                  overwrite = TRUE)
append_key_number("routing_observed_p95_min",
                  stats::quantile(observed$travel_time_min, .95, na.rm = TRUE),
                  "minutes", script_id, "Preliminary routing QA",
                  overwrite = TRUE)

cat("P03 Step 1.4 passed:", sum(observed$routing_status == "ok"), "/",
    nrow(observed), "observed dyads routed;", nrow(candidate_od),
    "candidate OD rows within", PREFILTER_KM, "km.\n")
cat("Observed time median/p95/max:",
    round(stats::median(observed$travel_time_min, na.rm = TRUE), 2), "/",
    round(stats::quantile(observed$travel_time_min, .95, na.rm = TRUE), 2), "/",
    round(max(observed$travel_time_min, na.rm = TRUE), 2), "minutes.\n")
cat("Outside-prefilter routes <=90 minutes:", outer_le_90,
    "; candidate unreachable:", unreachable_prefilter, ".\n")
