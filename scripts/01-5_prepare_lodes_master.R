#!/usr/bin/env Rscript

# =============================================================================
# 01-5_prepare_lodes_master.R -- freeze LODES8 flows, build analytic master
# =============================================================================
#
# Purpose : Freeze the public LEHD LODES8 2023 workplace-commuting flows
#           (Alabama main plus FL/GA/MS/TN auxiliary, so residents working
#           across a state line are represented), reduce them to Alabama-
#           resident tract-to-tract worker flows, and assemble the tract-level
#           analytic master that joins demand strata with observed-commute,
#           candidate-OD, and LODES commuting-context summaries.
#
# Phase   : 1 -- Data build
# Reads   : LODES8 OD .csv.gz for AL/FL/GA/MS/TN (public LEHD; downloaded and
#           hash-frozen to data/interim/lodes/); data/analytic/01_demand_tract.rds,
#           01_dyads.rds, 01_dyad_geography.rds, 01_observed_commute.rds,
#           01_od_candidate.rds; 2020 TIGER tracts (AL + 4 border states) via tigris
# Writes  : data/analytic/01_lodes_flows.rds, 01_analytic_master.rds;
#           provenance/01_lodes_metadata.csv (per-file sha256, bytes, row counts);
#           outputs/tables/01_lodes_master_summary.csv
# Gate    : each LODES file verified against a pinned sha256 before use; the
#           master reconciles to 38,069 dyads
# Run     : Rscript scripts/01-5_prepare_lodes_master.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1, timeout = 300,
        tigris_use_cache = TRUE)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

required_packages <- c("sf", "dplyr", "data.table", "digest", "tigris")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/01-5_prepare_lodes_master.R"
lodes_dir <- p03_path("data", "interim", "lodes")
dir.create(lodes_dir, recursive = TRUE, showWarnings = FALSE)

lodes_sources <- data.frame(
  work_state = c("al", "fl", "ga", "ms", "tn"),
  kind = c("main", rep("aux", 4)),
  filename = c(
    "al_od_main_JT00_2023.csv.gz",
    "fl_od_aux_JT00_2023.csv.gz",
    "ga_od_aux_JT00_2023.csv.gz",
    "ms_od_aux_JT00_2023.csv.gz",
    "tn_od_aux_JT00_2023.csv.gz"
  ),
  sha256 = c(
    "e4ea4ca03f11980066133efb49aa75f16519378debdcfe3bd1357db66e3db380",
    "4c1e9bd4081d6f923cea845512f30e0ba56ba01b8d5f7db24b93928f06363c55",
    "6912fca42563fbd137c00c63554f50846301c2c0b11d455da61e438212fa94da",
    "723974e598a3e54021963a5a72c796e0a2c44c47f2a769248759b17d99877cda",
    "a3cfdd3caef5ab0cc0d3e189b61a0186a20cdb2db14295cf6d37e6cc2eb0d53f"
  ),
  stringsAsFactors = FALSE
)
lodes_sources$url <- sprintf(
  "https://lehd.ces.census.gov/data/lodes/LODES8/%s/od/%s",
  lodes_sources$work_state, lodes_sources$filename
)
lodes_sources$path <- file.path(lodes_dir, lodes_sources$filename)

# Download each public LODES file once (atomic temp-then-rename), then verify
# its sha256 on every run so the frozen inputs stay pinned and tamper-evident.
for (index in seq_len(nrow(lodes_sources))) {
  if (!file.exists(lodes_sources$path[index])) {
    temporary <- paste0(lodes_sources$path[index], ".download")
    on.exit(unlink(temporary), add = TRUE)
    utils::download.file(lodes_sources$url[index], temporary, mode = "wb",
                         quiet = TRUE)
    if (!file.rename(temporary, lodes_sources$path[index])) {
      stop("Could not freeze LODES source file.", call. = FALSE)
    }
  }
  observed_hash <- digest::digest(
    lodes_sources$path[index], algo = "sha256", file = TRUE,
    serialize = FALSE
  )
  if (!identical(observed_hash, lodes_sources$sha256[index])) {
    stop("LODES source hash mismatch: ", lodes_sources$filename[index],
         call. = FALSE)
  }
}

# Keep only Alabama-resident home blocks (h_geocode state "01") with positive
# flow, then aggregate block-level OD up to home-tract x work-tract x work-state.
read_alabama_resident_flows <- function(path, source_state) {
  raw <- data.table::fread(
    path,
    select = c("w_geocode", "h_geocode", "S000"),
    colClasses = list(character = c("w_geocode", "h_geocode")),
    showProgress = FALSE
  )
  raw_rows <- nrow(raw)
  raw <- raw[substr(h_geocode, 1, 2) == "01" & S000 > 0]
  raw[, `:=`(
    h_tract = substr(h_geocode, 1, 11),
    w_tract = substr(w_geocode, 1, 11),
    w_state = substr(w_geocode, 1, 2)
  )]
  aggregated <- raw[, .(workers = sum(S000)),
                    by = .(h_tract, w_tract, w_state)]
  list(
    flow = aggregated,
    raw_rows = raw_rows,
    al_resident_rows = nrow(raw),
    al_resident_workers = sum(raw$S000),
    source_state = source_state
  )
}

flow_parts <- lapply(seq_len(nrow(lodes_sources)), function(index) {
  read_alabama_resident_flows(
    lodes_sources$path[index], lodes_sources$work_state[index]
  )
})
flows <- data.table::rbindlist(lapply(flow_parts, `[[`, "flow"))[
  , .(workers = sum(workers)), by = .(h_tract, w_tract, w_state)
]

# Work-tract representative points for AL and the four border states.
state_fips <- c("01", "12", "13", "28", "47")
work_tracts <- do.call(rbind, lapply(state_fips, function(state) {
  tigris::tracts(
    state = state, year = 2020, cb = TRUE, class = "sf",
    progress_bar = FALSE
  ) |>
    dplyr::select(GEOID)
}))
work_tract_points <- sf::st_point_on_surface(sf::st_transform(work_tracts, 5070))
work_xy <- sf::st_coordinates(work_tract_points)
work_lookup <- data.frame(
  w_tract = as.character(work_tract_points$GEOID),
  work_x_5070 = work_xy[, 1],
  work_y_5070 = work_xy[, 2],
  stringsAsFactors = FALSE
)
flows <- merge(flows, work_lookup, by = "w_tract", all.x = TRUE, sort = FALSE)
if (anyNA(flows$work_x_5070) || anyNA(flows$work_y_5070)) {
  stop("At least one LODES work tract failed 2020 geography linkage.",
       call. = FALSE)
}

demand_tract <- readRDS(p03_path("data", "analytic", "01_demand_tract.rds"))
demand_origins <- unique(as.character(demand_tract$origin_id))
flows$home_in_demand <- flows$h_tract %in% demand_origins
flows_for_master <- flows[home_in_demand == TRUE]

# Per home tract: worker-weighted mean workplace location plus the share of
# workers commuting out of state -- LODES commuting context for each origin.
origin_lodes <- flows_for_master[, .(
  lodes_total_workers = sum(workers),
  lodes_crossborder_workers = sum(workers[w_state != "01"]),
  lodes_work_x_5070 = weighted.mean(work_x_5070, workers),
  lodes_work_y_5070 = weighted.mean(work_y_5070, workers),
  lodes_n_work_tracts = .N,
  lodes_top_work_share = max(workers) / sum(workers)
), by = .(origin_id = h_tract)]
origin_lodes[, lodes_crossborder_share :=
               lodes_crossborder_workers / lodes_total_workers]

# Assemble observed commute summaries at the exact demand-table strata.
dyads <- readRDS(p03_path("data", "analytic", "01_dyads.rds"))
dyad_geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
observed_input <- Reduce(
  function(x, y) merge(x, y, by = "dyad_id", all = FALSE, sort = FALSE),
  list(
    sf::st_drop_geometry(dyads)[, c("dyad_id", "age_band", "funding_group")],
    dyad_geography[, c("dyad_id", "tract_geoid")],
    observed[, c("dyad_id", "travel_time_min", "route_km")]
  )
)
observed_summary <- data.table::as.data.table(observed_input)[, .(
  observed_n = .N,
  observed_mean_min = mean(travel_time_min),
  observed_median_min = stats::median(travel_time_min),
  observed_p95_min = stats::quantile(travel_time_min, .95),
  observed_mean_route_km = mean(route_km)
), by = .(
  origin_id = tract_geoid,
  age_band = as.character(age_band),
  funding_group = as.character(funding_group)
)]

candidate_od <- readRDS(p03_path("data", "analytic", "01_od_candidate.rds"))
candidate_summary <- data.table::as.data.table(candidate_od)[
  origin_level == "tract" & routing_status == "ok",
  .(
    candidate_n = .N,
    candidate_min_min = min(travel_time_min),
    candidate_median_min = stats::median(travel_time_min)
  ),
  by = .(origin_id)
]

master <- demand_tract |>
  dplyr::mutate(
    age_band = as.character(age_band),
    funding_group = as.character(funding_group)
  ) |>
  dplyr::left_join(as.data.frame(observed_summary),
                   by = c("origin_id", "age_band", "funding_group")) |>
  dplyr::left_join(as.data.frame(candidate_summary), by = "origin_id") |>
  dplyr::left_join(as.data.frame(origin_lodes), by = "origin_id")

master$lodes_total_workers[is.na(master$lodes_total_workers)] <- 0
master$lodes_crossborder_workers[is.na(master$lodes_crossborder_workers)] <- 0

stopifnot(
  sum(flows$workers) > 0,
  nrow(master) == nrow(demand_tract),
  sum(master$demand_n) == nrow(dyads),
  sum(master$observed_n) == nrow(dyads),
  all(master$demand_n == master$observed_n),
  !anyNA(master$candidate_n),
  all(master$candidate_n > 0),
  length(unique(master$origin_id[master$lodes_total_workers > 0])) ==
    length(unique(flows_for_master$h_tract))
)

save_analytic(as.data.frame(flows), "01_lodes_flows.rds", subdir = "analytic")
save_analytic(master, "01_analytic_master.rds", subdir = "analytic")

lodes_metadata <- cbind(
  lodes_sources[, c("work_state", "kind", "filename", "url", "sha256")],
  data.frame(
    bytes = file.info(lodes_sources$path)$size,
    raw_rows = vapply(flow_parts, `[[`, integer(1), "raw_rows"),
    al_resident_rows = vapply(flow_parts, `[[`, integer(1), "al_resident_rows"),
    al_resident_workers = vapply(flow_parts, `[[`, numeric(1),
                                 "al_resident_workers")
  )
)
utils::write.csv(
  lodes_metadata, p03_path("provenance", "01_lodes_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

lodes_summary <- data.frame(
  lodes_year = P03_LODES_YEAR,
  demand_origins = length(demand_origins),
  demand_origins_with_lodes = length(unique(flows_for_master$h_tract)),
  tract_to_tract_flows = nrow(flows_for_master),
  total_workers = sum(flows_for_master$workers),
  crossborder_workers = sum(flows_for_master$workers[flows_for_master$w_state != "01"]),
  crossborder_pct = 100 * sum(flows_for_master$workers[flows_for_master$w_state != "01"]) /
    sum(flows_for_master$workers),
  master_rows = nrow(master),
  master_demand = sum(master$demand_n),
  stringsAsFactors = FALSE
)
utils::write.csv(
  lodes_summary, p03_path("outputs", "tables", "01_lodes_master_summary.csv"),
  row.names = FALSE, quote = TRUE
)

append_key_number("lodes_year", P03_LODES_YEAR, "year", script_id,
                  "LODES8 JT00", overwrite = TRUE)
append_key_number("n_lodes_demand_origins", length(unique(flows_for_master$h_tract)),
                  "tracts", script_id, "Demand origins with at least one flow",
                  overwrite = TRUE)
append_key_number("n_lodes_workers", sum(flows_for_master$workers), "workers",
                  script_id, "LODES workers in P03 demand-origin tracts",
                  overwrite = TRUE)
append_key_number("pct_lodes_crossborder_workers", lodes_summary$crossborder_pct,
                  "percent", script_id,
                  "AL residents working in FL/GA/MS/TN aux files",
                  overwrite = TRUE)

cat("P03 Step 1.5 passed:", length(unique(flows_for_master$h_tract)), "/",
    length(demand_origins), "demand tracts have LODES flows; master has",
    nrow(master), "rows and", sum(master$demand_n), "dyads.\n")
cat("LODES workers:", sum(flows_for_master$workers), "; border-state share:",
    round(lodes_summary$crossborder_pct, 2), "%.\n")

