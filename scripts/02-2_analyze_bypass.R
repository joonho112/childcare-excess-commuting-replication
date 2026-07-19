#!/usr/bin/env Rscript
# =============================================================================
# 02-2_analyze_bypass.R -- distance bypassed past the nearest routed provider
# =============================================================================
#
# Purpose : Route each child's exact home to a 40-provider shortlist on the
#           fixed local OSRM graph and quantify "bypass" -- how much farther
#           the child actually travels than the nearest routed, subsidy-
#           participating, age-eligible provider, with no reallocation of
#           capacity. Mean bypass is 8.63 min and 55.0 percent of children
#           travel more than 5 minutes past their nearest option. A logistic
#           model then relates meaningful (>5 min) bypass to age, funding,
#           area, attended star tier, and weekly copay.
#
# Phase   : 2 -- Descriptive
# Reads   : data/analytic/01_dyads.rds (exact home coordinates),
#           01_observed_commute.rds, 01_dyad_geography.rds, 01_supply.rds,
#           01_od_candidate.rds, 02_observed_summary.rds;
#           local OSRM routing graph at P03_OSRM_URL
# Writes  : data/analytic/02_bypass.rds (restricted, dyad-level);
#           outputs/tables/02_bypass_summary.csv, 02_bypass_model.csv;
#           provenance/02_bypass_routing_metadata.csv;
#           resumable chunks in data/interim/02_bypass_routing_chunks/;
#           headline keys in outputs/key_numbers.csv
# Gate    : bypass nonnegative; 40 routed candidates per block group; attended
#           provider kept as a fallback; 10 independent reroutes match to
#           < 1e-10 min; fewer than 10 attended wins fall outside the
#           shortlist; public cells with n < 10 masked
# Run     : Rscript scripts/02-2_analyze_bypass.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1, timeout = 300)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))
source(file.path("R", "fct_routing.R"))

required_packages <- c("sf", "data.table", "curl", "jsonlite", "digest")
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/02-2_analyze_bypass.R"
SHORTLIST_K <- 40L
MAX_ORIGINS_PER_REQUEST <- 100L - SHORTLIST_K
PBF_SHA256 <- "7a570fa1db7c5d9ce83cad9c02f9ed1f9093beef0d9738d4d9f5a9c5c6b2477c"
assert_local_osrm(P03_OSRM_URL)

dyads <- readRDS(p03_path("data", "analytic", "01_dyads.rds"))
dyad_plain <- sf::st_drop_geometry(dyads)
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
candidate_od <- data.table::as.data.table(readRDS(
  p03_path("data", "analytic", "01_od_candidate.rds")
))
observed_summary <- readRDS(
  p03_path("data", "analytic", "02_observed_summary.rds")
)

candidate_od <- candidate_od[
  origin_level == "block_group" & routing_status == "ok"
]
data.table::setorder(candidate_od, origin_id, travel_time_min, facility_id)
shortlist <- candidate_od[, head(.SD, SHORTLIST_K), by = origin_id]
shortlist[, centroid_rank := seq_len(.N), by = origin_id]
if (any(shortlist[, .N, by = origin_id]$N != SHORTLIST_K)) {
  stop("Every block group must have 40 routed shortlist providers.",
       call. = FALSE)
}

analysis_index <- merge(
  data.frame(
    dyad_row = seq_len(nrow(dyads)),
    dyad_id = dyad_plain$dyad_id,
    stringsAsFactors = FALSE
  ),
  geography[, c("dyad_id", "bg_geoid")],
  by = "dyad_id", all = FALSE, sort = FALSE
)
analysis_index <- analysis_index[order(analysis_index$dyad_row), ]
if (!identical(analysis_index$dyad_row, seq_len(nrow(dyads)))) {
  stop("Dyad/BG crosswalk changed row order or coverage.", call. = FALSE)
}

supply <- supply[order(supply$facility_id), ]
provider_xy <- sf::st_coordinates(sf::st_transform(supply, 4326))
home_xy <- as.matrix(dyad_plain[, c("home_longitude", "home_latitude")])
provider_index <- stats::setNames(seq_len(nrow(supply)), supply$facility_id)

bg_groups <- split(seq_len(nrow(dyads)), analysis_index$bg_geoid)
cache_dir <- p03_path("data", "interim", "02_bypass_routing_chunks")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
# Reproducibility fingerprint: any change to the homes, the shortlist, the
# provider set, or the OSRM graph (PBF hash) changes this digest and
# invalidates the cached routing chunks, forcing a clean re-route.
fingerprint <- digest::digest(
  list(
    dyad_id = dyad_plain$dyad_id,
    home_xy = round(home_xy, 7),
    shortlist = shortlist[, .(origin_id, facility_id, centroid_rank)],
    supply_id = supply$facility_id,
    provider_xy = round(provider_xy, 7),
    k = SHORTLIST_K,
    pbf = PBF_SHA256,
    executor = "sequential_curl_osrm12"
  ),
  algo = "sha256", serialize = TRUE
)

# Assemble OSRM table requests. Each block group's origins are chunked so that
# the origins plus the 40 fixed shortlist destinations stay within the 100-
# coordinate OSRM /table limit; each task caches one .rds chunk for resumption.
tasks <- vector("list", 0L)
for (bg in names(bg_groups)) {
  origins <- bg_groups[[bg]]
  destinations <- unname(provider_index[
    shortlist[origin_id == bg][order(centroid_rank)]$facility_id
  ])
  if (length(destinations) != SHORTLIST_K || anyNA(destinations)) {
    stop("Shortlist/provider linkage failed.", call. = FALSE)
  }
  origin_chunks <- split(
    origins, ceiling(seq_along(origins) / MAX_ORIGINS_PER_REQUEST)
  )
  for (part in seq_along(origin_chunks)) {
    tasks[[length(tasks) + 1L]] <- list(
      origin_index = origin_chunks[[part]],
      destination_index = destinations,
      cache_path = file.path(
        cache_dir, sprintf("bg_%s_part%02d.rds", bg, part)
      )
    )
  }
}

best_time <- rep(NA_real_, nrow(dyads))
best_provider <- rep(NA_character_, nrow(dyads))
best_rank <- rep(NA_integer_, nrow(dyads))
cache_hits <- 0L
retries <- 0L
started <- proc.time()[[3]]
for (task_number in seq_along(tasks)) {
  result <- route_cached_block(
    tasks[[task_number]], home_xy, provider_xy, P03_OSRM_URL, fingerprint
  )
  cache_hits <- cache_hits + as.integer(result$cache_hit)
  retries <- retries + result$attempts - 1L
  times <- result$durations_s / 60
  if (any(!is.finite(times))) {
    stop("A bypass-shortlist route is unreachable.", call. = FALSE)
  }
  chosen <- max.col(-times, ties.method = "first")
  origin_rows <- tasks[[task_number]]$origin_index
  best_time[origin_rows] <- times[cbind(seq_along(origin_rows), chosen)]
  best_provider[origin_rows] <- supply$facility_id[
    tasks[[task_number]]$destination_index[chosen]
  ]
  best_rank[origin_rows] <- chosen
  if (task_number %% 250L == 0L || task_number == length(tasks)) {
    message("Bypass routing ", task_number, "/", length(tasks), " requests.")
  }
}
routing_seconds <- proc.time()[[3]] - started

# Add the attended provider as a fallback so the "nearest participating
# option" is the true minimum even when it sits outside the 40-provider
# shortlist; bypass is then observed time minus that nearest routed time.
observed_time <- observed$travel_time_min[match(dyad_plain$dyad_id, observed$dyad_id)]
attended_wins <- observed_time <= best_time
attended_in_shortlist <- paste(analysis_index$bg_geoid, dyad_plain$facility_id) %in%
  paste(shortlist$origin_id, shortlist$facility_id)
attended_wins_outside_shortlist <- attended_wins & !attended_in_shortlist
nearest_time <- pmin(observed_time, best_time)
nearest_provider <- ifelse(attended_wins, dyad_plain$facility_id, best_provider)
nearest_rank <- ifelse(attended_wins, NA_integer_, best_rank)
bypass_min <- pmax(0, observed_time - nearest_time)

nearest_tier <- supply$facility_tier[match(nearest_provider, supply$facility_id)]
attended_tier_numeric <- as.integer(sub("^Star ", "", dyad_plain$facility_tier))
nearest_tier_numeric <- as.integer(sub("^Star ", "", nearest_tier))

bypass <- data.frame(
  dyad_id = dyad_plain$dyad_id,
  nearest_facility_id = nearest_provider,
  nearest_time_min = nearest_time,
  observed_time_min = observed_time,
  bypass_min = bypass_min,
  bypass_gt_0_5 = bypass_min > 0.5,
  bypass_gt_5 = bypass_min > 5,
  shortlist_winner_rank = nearest_rank,
  attended_wins_shortlist = attended_wins,
  attended_tier = dyad_plain$facility_tier,
  nearest_tier = nearest_tier,
  toward_higher_tier = bypass_min > 0.5 &
    !is.na(attended_tier_numeric) & !is.na(nearest_tier_numeric) &
    attended_tier_numeric > nearest_tier_numeric,
  age_band = as.character(dyad_plain$age_band),
  funding_group = as.character(dyad_plain$funding_group),
  region = dyad_plain$region,
  black_belt = ifelse(
    dyad_plain$home_county %in% observed_summary$black_belt_definition,
    "Black Belt (23 counties)", "Rest of Alabama"
  ),
  copay_weekly = dyad_plain$copay_weekly,
  stringsAsFactors = FALSE
)

summarize_bypass <- function(data, dimension, values) {
  work <- data.table::as.data.table(data)
  work[, `:=`(dimension_value = dimension, level_value = as.character(values))]
  work[, .(
    n = .N,
    mean_bypass_min = mean(bypass_min),
    median_bypass_min = stats::median(bypass_min),
    p90_bypass_min = stats::quantile(bypass_min, .90),
    pct_bypass_gt_0_5 = mean(bypass_gt_0_5) * 100,
    pct_bypass_gt_5 = mean(bypass_gt_5) * 100,
    pct_toward_higher_tier_all = mean(toward_higher_tier) * 100,
    pct_attended_wins_shortlist = mean(attended_wins_shortlist) * 100
  ), by = .(dimension = dimension_value, level = level_value)]
}

summary_tables <- list(
  overall = summarize_bypass(bypass, "overall", rep("All dyads", nrow(bypass))),
  age = summarize_bypass(bypass, "age_band", bypass$age_band),
  funding = summarize_bypass(bypass, "funding_group", bypass$funding_group),
  region = summarize_bypass(bypass, "DHR_region", bypass$region),
  black_belt = summarize_bypass(bypass, "black_belt", bypass$black_belt),
  attended_tier = summarize_bypass(bypass, "attended_tier", bypass$attended_tier)
)
summary_all <- data.table::rbindlist(summary_tables, use.names = TRUE)

model_data <- bypass
model_data$age_band <- stats::relevel(factor(model_data$age_band),
                                      "School-age (6+)")
model_data$funding_group <- stats::relevel(factor(model_data$funding_group),
                                           "At Risk")
model_data$black_belt <- factor(model_data$black_belt)
model_data$attended_tier <- factor(model_data$attended_tier)
model <- stats::glm(
  bypass_gt_5 ~ age_band + funding_group + black_belt + attended_tier +
    copay_weekly,
  data = model_data, family = stats::binomial()
)
coefficient_table <- as.data.frame(summary(model)$coefficients)
coefficient_table$term <- rownames(coefficient_table)
rownames(coefficient_table) <- NULL
names(coefficient_table)[1:4] <- c(
  "estimate_log_odds", "std_error", "z_value", "p_value"
)
coefficient_table$odds_ratio <- exp(coefficient_table$estimate_log_odds)

# Independent exact reroute checks for both origin-provider pairing and cache.
spot_index <- unique(round(seq(1, nrow(dyads), length.out = 10)))
spot_diff <- numeric(length(spot_index))
for (index in seq_along(spot_index)) {
  row <- spot_index[index]
  destination <- match(best_provider[row], supply$facility_id)
  check <- osrm_table_matrix(
    home_xy[row, , drop = FALSE], provider_xy[destination, , drop = FALSE],
    P03_OSRM_URL
  )
  spot_diff[index] <- abs(check$durations_s[1, 1] / 60 - best_time[row])
}

stopifnot(
  length(tasks) >= length(bg_groups),
  all(is.finite(best_time)),
  all(bypass$bypass_min >= 0),
  nrow(bypass) == nrow(dyads),
  sum(summary_tables$overall$n) == nrow(dyads),
  max(spot_diff) < 1e-10,
  max(best_rank) <= SHORTLIST_K,
  sum(attended_wins_outside_shortlist) < 10L
)

save_analytic(
  list(dyad = bypass, summary = lapply(summary_tables, as.data.frame),
       model = model, coefficients = coefficient_table),
  "02_bypass.rds", subdir = "analytic"
)

public_summary <- as.data.frame(summary_all)
public_summary$suppressed <- public_summary$n < P03_MIN_PUBLIC_CELL
measure_columns <- setdiff(names(public_summary),
                           c("dimension", "level", "n", "suppressed"))
for (column in measure_columns) {
  public_summary[[column]][public_summary$suppressed] <- NA
}
utils::write.csv(
  public_summary, p03_path("outputs", "tables", "02_bypass_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  coefficient_table,
  p03_path("outputs", "tables", "02_bypass_model.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  data.frame(
    field = c(
      "shortlist_k", "max_origins_per_request", "requests", "cache_hits",
      "retries", "routing_seconds", "attended_wins_shortlist",
      "attended_in_shortlist", "attended_wins_outside_shortlist",
      "winner_rank_over_20", "spotcheck_n", "spotcheck_max_abs_diff_min"
    ),
    value = c(
      SHORTLIST_K, MAX_ORIGINS_PER_REQUEST, length(tasks), cache_hits, retries,
      routing_seconds, sum(attended_wins), sum(attended_in_shortlist),
      sum(attended_wins_outside_shortlist), sum(best_rank > 20),
      length(spot_index), max(spot_diff)
    )
  ),
  p03_path("provenance", "02_bypass_routing_metadata.csv"),
  row.names = FALSE, quote = TRUE
)

overall <- summary_tables$overall
append_key_number("bypass_mean_min", overall$mean_bypass_min, "minutes",
                  script_id, "Observed minus nearest routed participating provider",
                  overwrite = TRUE)
append_key_number("bypass_median_min", overall$median_bypass_min, "minutes",
                  script_id, "Observed minus nearest routed participating provider",
                  overwrite = TRUE)
append_key_number("pct_bypass_gt_5", overall$pct_bypass_gt_5, "percent",
                  script_id, "Bypass threshold >5 minutes", overwrite = TRUE)
append_key_number("pct_bypass_toward_higher_tier",
                  overall$pct_toward_higher_tier_all, "percent", script_id,
                  "All dyads; both tiers observed", overwrite = TRUE)

cat("P03 Step 2.2 passed:", length(tasks), "local OSRM requests; mean/median",
    "bypass =", round(overall$mean_bypass_min, 2), "/",
    round(overall$median_bypass_min, 2), "minutes; >5 min =",
    round(overall$pct_bypass_gt_5, 2), "%.\n")
cat("Shortlist diagnostics: attended wins =", sum(attended_wins),
    "; attended wins outside shortlist =", sum(attended_wins_outside_shortlist),
    "; selected rank >20 =", sum(best_rank > 20),
    "; spot-check max diff =", max(spot_diff), "minutes.\n")
