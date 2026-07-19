#!/usr/bin/env Rscript

# =============================================================================
# 01-3_aggregate_demand.R -- child-weighted census demand origins
# =============================================================================
#
# Purpose : Assign each restricted home point to its 2020 census tract and block
#           group by local point-in-polygon join, then build child-weighted
#           demand centroids -- the counterfactual origins for the excess-
#           commuting model. Yields 1,373 tract and 3,356 block-group origins,
#           each reconciling to all 38,069 dyads. Census boundaries are public;
#           all point joins run locally so no home coordinate leaves the host.
#
# Phase   : 1 -- Data build
# Reads   : data/analytic/01_dyads.rds; 2020 TIGER tracts and block groups via
#           tigris (public; 1,436 tracts, 3,924 block groups)
# Writes  : data/analytic/01_demand_tract.rds, 01_demand_bg.rds,
#           01_dyad_geography.rds; data/interim/01_tiger2020_geographies.rds
#           (cache); outputs/tables/01_demand_geography_summary.csv
# Gate    : every home matches exactly one tract and one block group; tract and
#           block-group demand each reconcile to 38,069 dyads
# Run     : Rscript scripts/01-3_aggregate_demand.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1, tigris_use_cache = TRUE)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

for (package in c("sf", "dplyr", "tigris")) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package required: ", package, call. = FALSE)
  }
}

script_id <- "scripts/01-3_aggregate_demand.R"
dyads <- readRDS(p03_path("data", "analytic", "01_dyads.rds"))
if (!inherits(dyads, "sf") || sf::st_crs(dyads)$epsg != P03_PROJECTED_CRS) {
  stop("01_dyads.rds must be projected sf data.", call. = FALSE)
}

tracts <- tigris::tracts(
  state = "01", year = 2020, cb = TRUE, class = "sf", progress_bar = FALSE
) |>
  dplyr::select(GEOID, NAME, COUNTYFP, TRACTCE, ALAND, AWATER) |>
  sf::st_transform(P03_PROJECTED_CRS)

block_groups <- tigris::block_groups(
  state = "01", year = 2020, cb = TRUE, class = "sf", progress_bar = FALSE
) |>
  dplyr::select(GEOID, NAME, COUNTYFP, TRACTCE, BLKGRPCE, ALAND, AWATER) |>
  sf::st_transform(P03_PROJECTED_CRS)

assign_geoid <- function(points, polygons) {
  index <- sf::st_within(points, polygons)
  if (any(lengths(index) != 1L)) {
    stop("Every retained home point must match exactly one polygon.", call. = FALSE)
  }
  as.character(polygons$GEOID[unlist(index, use.names = FALSE)])
}

tract_geoid <- assign_geoid(dyads, tracts)
bg_geoid <- assign_geoid(dyads, block_groups)
home_xy <- sf::st_coordinates(dyads)

# Child-weighted origin = the mean home coordinate of every retained dyad in a
# tract or block group, split into age x funding demand cells. This centroid is
# the counterfactual origin consumed by the excess-commuting optimization.
aggregate_origin <- function(geoid, level) {
  source <- data.frame(
    origin_id = geoid,
    age_band = as.character(dyads$age_band),
    age_band_3 = as.character(dyads$age_band_3),
    funding_group = as.character(dyads$funding_group),
    x = home_xy[, 1],
    y = home_xy[, 2],
    stringsAsFactors = FALSE
  )

  centroids <- source |>
    dplyr::group_by(origin_id) |>
    dplyr::summarise(
      origin_n = dplyr::n(),
      centroid_x = mean(x),
      centroid_y = mean(y),
      .groups = "drop"
    )

  counts <- source |>
    dplyr::group_by(origin_id, age_band, age_band_3, funding_group) |>
    dplyr::summarise(demand_n = dplyr::n(), .groups = "drop") |>
    dplyr::left_join(centroids, by = "origin_id") |>
    dplyr::mutate(
      geography = level,
      county_fips = substr(origin_id, 3, 5),
      tract_geoid = substr(origin_id, 1, 11),
      publishable_n = ifelse(demand_n >= P03_MIN_PUBLIC_CELL, demand_n, NA_integer_),
      suppressed = demand_n < P03_MIN_PUBLIC_CELL
    )

  sf::st_as_sf(
    counts,
    coords = c("centroid_x", "centroid_y"),
    crs = P03_PROJECTED_CRS,
    remove = FALSE
  )
}

demand_tract <- aggregate_origin(tract_geoid, "tract")
demand_bg <- aggregate_origin(bg_geoid, "block_group")

# Melissa source tract codes omit state/county and leading zeros. Compare the
# six-digit tract suffix only; this is a QA statistic, not an assignment rule.
source_tract_six <- sprintf("%06d", as.integer(dyads$home_tract_source))
spatial_tract_six <- substr(tract_geoid, 6, 11)
tract_source_match <- source_tract_six == spatial_tract_six

# Source block is a four-digit block code. Its first digit denotes block group.
source_block_four <- sprintf("%04d", as.integer(dyads$home_block_source))
spatial_bg_digit <- substr(bg_geoid, 12, 12)
bg_source_match <- substr(source_block_four, 1, 1) == spatial_bg_digit

stopifnot(
  nrow(tracts) == 1436L,
  nrow(block_groups) == 3924L,
  length(unique(tracts$GEOID)) == nrow(tracts),
  length(unique(block_groups$GEOID)) == nrow(block_groups),
  sum(demand_tract$demand_n) == nrow(dyads),
  sum(demand_bg$demand_n) == nrow(dyads),
  length(unique(tract_geoid)) == length(unique(demand_tract$origin_id)),
  length(unique(bg_geoid)) == length(unique(demand_bg$origin_id)),
  all(sf::st_is_valid(demand_tract)),
  all(sf::st_is_valid(demand_bg))
)

save_analytic(demand_tract, "01_demand_tract.rds", subdir = "analytic")
save_analytic(demand_bg, "01_demand_bg.rds", subdir = "analytic")
save_analytic(
  data.frame(
    dyad_id = dyads$dyad_id,
    tract_geoid = tract_geoid,
    bg_geoid = bg_geoid,
    stringsAsFactors = FALSE
  ),
  "01_dyad_geography.rds", subdir = "analytic"
)
save_analytic(
  list(tracts = tracts, block_groups = block_groups),
  "01_tiger2020_geographies.rds", subdir = "interim"
)

geography_summary <- data.frame(
  geography = c("tract", "block_group"),
  census_polygons = c(nrow(tracts), nrow(block_groups)),
  demand_origins = c(length(unique(tract_geoid)), length(unique(bg_geoid))),
  demand_strata = c(nrow(demand_tract), nrow(demand_bg)),
  demand_total = c(sum(demand_tract$demand_n), sum(demand_bg$demand_n)),
  suppressed_strata = c(sum(demand_tract$suppressed), sum(demand_bg$suppressed)),
  source_code_match_pct = c(mean(tract_source_match), mean(bg_source_match)),
  stringsAsFactors = FALSE
)
utils::write.csv(
  geography_summary,
  p03_path("outputs", "tables", "01_demand_geography_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

append_key_number("n_demand_tract_origins", length(unique(tract_geoid)), "tracts",
                  script_id, "Origins with at least one retained dyad",
                  overwrite = TRUE)
append_key_number("n_demand_bg_origins", length(unique(bg_geoid)), "block groups",
                  script_id, "Origins with at least one retained dyad",
                  overwrite = TRUE)
append_key_number("pct_source_tract_match", mean(tract_source_match) * 100, "percent",
                  script_id, "Melissa tract suffix versus local 2020 spatial join",
                  overwrite = TRUE)
append_key_number("pct_source_bg_match", mean(bg_source_match) * 100, "percent",
                  script_id, "Melissa block-group digit versus local 2020 spatial join",
                  overwrite = TRUE)

cat("P03 Step 1.3 passed:", length(unique(tract_geoid)), "tract origins and",
    length(unique(bg_geoid)), "block-group origins; each reconciles to",
    nrow(dyads), "dyads.\n")
cat("Source-code QA matches: tract", round(mean(tract_source_match) * 100, 2),
    "%; block-group", round(mean(bg_source_match) * 100, 2), "%.\n")
