#!/usr/bin/env Rscript

# =============================================================================
# 01-1_prepare_dyads.R -- build the restricted analytic dyad universe
# =============================================================================
#
# Purpose : Build the analytic child-provider dyad universe. From 41,101
#           canonical linked dyads, retain the 38,069 (92.6%) with complete,
#           finite home AND provider coordinates inside the official 2020
#           Alabama state boundary, derive age band and funding group, and
#           project to EPSG:26930. Direct identifiers are dropped; this is the
#           restricted spine that every later step reads.
#
# Phase   : 1 -- Data build
# Reads   : PATH_LINKED_DYADS ($data; 41,101 x 52, restricted; not shipped)
# Writes  : data/analytic/01_dyads.rds;
#           outputs/tables/01_dyad_exclusion_flow.csv;
#           outputs/tables/01_dyad_age_funding_summary.csv
# Gate    : exactly 38,069 retained dyads; assert_no_direct_identifiers() --
#           no name, SSN, or raw street address survives into the frame
# Run     : Rscript scripts/01-1_prepare_dyads.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

for (package in c("sf", "tigris", "dplyr")) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package required: ", package, call. = FALSE)
  }
}

script_id <- "scripts/01-1_prepare_dyads.R"
linked <- read_src(PATH_LINKED_DYADS)
raw <- if (is.list(linked) && "data" %in% names(linked)) linked$data else linked

required <- c(
  "hh_latitude", "hh_longitude", "latitude", "longitude", "child_age",
  "funding_type", "provider_id", "facility_id", "facility_type",
  "facility_tier", "copay_weekly", "county", "county.program", "region",
  "hh_census_tract", "hh_census_block", "census_tract", "day_capacity",
  "day_age_range"
)
if (!all(required %in% names(raw))) {
  stop("Canonical dyad source is missing required fields.", call. = FALSE)
}

n_source <- nrow(raw)
# Two coordinate pairs must both be valid: the child home and the attended
# provider. Screen completeness, then finiteness, then a fast Alabama bounding
# box, before the authoritative in-state polygon test below.
coordinate_columns <- c("hh_latitude", "hh_longitude", "latitude", "longitude")
complete_coordinates <- stats::complete.cases(raw[, coordinate_columns])
finite_coordinates <- complete_coordinates & Reduce(
  `&`, lapply(raw[coordinate_columns], is.finite)
)
in_alabama_bbox <- finite_coordinates &
  raw$hh_longitude >= -88.6 & raw$hh_longitude <= -84.8 &
  raw$hh_latitude >= 30.1 & raw$hh_latitude <= 35.1 &
  raw$longitude >= -88.6 & raw$longitude <= -84.8 &
  raw$latitude >= 30.1 & raw$latitude <= 35.1

# The bounding box is only a fast plausibility screen. Enforce actual 2020
# Alabama state membership locally against public Census cartographic geometry.
options(tigris_use_cache = TRUE)
alabama <- tigris::states(
  cb = TRUE, year = 2020, class = "sf", progress_bar = FALSE
) |>
  dplyr::filter(STUSPS == "AL") |>
  sf::st_transform(4326)
candidate_index <- which(in_alabama_bbox)
candidate_home <- sf::st_as_sf(
  raw[candidate_index, , drop = FALSE],
  coords = c("hh_longitude", "hh_latitude"), crs = 4326, remove = FALSE
)
candidate_provider <- sf::st_as_sf(
  raw[candidate_index, , drop = FALSE],
  coords = c("longitude", "latitude"), crs = 4326, remove = FALSE
)
in_official_alabama <- rep(FALSE, nrow(raw))
in_official_alabama[candidate_index] <-
  lengths(sf::st_within(candidate_home, alabama)) > 0L &
  lengths(sf::st_within(candidate_provider, alabama)) > 0L

# Record the exclusion cascade as a monotone flow: each stage can only drop
# rows the previous stage kept, so the retained 38,069 is fully auditable.
flow <- data.frame(
  stage = c(
    "Canonical linked dyads",
    "Complete home and provider coordinates",
    "Finite coordinates",
    "Home and provider within conservative Alabama bounds",
    "Home and provider inside official 2020 Alabama boundary",
    "Final analytic universe"
  ),
  n_remaining = c(
    n_source, sum(complete_coordinates), sum(finite_coordinates),
    sum(in_alabama_bbox), sum(in_official_alabama), sum(in_official_alabama)
  ),
  n_excluded_at_stage = c(
    0L,
    n_source - sum(complete_coordinates),
    sum(complete_coordinates) - sum(finite_coordinates),
    sum(finite_coordinates) - sum(in_alabama_bbox),
    sum(in_alabama_bbox) - sum(in_official_alabama),
    0L
  ),
  stringsAsFactors = FALSE
)

kept <- raw[in_official_alabama, , drop = FALSE]
dyads <- data.frame(
  dyad_id = seq_len(nrow(kept)),
  provider_id = as.character(kept$provider_id),
  facility_id = as.character(kept$facility_id),
  child_age = as.numeric(kept$child_age),
  age_band = derive_age_band(kept$child_age),
  age_band_3 = derive_age_band_3(kept$child_age),
  funding_type = as.character(kept$funding_type),
  funding_group = derive_funding_group(kept$funding_type),
  copay_weekly = as.numeric(kept$copay_weekly),
  home_county = as.character(kept$county),
  provider_county = as.character(kept$county.program),
  region = as.character(kept$region),
  home_tract_source = as.character(kept$hh_census_tract),
  home_block_source = as.character(kept$hh_census_block),
  provider_tract_source = as.character(kept$census_tract),
  facility_type = as.character(kept$facility_type),
  facility_tier = as.character(kept$facility_tier),
  day_capacity_linked = as.numeric(kept$day_capacity),
  day_age_range_linked = as.character(kept$day_age_range),
  home_longitude = as.numeric(kept$hh_longitude),
  home_latitude = as.numeric(kept$hh_latitude),
  provider_longitude = as.numeric(kept$longitude),
  provider_latitude = as.numeric(kept$latitude),
  stringsAsFactors = FALSE
)

provider_points <- sf::st_as_sf(
  dyads, coords = c("provider_longitude", "provider_latitude"),
  crs = 4326, remove = FALSE
)
provider_xy <- sf::st_coordinates(sf::st_transform(provider_points, P03_PROJECTED_CRS))
dyads$provider_x_26930 <- provider_xy[, 1]
dyads$provider_y_26930 <- provider_xy[, 2]

dyads <- sf::st_as_sf(
  dyads, coords = c("home_longitude", "home_latitude"),
  crs = 4326, remove = FALSE
)
dyads <- sf::st_transform(dyads, P03_PROJECTED_CRS)

assert_no_direct_identifiers(dyads)
stopifnot(
  n_source == 41101L,
  nrow(dyads) == 38069L,
  sum(flow$n_excluded_at_stage) == n_source - nrow(dyads),
  !anyNA(dyads$age_band),
  sum(table(dyads$age_band)) == nrow(dyads),
  sum(table(dyads$funding_group)) == nrow(dyads),
  sf::st_crs(dyads)$epsg == P03_PROJECTED_CRS,
  all(sf::st_is_valid(dyads))
)

age_summary <- as.data.frame(table(age_band = dyads$age_band))
names(age_summary)[2] <- "n"
age_summary$pct <- age_summary$n / nrow(dyads)
funding_summary <- as.data.frame(table(funding_group = dyads$funding_group))
names(funding_summary)[2] <- "n"
funding_summary$pct <- funding_summary$n / nrow(dyads)
summary_table <- rbind(
  data.frame(dimension = "age_band", level = age_summary$age_band,
             n = age_summary$n, pct = age_summary$pct),
  data.frame(dimension = "funding_group", level = funding_summary$funding_group,
             n = funding_summary$n, pct = funding_summary$pct)
)
summary_table$suppressed <- summary_table$n < P03_MIN_PUBLIC_CELL

save_analytic(dyads, "01_dyads.rds", subdir = "analytic")
utils::write.csv(
  flow, p03_path("outputs", "tables", "01_dyad_exclusion_flow.csv"),
  row.names = FALSE, na = "", quote = TRUE
)
utils::write.csv(
  summary_table,
  p03_path("outputs", "tables", "01_dyad_age_funding_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

append_key_number("n_dyads_source", n_source, "dyads", script_id,
                  "Canonical linked client-provider dyads", overwrite = TRUE)
append_key_number("n_dyads", nrow(dyads), "dyads", script_id,
                  "Complete valid home/provider coordinates", overwrite = TRUE)
append_key_number("n_dyads_excluded", n_source - nrow(dyads), "dyads", script_id,
                  "Excluded for missing/invalid coordinates or outside the 2020 Alabama boundary",
                  overwrite = TRUE)

for (i in seq_len(nrow(age_summary))) {
  key <- paste0("n_age_", gsub("[^a-z0-9]+", "_", tolower(age_summary$age_band[i])))
  append_key_number(key, age_summary$n[i], "dyads", script_id,
                    as.character(age_summary$age_band[i]), overwrite = TRUE)
}
for (i in seq_len(nrow(funding_summary))) {
  key <- paste0("n_funding_", gsub("[^a-z0-9]+", "_", tolower(funding_summary$funding_group[i])))
  append_key_number(key, funding_summary$n[i], "dyads", script_id,
                    as.character(funding_summary$funding_group[i]), overwrite = TRUE)
}

cat("P03 Step 1.1 passed: restricted dyad universe has", nrow(dyads),
    "rows in EPSG:", sf::st_crs(dyads)$epsg, ".\n")
cat("Excluded for missing coordinates:", n_source - sum(complete_coordinates),
    "; official-state-boundary exclusions:",
    sum(in_alabama_bbox) - sum(in_official_alabama), ".\n")
