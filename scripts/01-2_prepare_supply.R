#!/usr/bin/env Rscript

# =============================================================================
# 01-2_prepare_supply.R -- build subsidy-participating provider supply
# =============================================================================
#
# Purpose : Build the subsidy-participating provider supply with licensed day
#           capacity, age-eligibility flags, and primary/lower/reconciled
#           effective-capacity variants. Join P01 curated provider coordinates
#           to the licensing registry, count observed subsidy dyads per
#           facility, and keep the 1,237 participating facilities (995 centers,
#           126 family homes, 116 group homes; 81,055 licensed day slots).
#
# Phase   : 1 -- Data build
# Reads   : data/analytic/01_dyads.rds; PATH_PROGRAMS_ALL (registry 2,167 x 79,
#           restricted); PATH_P01_SUPPLY (curated provider-coordinate crosscheck)
# Writes  : data/analytic/01_supply.rds;
#           data/analytic/01_supply_all_licensed.rds;
#           outputs/tables/01_supply_summary.csv
# Gate    : 1,237 subsidy providers and 81,055 licensed day slots; every
#           observed facility_id is present in the supply table
# Run     : Rscript scripts/01-2_prepare_supply.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))

for (package in c("sf", "dplyr")) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package required: ", package, call. = FALSE)
  }
}

script_id <- "scripts/01-2_prepare_supply.R"
dyads <- readRDS(p03_path("data", "analytic", "01_dyads.rds"))
registry_object <- read_src(PATH_PROGRAMS_ALL)
registry <- if (is.list(registry_object) && "data" %in% names(registry_object)) {
  registry_object$data
} else registry_object
p01_supply <- readRDS(PATH_P01_SUPPLY)

registry_columns <- c(
  "provider_id", "facility_id", "region", "county", "facility_type",
  "operation_type", "day_capacity", "night_capacity", "total_capacity",
  "day_age_range", "day_age_min", "day_age_max",
  "day_age_infants_toddlers", "day_age_preschool", "day_age_school_aged",
  "facility_tier", "facility_tier_original", "is_high_quality", "snapshot_date"
)
if (!all(registry_columns %in% names(registry))) {
  stop("Provider registry is missing supply fields.", call. = FALSE)
}
if (anyDuplicated(registry$facility_id)) {
  stop("facility_id is not unique in provider registry.", call. = FALSE)
}
if (anyDuplicated(p01_supply$facility_id)) {
  stop("facility_id is not unique in P01 curated supply.", call. = FALSE)
}

registry$facility_id <- as.character(registry$facility_id)
p01_supply$facility_id <- as.character(p01_supply$facility_id)

registry_safe <- registry[, registry_columns]
names(registry_safe)[names(registry_safe) == "day_capacity"] <- "capacity_licensed_day"
names(registry_safe)[names(registry_safe) == "night_capacity"] <- "capacity_licensed_night"
names(registry_safe)[names(registry_safe) == "total_capacity"] <- "capacity_licensed_total"

coordinate_layer <- p01_supply[, "facility_id", drop = FALSE]
all_supply <- dplyr::left_join(coordinate_layer, registry_safe, by = "facility_id")

observed <- as.data.frame(table(
  facility_id = as.character(dyads$facility_id)
), stringsAsFactors = FALSE)
names(observed)[2] <- "capacity_observed_subsidy"
observed$facility_id <- as.character(observed$facility_id)
observed$capacity_observed_subsidy <- as.integer(observed$capacity_observed_subsidy)

all_supply <- dplyr::left_join(all_supply, observed, by = "facility_id")
all_supply$capacity_observed_subsidy[is.na(all_supply$capacity_observed_subsidy)] <- 0L
all_supply$subsidy_participating <- all_supply$capacity_observed_subsidy > 0L
# Three capacity concepts per facility: primary = licensed day slots (the
# paper's supply measure); lower = observed subsidy dyads only; reconciled =
# the larger of the two, so a facility is never credited less than it serves.
all_supply$capacity_effective_primary <- all_supply$capacity_licensed_day
all_supply$capacity_effective_lower <- all_supply$capacity_observed_subsidy
all_supply$capacity_effective_reconciled <- pmax(
  all_supply$capacity_licensed_day,
  all_supply$capacity_observed_subsidy,
  na.rm = TRUE
)
all_supply$eligible_infant_toddler <- all_supply$day_age_infants_toddlers %in% TRUE
all_supply$eligible_preschool <- all_supply$day_age_preschool %in% TRUE
all_supply$eligible_school_age <- all_supply$day_age_school_aged %in% TRUE

# P01 coordinates are the cross-project canonical provider points.
all_supply <- sf::st_transform(all_supply, P03_PROJECTED_CRS)
primary_supply <- all_supply[all_supply$subsidy_participating, , drop = FALSE]

overlicensed <- primary_supply$capacity_observed_subsidy >
  primary_supply$capacity_licensed_day

stopifnot(
  nrow(registry) == 2167L,
  nrow(all_supply) == 2164L,
  nrow(primary_supply) == 1237L,
  sum(primary_supply$capacity_observed_subsidy) == nrow(dyads),
  sum(primary_supply$capacity_effective_primary) == 81055,
  all(primary_supply$capacity_effective_primary > 0),
  all(!is.na(primary_supply$facility_id)),
  all(sf::st_is_valid(primary_supply)),
  sf::st_crs(primary_supply)$epsg == P03_PROJECTED_CRS,
  all(unique(as.character(dyads$facility_id)) %in% primary_supply$facility_id)
)

save_analytic(primary_supply, "01_supply.rds", subdir = "analytic")
save_analytic(all_supply, "01_supply_all_licensed.rds", subdir = "analytic")

primary_plain <- sf::st_drop_geometry(primary_supply)
type_summary <- primary_plain |>
  dplyr::group_by(facility_type) |>
  dplyr::summarise(
    n_providers = dplyr::n(),
    licensed_day_capacity = sum(capacity_effective_primary),
    observed_subsidy_dyads = sum(capacity_observed_subsidy),
    n_observed_over_licensed = sum(capacity_observed_subsidy > capacity_licensed_day),
    .groups = "drop"
  )
overall_summary <- data.frame(
  facility_type = "All subsidy-participating",
  n_providers = nrow(primary_supply),
  licensed_day_capacity = sum(primary_supply$capacity_effective_primary),
  observed_subsidy_dyads = sum(primary_supply$capacity_observed_subsidy),
  n_observed_over_licensed = sum(overlicensed)
)
supply_summary <- rbind(overall_summary, as.data.frame(type_summary))
supply_summary$suppressed <- supply_summary$n_providers < P03_MIN_PUBLIC_CELL
for (column in c("licensed_day_capacity", "observed_subsidy_dyads",
                 "n_observed_over_licensed")) {
  supply_summary[[column]][supply_summary$suppressed] <- NA
}

utils::write.csv(
  supply_summary, p03_path("outputs", "tables", "01_supply_summary.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

append_key_number("n_licensed_providers_routable", nrow(all_supply), "providers",
                  script_id, "P01 curated-coordinate registry universe",
                  overwrite = TRUE)
append_key_number("n_subsidy_providers", nrow(primary_supply), "providers",
                  script_id, "At least one observed subsidy dyad",
                  overwrite = TRUE)
append_key_number("capacity_effective_primary", sum(primary_supply$capacity_effective_primary),
                  "licensed day slots", script_id,
                  "Subsidy-participating facilities only", overwrite = TRUE)
append_key_number("n_providers_observed_over_licensed", sum(overlicensed), "providers",
                  script_id, "Snapshot/linkage mismatch diagnostic",
                  overwrite = TRUE)

cat("P03 Step 1.2 passed:", nrow(primary_supply),
    "subsidy-participating providers with",
    sum(primary_supply$capacity_effective_primary), "licensed day slots.\n")
cat("All licensed routable providers:", nrow(all_supply),
    "; observed-over-licensed providers:", sum(overlicensed), ".\n")
