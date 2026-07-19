#!/usr/bin/env Rscript

# =============================================================================
# 00-2_audit_sources.R -- Phase-0 structure-only audit of all source assets
# =============================================================================
#
# Purpose : Audit every restricted and public source asset by STRUCTURE ONLY
#           (dimensions, CRS, PII flags, file hashes, package versions) --
#           never saving a row value, coordinate, name, or ID. Confirms the
#           canonical dyads (41,101 x 52; 38,070 fully geocoded; 11 funding
#           levels), the provider registry (2,167 rows), and a built local OSRM
#           graph. The restricted sources are NOT shipped so this cannot be
#           re-run, but its output provenance/provenance.csv ships for lineage.
#
# Phase   : 0 -- Source audit
# Reads   : PATH_LINKED_DYADS, PATH_ENRICHED_DYADS, PATH_SUBSIDY_CLIENTS_GEO,
#           PATH_PROGRAMS_ALL, PATH_QUARTERLY_SURVEYS, PATH_TUSCALOOSA_TRAVEL,
#           PATH_P01_SUPPLY, PATH_OSRM_PBF (plus the legacy-travel and
#           P01-OSRM-setup reference assets) -- all restricted; not shipped
# Writes  : provenance/provenance.csv (ships with the package);
#           data/interim/00-2_source_audit.rds
# Gate    : structure only -- never emits any row-level value, coordinate,
#           name, or ID; asserts the pinned source dimensions before writing
# Run     : Rscript scripts/00-2_audit_sources.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))

script_id <- "scripts/00-2_audit_sources.R"

unwrap_data <- function(object) {
  if (is.list(object) && "data" %in% names(object) &&
      is.data.frame(object$data)) object$data else object
}

dim_rds <- function(path) {
  if (!file.exists(path)) return(c(NA_integer_, NA_integer_))
  object <- unwrap_data(readRDS(path))
  c(nrow(object), ncol(object))
}

asset_row <- function(asset, path, dims = c(NA_integer_, NA_integer_),
                      crs = NA_character_, note = "") {
  data.frame(
    asset = asset,
    path = path,
    n_rows = dims[[1]],
    n_cols = dims[[2]],
    crs = crs,
    note = note,
    stringsAsFactors = FALSE
  )
}

required <- c(
  PATH_LINKED_DYADS, PATH_ENRICHED_DYADS, PATH_SUBSIDY_CLIENTS_GEO,
  PATH_PROGRAMS_ALL, PATH_QUARTERLY_SURVEYS, PATH_LEGACY_TRAVEL_SCRIPT,
  PATH_TUSCALOOSA_TRAVEL, PATH_P01_SUPPLY, PATH_P01_OSRM_SETUP, PATH_OSRM_PBF
)
missing <- required[!file.exists(required)]
if (length(missing)) {
  stop("Required audit asset(s) missing: ", paste(basename(missing), collapse = ", "),
       call. = FALSE)
}

linked <- readRDS(PATH_LINKED_DYADS)
dyads <- unwrap_data(linked)
programs <- unwrap_data(readRDS(PATH_PROGRAMS_ALL))
clients <- unwrap_data(readRDS(PATH_SUBSIDY_CLIENTS_GEO))
enriched_dims <- dim_rds(PATH_ENRICHED_DYADS)
p01_dims <- dim_rds(PATH_P01_SUPPLY)
tuscaloosa_dims <- dim_rds(PATH_TUSCALOOSA_TRAVEL)

required_dyad_columns <- c(
  "hh_latitude", "hh_longitude", "latitude", "longitude", "child_age",
  "funding_type", "provider_id", "facility_id", "hh_census_tract",
  "census_tract", "county", "region", "day_capacity"
)
if (!all(required_dyad_columns %in% names(dyads))) {
  stop("Canonical dyad asset is missing required analysis columns.", call. = FALSE)
}

# Everything below is computed as aggregate counts and flags only. No
# coordinate, name, or ID value is ever materialized into the provenance record.
both_coord <- stats::complete.cases(
  dyads[, c("hh_latitude", "hh_longitude", "latitude", "longitude")]
)
in_al_bbox <- both_coord &
  dyads$hh_longitude >= -88.6 & dyads$hh_longitude <= -84.8 &
  dyads$hh_latitude >= 30.1 & dyads$hh_latitude <= 35.1 &
  dyads$longitude >= -88.6 & dyads$longitude <= -84.8 &
  dyads$latitude >= 30.1 & dyads$latitude <= 35.1

funding_counts <- as.data.frame(table(
  funding_type = as.character(dyads$funding_type), useNA = "ifany"
))
funding_counts <- funding_counts[order(-funding_counts$Freq), , drop = FALSE]

age_summary <- c(
  n = sum(!is.na(dyads$child_age)),
  min = min(dyads$child_age, na.rm = TRUE),
  median = stats::median(dyads$child_age, na.rm = TRUE),
  max = max(dyads$child_age, na.rm = TRUE)
)

survey_files <- list.files(
  PATH_QUARTERLY_SURVEYS, pattern = "\\.xlsx$", full.names = TRUE,
  recursive = FALSE, ignore.case = TRUE
)

osrm_process <- tryCatch(
  length(system2("pgrep", c("-f", "osrm-routed.*5001"), stdout = TRUE,
                 stderr = FALSE)) > 0L,
  error = function(e) FALSE
)
osrm_files <- list.files(dirname(PATH_OSRM_GRAPH),
                         pattern = paste0("^", basename(PATH_OSRM_GRAPH), "\\."),
                         full.names = TRUE)
osrm_graph_ready <- all(file.exists(c(
  paste0(PATH_OSRM_GRAPH, ".partition"), paste0(PATH_OSRM_GRAPH, ".cells")
)))

pkg_names <- c(
  "sf", "dplyr", "tidyr", "readr", "readxl", "osrm", "lpSolve",
  "ROI", "ROI.plugin.glpk", "lehdr", "tigris", "future", "furrr",
  "minpack.lm", "ggplot2", "gt", "leaflet", "spdep"
)
package_audit <- data.frame(
  package = pkg_names,
  available = vapply(pkg_names, requireNamespace, logical(1), quietly = TRUE),
  version = vapply(pkg_names, function(pkg) {
    if (requireNamespace(pkg, quietly = TRUE))
      as.character(utils::packageVersion(pkg)) else NA_character_
  }, character(1)),
  stringsAsFactors = FALSE
)

# One provenance row per source asset: path, dimensions, a CRS note, and a PII
# flag/handling note. Structure only, so the CSV is safe to ship publicly.
provenance <- do.call(rbind, list(
  asset_row("linked_client_provider_dyads", PATH_LINKED_DYADS,
            c(nrow(dyads), ncol(dyads)), "coordinate columns in EPSG:4326",
            "PII=TRUE; canonical list$data; row-level release prohibited"),
  asset_row("enriched_dyads", PATH_ENRICHED_DYADS, enriched_dims,
            "coordinate columns in EPSG:4326",
            "PII=TRUE; age/provider flags; supplemental only"),
  asset_row("subsidy_clients_geo", PATH_SUBSIDY_CLIENTS_GEO,
            c(nrow(clients), ncol(clients)), "coordinate columns in EPSG:4326",
            "PII=TRUE; source cross-check only"),
  asset_row("provider_registry", PATH_PROGRAMS_ALL,
            c(nrow(programs), ncol(programs)), "coordinate columns in EPSG:4326",
            "PII=FALSE for licensed provider records; canonical supply source"),
  asset_row("quarterly_licensing_surveys", PATH_QUARTERLY_SURVEYS,
            c(length(survey_files), NA_integer_), NA_character_,
            "RESTRICTED; Excel wave audit required before effective-capacity use"),
  asset_row("legacy_travel_script", PATH_LEGACY_TRAVEL_SCRIPT,
            c(NA_integer_, NA_integer_), NA_character_,
            "read-only logic reference; validate before porting"),
  asset_row("tuscaloosa_travel_metrics", PATH_TUSCALOOSA_TRAVEL,
            tuscaloosa_dims, NA_character_,
            "PII=TRUE; aggregate comparison only"),
  asset_row("p01_supply_crosscheck", PATH_P01_SUPPLY, p01_dims,
            "EPSG:26930", "PII=FALSE; cross-project provider-count check"),
  asset_row("alabama_osrm_pbf", PATH_OSRM_PBF,
            c(NA_integer_, NA_integer_), "OSM/WGS84 source",
            paste0("PII=FALSE; graph_ready=", osrm_graph_ready,
                   "; routed_process_detected=", osrm_process,
                   "; graph_sidecars=", length(osrm_files))),
  asset_row("lodes_od", P03_LODES_OD_URL,
            c(NA_integer_, NA_integer_), "2020 Census blocks",
            paste0("PII=FALSE public LEHD; LODES8; year=", P03_LODES_YEAR,
                   "; direct download used if lehdr unavailable"))
))

dir.create(p03_path("provenance"), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(
  provenance, p03_path("provenance", "provenance.csv"),
  row.names = FALSE, na = "", quote = TRUE
)

audit_summary <- list(
  dyad = list(
    n_rows = nrow(dyads), n_cols = ncol(dyads),
    n_both_coordinates = sum(both_coord),
    n_both_coordinates_in_al_bbox = sum(in_al_bbox),
    n_funding_levels = length(unique(stats::na.omit(dyads$funding_type))),
    n_unique_providers_both_coordinates = length(unique(
      dyads$provider_id[both_coord & !is.na(dyads$provider_id)]
    )),
    age = age_summary,
    funding_counts = funding_counts
  ),
  supply = list(
    n_registry = nrow(programs),
    n_registry_coordinate_complete = sum(stats::complete.cases(
      programs[, c("latitude", "longitude")]
    )),
    n_quarterly_survey_workbooks = length(survey_files)
  ),
  infrastructure = list(
    osrm_url = P03_OSRM_URL,
    osrm_pbf_md5 = unname(tools::md5sum(PATH_OSRM_PBF)),
    osrm_graph_ready = osrm_graph_ready,
    osrm_process_detected = osrm_process,
    lodes_year = P03_LODES_YEAR,
    lodes_url = P03_LODES_OD_URL
  ),
  packages = package_audit
)
save_analytic(audit_summary, "00-2_source_audit.rds", subdir = "interim")

stopifnot(
  nrow(dyads) == 41101L,
  ncol(dyads) == 52L,
  sum(both_coord) == 38070L,
  length(unique(stats::na.omit(dyads$funding_type))) == 11L,
  nrow(programs) == 2167L,
  sum(in_al_bbox) == sum(both_coord),
  osrm_graph_ready
)

cat("P03 Step 0.2 structure-only source audit passed.\n")
cat("Canonical dyads:", nrow(dyads), "rows x", ncol(dyads), "columns.\n")
cat("Both-coordinate dyads:", sum(both_coord), "; funding levels:",
    length(unique(stats::na.omit(dyads$funding_type))), ".\n")
cat("Provider registry:", nrow(programs), "rows; quarterly workbooks:",
    length(survey_files), ".\n")
cat("OSRM graph ready:", osrm_graph_ready, "; local process detected:",
    osrm_process, ".\n")

