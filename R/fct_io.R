# =============================================================================
# fct_io.R -- portable paths and privacy-aware I/O helpers
# =============================================================================
#
# Purpose : Resolve every path the pipeline reads or writes in a way that is
#           portable across machines, and provide the small set of I/O helpers
#           the scripts share: reading source assets, saving restricted
#           analytic objects, and appending to the two single-source-of-truth
#           (SSOT) result registries (outputs/key_numbers.csv and
#           outputs/decay_params.csv).
#
# Paper   : Lee (2026), "How far do subsidized families travel to child care?
#           Excess commuting in Alabama's child care subsidy system"
#           (arXiv preprint; identifier forthcoming).
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT (code). Data are NOT covered by this license; see DATA_ACCESS.md.
#
# ---------------------------------------------------------------------------
# TWO ROOTS, DELIBERATELY SEPARATED
# ---------------------------------------------------------------------------
#   P03_CODEBASE_ROOT -- this repository. Holds scripts/, exhibits/, outputs/,
#                        provenance/, and the (git-ignored) data/ working tree.
#                        Everything the pipeline WRITES is addressed under it.
#                        Resolution: the P03_REPO_ROOT env var if set, else the
#                        current working directory (run from the repo root).
#
#   P03_DATA_ROOT     -- where the confidential / source INPUTS live. The DHR
#                        administrative extract, the commercial geocoding
#                        product, the curated provider layer, and the OSRM road
#                        graph are obtained separately and are NEVER shipped
#                        here (see DATA_ACCESS.md and data/README.md for the
#                        expected layout). Resolution: the P03_DATA_ROOT env
#                        var if set, else data/source/ inside the repository.
#
# The data root need NOT exist for this file to load, so the code can be read
# and audited with no data present. A script that actually opens a source asset
# fails through require_source_asset() (or read_src()) with a message pointing
# the reader to DATA_ACCESS.md.
# =============================================================================


# ---------------------------------------------------------------------------
# 1. Package root (this repository)
# ---------------------------------------------------------------------------

.p03_resolve_repo_root <- function() {
  env <- Sys.getenv("P03_REPO_ROOT", unset = "")
  root <- if (nzchar(env)) env else getwd()
  root <- normalizePath(root, mustWork = FALSE)
  # A light sanity check: the repo root should contain scripts/ or outputs/.
  # We warn (never stop) so the package still loads from an unusual directory.
  if (!dir.exists(file.path(root, "scripts")) &&
      !dir.exists(file.path(root, "outputs"))) {
    warning(
      "P03 repository root '", root, "' contains no scripts/ or outputs/ ",
      "directory. Run scripts from the repository root, or set the ",
      "P03_REPO_ROOT environment variable. See README.md.",
      call. = FALSE
    )
  }
  root
}

P03_CODEBASE_ROOT <- .p03_resolve_repo_root()

#' Build a path inside this repository.
#' @param ... Path components appended to the repository root.
p03_path <- function(...) {
  file.path(P03_CODEBASE_ROOT, ...)
}


# ---------------------------------------------------------------------------
# 2. Source-data root (NOT part of this repository; see DATA_ACCESS.md)
# ---------------------------------------------------------------------------

P03_DATA_ROOT <- Sys.getenv(
  "P03_DATA_ROOT",
  unset = file.path(P03_CODEBASE_ROOT, "data", "source")
)

#' Build a path inside the (external) source-data root.
#' @param ... Path components appended to P03_DATA_ROOT.
src_path <- function(...) {
  file.path(P03_DATA_ROOT, ...)
}

# -- Restricted DHR + commercial assets (confidential; never shipped) --------
# Filenames are the ones the reader is asked to reproduce in data/README.md.
PATH_LINKED_DYADS        <- src_path("restricted", "linked_clients_programs.rds")
PATH_ENRICHED_DYADS      <- src_path("restricted", "all_subsidy_households_geocoded.rds")
PATH_SUBSIDY_CLIENTS_GEO <- src_path("restricted", "subsidy_clients_geo.rds")
PATH_PROGRAMS_ALL        <- src_path("restricted", "programs_all.rds")
PATH_QUARTERLY_SURVEYS   <- src_path("restricted", "quarterly_licensing_surveys")
PATH_TUSCALOOSA_TRAVEL   <- src_path("restricted", "df_tuscaloosa_with_travel_metrics.rds")

# -- Curated provider layer (geocoded licensed providers; restricted) --------
# The statewide provider-coordinate registry (carried from the P01 pipeline).
PATH_P01_SUPPLY          <- src_path("curated", "01_supply_providers.rds")

# -- Public routing engine (OSM extract + built OSRM graph) ------------------
PATH_OSRM_PBF            <- src_path("osrm", "alabama-latest.osm.pbf")
PATH_OSRM_GRAPH          <- sub("\\.osm\\.pbf$", ".osrm", PATH_OSRM_PBF)

# -- Optional reference material (not required to reproduce results) ----------
PATH_LEGACY_TRAVEL_SCRIPT <- src_path("reference", "measure-travel-distances.R")
PATH_P01_OSRM_SETUP       <- src_path("reference", "setup_osrm.sh")

# -- Routing service + public LODES workplace-flow file ----------------------
P03_OSRM_URL   <- Sys.getenv("P03_OSRM_URL", unset = "http://127.0.0.1:5001")
P03_LODES_YEAR <- as.integer(Sys.getenv("P03_LODES_YEAR", unset = "2023"))
P03_LODES_OD_URL <- sprintf(
  "https://lehd.ces.census.gov/data/lodes/LODES8/al/od/al_od_main_JT00_%d.csv.gz",
  P03_LODES_YEAR
)


# ---------------------------------------------------------------------------
# 3. Reading source assets
# ---------------------------------------------------------------------------

#' Stop with a data-access pointer when a source asset is missing.
#'
#' Restricted and source inputs are not shipped with this package. When a
#' script tries to read one that is absent, this makes the failure explicit and
#' actionable rather than a bare "cannot open the connection".
#'
#' @param path Character(1). The asset path (typically a PATH_* constant).
#' @return `path`, invisibly, when the file exists.
require_source_asset <- function(path) {
  if (length(path) != 1L || is.na(path) || !file.exists(path)) {
    stop(
      "Required source asset not found:\n  ", path, "\n",
      "This file is NOT shipped with the replication package. Obtain the data ",
      "as described in DATA_ACCESS.md, place it in the layout documented in ",
      "data/README.md, and set the P03_DATA_ROOT environment variable to its ",
      "location (or drop it under data/source/).",
      call. = FALSE
    )
  }
  invisible(path)
}

#' Read a source asset by extension (.rds / .csv / .parquet).
#'
#' A thin, format-aware reader for the confidential/source inputs. Missing
#' files raise the actionable require_source_asset() error above.
#'
#' @param path Character(1). Path to the asset.
#' @return The deserialized object (data frame for csv/parquet).
read_src <- function(path) {
  require_source_asset(path)

  extension <- tolower(tools::file_ext(path))
  switch(
    extension,
    rds = readRDS(path),
    csv = utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    parquet = {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("Package 'arrow' is required for Parquet input.", call. = FALSE)
      }
      arrow::read_parquet(path)
    },
    stop("Unsupported source format: ", extension, call. = FALSE)
  )
}


# ---------------------------------------------------------------------------
# 4. Saving restricted analytic objects
# ---------------------------------------------------------------------------

#' Save a derived analytic object under data/ (git-ignored).
#'
#' Restricted, row-level, or otherwise linkable objects live only under the
#' git-ignored data/ tree and are never released. The helper enforces an .rds
#' filename with no directory traversal and xz compression.
#'
#' @param object The R object to serialize.
#' @param filename A single .rds basename (no directories).
#' @param subdir Either "analytic" (canonical objects) or "interim" (caches).
#' @return The destination path, invisibly.
save_analytic <- function(object, filename, subdir = c("analytic", "interim")) {
  subdir <- match.arg(subdir)
  if (length(filename) != 1L || is.na(filename) || basename(filename) != filename) {
    stop("filename must be one basename without directory traversal.", call. = FALSE)
  }
  if (tolower(tools::file_ext(filename)) != "rds") {
    stop("Restricted analytic objects must use an .rds filename.", call. = FALSE)
  }

  destination <- p03_path("data", subdir, filename)
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  saveRDS(object, destination, compress = "xz")
  invisible(destination)
}


# ---------------------------------------------------------------------------
# 5. Single-source-of-truth (SSOT) result registries
# ---------------------------------------------------------------------------
# Every headline number the paper reports is appended, once, to
# outputs/key_numbers.csv; every fitted decay parameter to
# outputs/decay_params.csv. Downstream figure/table builders read back from
# these registries and assert the plotted values against them (tol 1e-9), so a
# drift anywhere in the pipeline is caught before an exhibit is written.
#
# The append helpers below default to erroring on a duplicate key, but every
# pipeline call passes overwrite = TRUE, so a rerun updates each key in place.
# scripts/00-1_reset_registries.R clears both files to a clean slate if you want
# a rerun to also drop any key the current code no longer produces.

.empty_ssot <- function(columns) {
  out <- as.data.frame(stats::setNames(replicate(
    length(columns), character(), simplify = FALSE
  ), columns), stringsAsFactors = FALSE)
  out
}

.read_ssot <- function(path, columns) {
  if (!file.exists(path)) return(.empty_ssot(columns))
  out <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  if (!identical(names(out), columns)) {
    stop(basename(path), " does not match its required schema.", call. = FALSE)
  }
  out[] <- lapply(out, as.character)
  out
}

.write_ssot <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(object, path, row.names = FALSE, na = "", quote = TRUE)
  invisible(path)
}

#' Append (or overwrite) one headline number in outputs/key_numbers.csv.
#'
#' Duplicate keys are a hard error unless `overwrite = TRUE`; the pipeline always
#' passes `overwrite = TRUE`, so reruns update keys in place. Clear the registry
#' with scripts/00-1_reset_registries.R for a clean slate.
#'
#' @param key,value,unit,source_script,note Registry fields.
#' @param overwrite Replace an existing row with the same key instead of erroring.
#' @return The written row, invisibly.
append_key_number <- function(
    key, value, unit, source_script, note = "", overwrite = FALSE) {
  columns <- c("key", "value", "unit", "source_script", "computed_at", "note")
  path <- p03_path("outputs", "key_numbers.csv")
  existing <- .read_ssot(path, columns)
  duplicate <- existing$key == key
  if (any(duplicate) && !isTRUE(overwrite)) {
    stop("Duplicate key_numbers key: ", key, call. = FALSE)
  }
  if (any(duplicate)) existing <- existing[!duplicate, , drop = FALSE]

  row <- data.frame(
    key = as.character(key), value = as.character(value), unit = as.character(unit),
    source_script = as.character(source_script),
    computed_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    note = as.character(note), stringsAsFactors = FALSE
  )
  .write_ssot(rbind(existing, row), path)
  invisible(row)
}

#' Append (or overwrite) one fitted decay parameter in outputs/decay_params.csv.
#'
#' @param model,stratum,parameter,estimate,conf_low,conf_high,unit,source_script,note
#'   Registry fields (confidence limits optional).
#' @param overwrite Replace an existing (model, stratum, parameter) row.
#' @return The written row, invisibly.
append_decay_param <- function(
    model, stratum, parameter, estimate, conf_low = NA, conf_high = NA,
    unit = "", source_script, note = "", overwrite = FALSE) {
  columns <- c(
    "model", "stratum", "parameter", "estimate", "conf_low", "conf_high",
    "unit", "source_script", "computed_at", "note"
  )
  path <- p03_path("outputs", "decay_params.csv")
  existing <- .read_ssot(path, columns)
  duplicate <- existing$model == model & existing$stratum == stratum &
    existing$parameter == parameter
  if (any(duplicate) && !isTRUE(overwrite)) {
    stop("Duplicate decay parameter: ", model, "/", stratum, "/", parameter,
         call. = FALSE)
  }
  if (any(duplicate)) existing <- existing[!duplicate, , drop = FALSE]

  row <- data.frame(
    model = as.character(model), stratum = as.character(stratum),
    parameter = as.character(parameter), estimate = as.character(estimate),
    conf_low = as.character(conf_low), conf_high = as.character(conf_high),
    unit = as.character(unit), source_script = as.character(source_script),
    computed_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    note = as.character(note), stringsAsFactors = FALSE
  )
  .write_ssot(rbind(existing, row), path)
  invisible(row)
}

#' Return every source-asset path constant (PATH_*) as a named vector.
#' Used by the Phase 0 source audit and by data/README.md checks.
source_asset_paths <- function() {
  env <- environment(source_asset_paths)
  constants <- ls(envir = env, pattern = "^PATH_")
  unlist(stats::setNames(mget(constants, envir = env), constants), use.names = TRUE)
}
