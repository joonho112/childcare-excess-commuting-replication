# =============================================================================
# 00_setup.R -- environment entry point for the P03 replication package
# =============================================================================
#
# Purpose : One place to (1) check the R version, (2) load the shared helper
#           functions in R/, (3) verify (and optionally install) the required
#           packages, and (4) report whether the source data are in place.
#           Sourcing this file is OPTIONAL -- every pipeline script in scripts/
#           and every exhibit builder in exhibits/ is self-contained and sources
#           what it needs -- but it is the friendliest way to check that a fresh
#           machine is ready before running anything.
#
# Paper   : Lee (2026), "How far do subsidized families travel to child care?
#           Excess commuting in Alabama's child care subsidy system"
#           (arXiv preprint; identifier forthcoming).
# Run     : from the repository root:
#             source("00_setup.R")                 # check only
#             P03_INSTALL=1 Rscript 00_setup.R     # check and install missing
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

## ---- 1. R version ----------------------------------------------------------
# The pipeline uses the base pipe |> (R >= 4.1). All published results were
# produced under R 4.6.0; see sessioninfo.txt for the full captured session.
.R_MIN <- "4.1.0"
if (getRversion() < .R_MIN) {
  stop("This package requires R >= ", .R_MIN, " (found ", getRversion(),
       "). Results were produced under R 4.6.0.", call. = FALSE)
}

## ---- 2. Repository root and shared helpers ---------------------------------
# Make the repository root explicit for this session so the exhibit builders
# and any child processes resolve paths consistently.
if (!nzchar(Sys.getenv("P03_REPO_ROOT"))) {
  Sys.setenv(P03_REPO_ROOT = normalizePath(getwd(), mustWork = FALSE))
}

.here <- Sys.getenv("P03_REPO_ROOT")
if (!dir.exists(file.path(.here, "scripts")) ||
    !dir.exists(file.path(.here, "R"))) {
  stop("00_setup.R must be sourced from the repository root (found: ", .here,
       "). cd there, or set P03_REPO_ROOT.", call. = FALSE)
}

for (f in c("fct_io.R", "fct_commute.R", "fct_routing.R",
            "fct_decay.R", "fct_viz.R")) {
  source(file.path(.here, "R", f))
}

## ---- 3. Packages -----------------------------------------------------------
# Required for the full pipeline (routing, LPs, bootstrap, decay, exhibits).
# 'arrow' is optional (only if you read/write Parquet); everything else is
# needed somewhere in scripts/ or exhibits/.
.required <- c(
  "sf", "dplyr", "data.table", "tigris", "lpSolve", "transport",
  "future", "future.apply", "curl", "jsonlite", "digest",
  "ggplot2", "patchwork", "scales", "leaflet", "htmlwidgets", "ragg", "gt"
)
.optional <- c("arrow")

.have <- function(p) requireNamespace(p, quietly = TRUE)
.missing <- .required[!vapply(.required, .have, logical(1))]
.missing_opt <- .optional[!vapply(.optional, .have, logical(1))]

if (length(.missing) && identical(Sys.getenv("P03_INSTALL"), "1")) {
  message("Installing missing packages: ", paste(.missing, collapse = ", "))
  install.packages(.missing)
  .missing <- .required[!vapply(.required, .have, logical(1))]
}

## ---- 4. Source-data status -------------------------------------------------
# The confidential/source inputs are not shipped (see DATA_ACCESS.md). Report
# whether they are in place, but never fail here -- the code is meant to be
# read and audited without data.
.data_root <- P03_DATA_ROOT
.n_present <- sum(file.exists(source_asset_paths()))
.n_total   <- length(source_asset_paths())

## ---- 5. Status report ------------------------------------------------------
cat("\n== P03 excess-commuting replication package ==============================\n")
cat(sprintf("R version        : %s\n", getRversion()))
cat(sprintf("Repository root  : %s\n", .here))
cat(sprintf("Source-data root : %s\n", .data_root))
cat(sprintf("Source assets    : %d of %d present\n", .n_present, .n_total))
if (length(.missing)) {
  cat(sprintf("Missing packages : %s\n", paste(.missing, collapse = ", ")))
  cat("                   install with  P03_INSTALL=1 Rscript 00_setup.R\n")
} else {
  cat("Required packages: all present\n")
}
if (length(.missing_opt)) {
  cat(sprintf("Optional (arrow) : not installed (only needed for Parquet I/O)\n"))
}
if (.n_present < .n_total) {
  cat("\nSource data are not fully in place. You can still read the code and\n")
  cat("inspect the shipped outputs/ exhibits. To reproduce the pipeline, obtain\n")
  cat("the data (DATA_ACCESS.md) and set P03_DATA_ROOT. See scripts/_run_order.md.\n")
}
cat("=========================================================================\n\n")

invisible(TRUE)
