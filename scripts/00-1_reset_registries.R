#!/usr/bin/env Rscript
# =============================================================================
# 00-1_reset_registries.R -- clear the SSOT result registries before a rerun
# =============================================================================
#
# Purpose : Reset outputs/key_numbers.csv and outputs/decay_params.csv to
#           header-only files. The pipeline writes each result with
#           overwrite = TRUE (append_key_number / append_decay_param in
#           R/fct_io.R), so a rerun updates keys in place and this reset is
#           OPTIONAL. Use it when you want a rerun to start from a clean slate --
#           e.g. to detect any key the current code no longer produces.
#
# Note    : The package SHIPS these two files fully populated -- they are the
#           paper's reported numbers. Frozen copies are also kept under
#           verification/expected/, so this reset is fully recoverable: after a
#           successful rerun, compare the regenerated files against those
#           frozen copies with Rscript verification/verify_reproduction.R.
#
# Reads   : nothing.
# Writes  : outputs/key_numbers.csv, outputs/decay_params.csv (header only).
# Run     : Rscript scripts/00-1_reset_registries.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))

.reset_one <- function(path, columns) {
  .write_ssot(.empty_ssot(columns), path)
  cat("[reset] ", path, " -> header only (", length(columns), " columns)\n",
      sep = "")
}

.reset_one(
  p03_path("outputs", "key_numbers.csv"),
  c("key", "value", "unit", "source_script", "computed_at", "note")
)
.reset_one(
  p03_path("outputs", "decay_params.csv"),
  c("model", "stratum", "parameter", "estimate", "conf_low", "conf_high",
    "unit", "source_script", "computed_at", "note")
)

cat("[done] result registries cleared. Re-run the pipeline from scripts/01-1.\n")
