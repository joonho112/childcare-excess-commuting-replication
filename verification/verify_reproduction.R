#!/usr/bin/env Rscript
# =============================================================================
# verify_reproduction.R -- check the shipped results against the frozen anchors
# =============================================================================
#
# Purpose : A no-data integrity check that any reader can run. It confirms that
#           (1) the shipped result registries (outputs/key_numbers.csv,
#           outputs/decay_params.csv) still match the frozen reference copies in
#           verification/expected/; (2) every headline number named in
#           verification/reproduction-map.csv resolves to a key in the registry;
#           and (3) every figure/table the map lists, and the script that builds
#           it, is present. It reads only shipped files -- no source data.
#
# Run     : Rscript verification/verify_reproduction.R   (from the repo root)
# Exit    : 0 if everything checks out; 1 on any mismatch or missing artifact.
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)

ROOT <- normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE)
rp <- function(...) file.path(ROOT, ...)

TOL <- 1e-9
fail <- 0L
ok   <- function(msg) cat("[OK]   ", msg, "\n", sep = "")
bad  <- function(msg) { cat("[FAIL] ", msg, "\n", sep = ""); fail <<- fail + 1L }
sect <- function(msg) cat("\n== ", msg, " ", strrep("=", max(0, 60 - nchar(msg))), "\n", sep = "")

# Compare two character values: numeric within TOL if both parse, else exact.
same_value <- function(a, b) {
  na <- suppressWarnings(as.numeric(a)); nb <- suppressWarnings(as.numeric(b))
  if (!is.na(na) && !is.na(nb)) return(abs(na - nb) <= TOL + TOL * abs(nb))
  identical(as.character(a), as.character(b))
}

read_csv <- function(path) {
  if (!file.exists(path)) stop("Missing required file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                  colClasses = "character")
}

## ---- 1. Registry integrity: live vs frozen --------------------------------
sect("1. Result registries vs frozen reference")

check_registry <- function(live_path, expected_path, id_cols, val_cols, label) {
  live <- read_csv(live_path)
  ref  <- read_csv(expected_path)
  key  <- function(df) do.call(paste, c(df[id_cols], sep = ""))
  lk <- key(live); rk <- key(ref)
  missing <- setdiff(rk, lk); extra <- setdiff(lk, rk)
  if (length(missing)) bad(sprintf("%s: %d frozen row(s) absent from live registry",
                                    label, length(missing)))
  if (length(extra))   bad(sprintf("%s: %d live row(s) not in frozen reference",
                                    label, length(extra)))
  common <- intersect(rk, lk)
  li <- match(common, lk); ri <- match(common, rk)
  mism <- 0L
  for (col in val_cols) {
    diffs <- which(!mapply(same_value, live[[col]][li], ref[[col]][ri]))
    mism <- mism + length(diffs)
    if (length(diffs)) {
      for (d in head(diffs, 5)) {
        bad(sprintf("%s[%s].%s : live=%s vs frozen=%s", label,
                    common[d], col, live[[col]][li][d], ref[[col]][ri][d]))
      }
    }
  }
  if (!length(missing) && !length(extra) && mism == 0L) {
    ok(sprintf("%s: %d rows match the frozen reference exactly", label, length(common)))
  }
}

check_registry(rp("outputs", "key_numbers.csv"),
               rp("verification", "expected", "key_numbers.csv"),
               id_cols = "key", val_cols = "value", label = "key_numbers")
check_registry(rp("outputs", "decay_params.csv"),
               rp("verification", "expected", "decay_params.csv"),
               id_cols = c("model", "stratum", "parameter"),
               val_cols = c("estimate", "conf_low", "conf_high"),
               label = "decay_params")

## ---- 2. Reproduction map: every claim traces to the registry --------------
sect("2. Headline numbers -> key_numbers.csv")

kn  <- read_csv(rp("outputs", "key_numbers.csv"))
map <- read_csv(rp("verification", "reproduction-map.csv"))

value_rows <- map[nzchar(map$ssot_key), , drop = FALSE]
for (i in seq_len(nrow(value_rows))) {
  k <- value_rows$ssot_key[i]
  hit <- which(kn$key == k)
  if (length(hit) != 1L) {
    bad(sprintf("map key '%s' not found (uniquely) in key_numbers.csv", k))
  } else {
    cat(sprintf("[OK]    %-42s = %-18s  (paper: %s)\n",
                k, kn$value[hit], value_rows$paper_text[i]))
  }
}

## ---- 3. Every exhibit and its builder is present --------------------------
sect("3. Figures / tables and their builders")

exhibit_rows <- map[nzchar(map$artifact), , drop = FALSE]
for (i in seq_len(nrow(exhibit_rows))) {
  scr <- exhibit_rows$reproducing_script[i]
  art <- exhibit_rows$artifact[i]
  scr_ok <- file.exists(rp(scr))
  art_ok <- file.exists(rp(art))
  if (scr_ok && art_ok) {
    ok(sprintf("%-46s <- %s", art, scr))
  } else {
    if (!scr_ok) bad(sprintf("builder missing: %s", scr))
    if (!art_ok) bad(sprintf("artifact missing: %s", art))
  }
}

## ---- Also check builders named by value rows exist -------------------------
builders <- unique(map$reproducing_script[nzchar(map$reproducing_script)])
missing_builders <- builders[!file.exists(rp(builders))]
if (length(missing_builders)) {
  for (b in missing_builders) bad(sprintf("reproducing script missing: %s", b))
}

## ---- Summary --------------------------------------------------------------
sect("Summary")
cat(sprintf("key_numbers rows checked : %d\n", nrow(kn)))
cat(sprintf("map value rows           : %d\n", nrow(value_rows)))
cat(sprintf("map exhibit rows         : %d\n", nrow(exhibit_rows)))
if (fail == 0L) {
  cat("\nALL CHECKS PASSED. Shipped results match the frozen reference and every\n")
  cat("mapped number and exhibit is present.\n")
  quit(status = 0L)
} else {
  cat(sprintf("\n%d CHECK(S) FAILED.\n", fail))
  quit(status = 1L)
}
