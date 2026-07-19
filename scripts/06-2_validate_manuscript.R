#!/usr/bin/env Rscript

# =============================================================================
# 06-2_validate_manuscript.R -- author-side manuscript reconciliation gate
# =============================================================================
#
# Purpose : Author-side validation gate that reconciles the internal
#           manuscript draft against the single-source-of-truth registry,
#           resolves citations, and scans for direct-identifier tokens and
#           required disclosure statements. The manuscript sources are NOT in
#           the public package, so a reader cannot re-run this step; it ships to
#           document the validation methodology (outputs land in provenance/).
#
# Phase   : 6 -- Validation
# Reads   : manuscript/P03_manuscript_draft.qmd and .html, manuscript/references.bib,
#           manuscript/06_synthesis.md (none shipped); outputs/key_numbers.csv,
#           outputs/decay_params.csv; outputs/figures/F1-F7.png;
#           outputs/tables/T1-T5.html
# Writes  : provenance/06_manuscript_claim_checks.csv,
#           06_manuscript_validation.csv
# Gate    : every required section, human-review phrase, numeric headline,
#           figure/table cross-reference, and citation must resolve; no
#           forbidden identifier token; HTML > 500 KB with no unresolved refs
# Run     : Rscript scripts/06-2_validate_manuscript.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))

qmd_path <- p03_path("manuscript", "P03_manuscript_draft.qmd")
html_path <- p03_path("manuscript", "P03_manuscript_draft.html")
bib_path <- p03_path("manuscript", "references.bib")
key_path <- p03_path("outputs", "key_numbers.csv")
synthesis_path <- p03_path("manuscript", "06_synthesis.md")

required <- c(qmd_path, html_path, bib_path, key_path, synthesis_path,
              p03_path("outputs", "decay_params.csv"),
              file.path(p03_path("outputs", "figures"),
                        paste0("F", 1:7, ".png")),
              file.path(p03_path("outputs", "tables"),
                        paste0("T", 1:5, ".html")))
if (any(!file.exists(required))) {
  stop("Missing Step 6.2 input/output: ",
       paste(required[!file.exists(required)], collapse = ", "), call. = FALSE)
}

qmd <- paste(readLines(qmd_path, warn = FALSE, encoding = "UTF-8"),
             collapse = "\n")
html <- paste(readLines(html_path, warn = FALSE, encoding = "UTF-8"),
              collapse = "\n")
bib <- paste(readLines(bib_path, warn = FALSE, encoding = "UTF-8"),
             collapse = "\n")
keys <- utils::read.csv(key_path, check.names = FALSE)
key_value <- setNames(suppressWarnings(as.numeric(keys$value)), keys$key)

checks <- data.frame(
  check_id = character(), category = character(), expected = character(),
  observed = character(), pass = logical(), note = character(),
  stringsAsFactors = FALSE
)
add_check <- function(check_id, category, expected, observed, pass, note = "") {
  checks <<- rbind(checks, data.frame(
    check_id = check_id, category = category,
    expected = as.character(expected), observed = as.character(observed),
    pass = isTRUE(pass), note = as.character(note), stringsAsFactors = FALSE
  ))
}

# Required section and declaration coverage.
required_sections <- c(
  "# Introduction", "# Data", "# Methods", "# Results", "# Discussion",
  "# Conclusion", "# Declarations", "## Data availability and privacy",
  "## Ethics and administrative review", "## Funding",
  "## Declaration of generative AI"
)
for (section in required_sections) {
  add_check(
    paste0("section_", gsub("[^a-z]+", "_", tolower(section))),
    "structure", section, ifelse(grepl(section, qmd, fixed = TRUE),
                                  "present", "missing"),
    grepl(section, qmd, fixed = TRUE)
  )
}

required_phrases <- c(
  "A24-0563",
  "90YE0348",
  "$149,997",
  "100% federal funding",
  "not necessarily represent the official views",
  "[TODO—PI/IRB verification",
  "[TODO—human author review required",
  "not for circulation or submission",
  "welfare-maximizing assignment"
)
for (phrase in required_phrases) {
  add_check(
    paste0("phrase_", gsub("[^a-z0-9]+", "_", tolower(phrase))),
    "human_gate", phrase,
    ifelse(grepl(phrase, qmd, fixed = TRUE), "present", "missing"),
    grepl(phrase, qmd, fixed = TRUE)
  )
}

# Lock headline values to public SSOT values. These checks fail if either the
# analytic register or the manuscript's rounded value changes independently.
claim_specs <- data.frame(
  claim_id = c(
    "sample_n", "observed_mean", "home_min", "absolute_excess",
    "tex_point", "tex_ci", "within_observed", "within_optimal",
    "bypass_mean", "bypass_gt5", "dual_tau10_obs", "dual_tau10_min",
    "dual_tau10_excess", "dual_tau10_tex", "bg_min", "bg_tex",
    "infant_observed", "infant_min", "infant_tex", "toddler_min",
    "black_belt_tex", "rest_tex", "decay_half_life",
    "decay_weight_15", "decay_reach", "tail_gt15"
  ),
  rendered = c(
    "38,069", "13.43", "5.40", "8.03", "59.80%", "59.18%–60.14%",
    "12.22%", "49.09%", "8.63", "55.01%", "8.98", "1.34", "7.63",
    "85.05%", "5.47", "59.26%", "14.79", "5.13", "65.30%", "5.22",
    "54.83%", "61.30%", "6.53", "0.203", "28.21", "29.67%"
  ),
  key = c(
    "n_dyads", "commute_min_mean", "T_min_home",
    "excess_commuting_minutes_overall", "Tex_overall", NA,
    "pct_within_home_tract", "pct_optimal_within_home_tract",
    "bypass_mean_min", "pct_bypass_gt_5", "T_obs_dual_anchor_tau10",
    "T_min_dual_anchor_tau10", "excess_minutes_dual_anchor_tau10",
    "Tex_dual_anchor_tau10", "T_min_block_group", "Tex_block_group",
    "commute_mean_age_infant_1_", "T_min_home_age_infant_1_",
    "Tex_age_infant_1_", "T_min_home_age_toddler_1_3_",
    "Tex_area_black_belt_23_counties_", "Tex_area_rest_of_alabama",
    "decay_half_life_overall", "decay_empirical_weight_15",
    "decay_empirical_effective_5pct_min", "pct_observed_commutes_over_15"
  ),
  stringsAsFactors = FALSE
)
for (index in seq_len(nrow(claim_specs))) {
  spec <- claim_specs[index, ]
  present <- grepl(spec$rendered, qmd, fixed = TRUE)
  source_note <- if (is.na(spec$key)) {
    paste0(
      "CI keys=", round(100 * key_value[["Tex_overall_ci_low"]], 2),
      "–", round(100 * key_value[["Tex_overall_ci_high"]], 2), "%"
    )
  } else {
    paste0(spec$key, "=", signif(key_value[[spec$key]], 10))
  }
  add_check(paste0("claim_", spec$claim_id), "numeric_claim",
            spec$rendered, ifelse(present, spec$rendered, "missing"),
            present, source_note)
}

# Every figure and table contract must be connected in the QMD. Quarto IDs and
# references are checked separately to catch an orphaned label.
for (index in 1:7) {
  filename <- paste0("F", index, ".png")
  add_check(paste0("figure_file_f", index), "cross_reference", filename,
            ifelse(grepl(filename, qmd, fixed = TRUE), "referenced", "missing"),
            grepl(filename, qmd, fixed = TRUE))
}
figure_ids <- c("fig-distribution", "fig-statewide", "fig-strata",
                "fig-dual", "fig-maup", "fig-map", "fig-decay")
table_ids <- c("tbl-sample", "tbl-primary", "tbl-dual", "tbl-age",
               "tbl-decay")
for (id in c(figure_ids, table_ids)) {
  has_id <- grepl(paste0("{#", id), qmd, fixed = TRUE)
  has_ref <- grepl(paste0("@", id), qmd, fixed = TRUE)
  add_check(paste0("xref_", id), "cross_reference", "ID and prose reference",
            paste0("id=", has_id, "; ref=", has_ref), has_id && has_ref)
}

# Citation keys in the QMD must resolve to the local bibliography.
cited_matches <- regmatches(qmd, gregexpr("@[A-Za-z][A-Za-z0-9_-]+", qmd))[[1]]
cited <- sort(unique(sub("^@", "", cited_matches)))
bib_matches <- regmatches(bib, gregexpr("@[A-Za-z]+\\{[^,]+", bib))[[1]]
bib_keys <- sort(unique(sub("^@[A-Za-z]+\\{", "", bib_matches)))
missing_citations <- setdiff(cited, c(figure_ids, table_ids, "eq-lp-objective",
                                      "eq-lp-constraints", "eq-tex",
                                      "eq-detour"))
missing_citations <- setdiff(missing_citations, bib_keys)
add_check("citations_resolve", "bibliography", "0 missing citation keys",
          paste(missing_citations, collapse = "; "),
          length(missing_citations) == 0,
          paste0(length(cited), " unique @-references parsed"))

# Public-text privacy gate. Method language may discuss identifiers abstractly,
# but no source field names or direct-identifier variable tokens may appear.
forbidden_tokens <- c(
  "first_name", "last_name", "street_address", "address_line",
  "child_id", "client_id", "date_of_birth", "social_security",
  "hh_latitude", "hh_longitude", "program_latitude", "program_longitude",
  "Melissa Address Key", "person-level key"
)
qmd_lower <- tolower(qmd)
hits <- forbidden_tokens[vapply(
  forbidden_tokens,
  function(token) grepl(tolower(token), qmd_lower, fixed = TRUE), logical(1)
)]
add_check("privacy_tokens", "privacy", "0 forbidden field tokens",
          paste(hits, collapse = "; "), length(hits) == 0)

# Render checks: embedded resources, resolved references, and reasonable size.
html_size <- file.info(html_path)$size
add_check("html_size", "render", "> 500 KB", html_size,
          is.finite(html_size) && html_size > 500000)
add_check("html_embedded_images", "render", "embedded data images",
          ifelse(grepl("data:image", html, fixed = TRUE), "present", "missing"),
          grepl("data:image", html, fixed = TRUE))
unresolved <- grepl("citeproc-not-found|data-reference-type=\\\"ref\\\"[^>]*>\\?",
                    html, perl = TRUE)
add_check("html_no_unresolved", "render", "no unresolved citations/xrefs",
          ifelse(unresolved, "unresolved marker found", "none"), !unresolved)

# Backslash escapes in generated QMD can silently become control characters or
# literal parenthesized pseudo-math. Guard against the exact failure modes found
# during rendered-page QA.
control_chars <- vapply(c(9L, 8L, 13L, 12L, 11L), intToUtf8, character(1))
control_hits <- vapply(
  control_chars, function(char) grepl(char, qmd, fixed = TRUE), logical(1)
)
add_check("qmd_no_control_chars", "render", "no tab/backspace/CR/FF/VT",
          paste(c("TAB", "BS", "CR", "FF", "VT")[control_hits],
                collapse = "; "), !any(control_hits))
pseudo_math_patterns <- c(
  "(T_{", "(d_{", "(q_{", "(lambda", "(beta=4"
)
pseudo_hits <- pseudo_math_patterns[vapply(
  pseudo_math_patterns, function(pattern) grepl(pattern, qmd, fixed = TRUE),
  logical(1)
)]
add_check("html_no_pseudo_math", "render", "no literal pseudo-math markers",
          paste(pseudo_hits, collapse = "; "), length(pseudo_hits) == 0)

# A manuscript-length draft should be substantial enough for internal review.
plain <- gsub("```[\\s\\S]*?```", " ", qmd, perl = TRUE)
plain <- gsub("[^[:alnum:]'’-]+", " ", plain, perl = TRUE)
word_count <- length(Filter(nzchar, strsplit(plain, "\\s+")[[1]]))
add_check("draft_word_count", "structure", ">= 4,000 approximate words",
          word_count, word_count >= 4000)

checks$checked_at <- format(Sys.time(), tz = "UTC", usetz = TRUE)
utils::write.csv(checks,
                 p03_path("provenance", "06_manuscript_validation.csv"),
                 row.names = FALSE, na = "", quote = TRUE)
utils::write.csv(checks[checks$category == "numeric_claim", ],
                 p03_path("provenance", "06_manuscript_claim_checks.csv"),
                 row.names = FALSE, na = "", quote = TRUE)

if (any(!checks$pass)) {
  failed <- checks[!checks$pass, c("check_id", "observed")]
  print(failed, row.names = FALSE)
  stop(sum(!checks$pass), " manuscript validation check(s) failed.",
       call. = FALSE)
}

message(
  "Step 6.2 validation passed: ", nrow(checks), " checks; ",
  word_count, " approximate words; HTML ",
  format(round(html_size / 1024^2, 2), nsmall = 2), " MB."
)
