# Canonical run order

This manifest is the authoritative execution order for P03. Numbered scripts are added only after their implementation step passes its validation gate.

## Execution rules

- Run from the repository root in a clean R session.
- Confirm every declared input exists before execution; stop at a failed gate.
- Read source assets in place through constants in `R/fct_io.R` (set `P03_DATA_ROOT`; see `DATA_ACCESS.md`).
- Keep all row-level or potentially linkable objects under ignored `data/` paths.
- Release only aggregate, disclosure-reviewed outputs; suppress cells with `n < 10`.
- Add headline values through `append_key_number()` and decay estimates through `append_decay_param()`.
- Use `set.seed(20260715)` for randomized procedures.

> The reproducible pipeline for a data-holding reader is steps 2–18 (`01-1` … `06-1`).
> Step 1 (`00-2`, the source audit) and step 19 (`06-2`, the manuscript check) are
> author-side: they read raw source assets and the manuscript draft that this
> package does not ship, so a reader cannot re-run them. Their outputs ship under
> `provenance/` for transparency.

## Scripts

1. `scripts/00-2_audit_sources.R`
   - Inputs: canonical restricted dyads, provider registry, quarterly-survey directory, P01 OSRM graph/setup, and comparison assets registered in `R/fct_io.R`.
   - Outputs: `provenance/provenance.csv` and restricted aggregate audit object `data/interim/00-2_source_audit.rds`.
   - Gate: 41,101 × 52 canonical dyads; 38,070 with both coordinate pairs; 11 funding levels; 2,167 registry rows; all complete coordinate pairs inside the conservative Alabama bounding box; fixed local OSRM graph ready.

2. `scripts/01-1_prepare_dyads.R`
   - Inputs: canonical `linked_clients_programs.rds$data`.
   - Outputs: restricted `data/analytic/01_dyads.rds`; aggregate `outputs/tables/01_dyad_exclusion_flow.csv` and `01_dyad_age_funding_summary.csv`; dyad SSOT keys.
   - Gate: exactly 38,069 dyads; 3,031 missing-coordinate exclusions plus one official-state-boundary exclusion; age/funding partitions reconcile; no direct-identifier columns; valid EPSG:26930 home geometry.

3. `scripts/01-2_prepare_supply.R`
   - Inputs: restricted `01_dyads.rds`, `programs_all.rds$data`, and P01's curated provider coordinate layer.
   - Outputs: restricted/provider `data/analytic/01_supply.rds`, `01_supply_all_licensed.rds`; aggregate `outputs/tables/01_supply_summary.csv`; supply SSOT keys.
   - Gate: 1,237 observed-participation facilities, all linked and routable; 81,055 primary licensed day slots; 38,069 observed-count sensitivity slots; 2,164 routable all-licensed sensitivity facilities.

4. `scripts/01-3_aggregate_demand.R`
   - Inputs: restricted `01_dyads.rds`; public 2020 Census cartographic tracts and block groups downloaded by `tigris`.
   - Outputs: restricted `01_demand_tract.rds`, `01_demand_bg.rds`; cached public `01_tiger2020_geographies.rds`; aggregate geography QA table and SSOT keys.
   - Gate: all retained homes match exactly one 2020 tract/BG; tract and BG age×funding counts both sum to 38,069; centroids use all children in each origin; published counts flag cells below 10.

5. `scripts/01-4_route_commutes.R`
   - Inputs: restricted dyads, tract/BG demand centroids, subsidy-participating supply, fixed P01 Alabama OSRM graph on localhost:5001, and aggregate Tuscaloosa comparison.
   - Outputs: restricted `01_observed_commute.rds`, `01_od_candidate.rds`, resumable ignored routing chunks; aggregate routing QA and provenance metadata; preliminary routing SSOT keys.
   - Gate: all 38,069 observed pairs represented; every tract/BG origin has a reachable candidate; no routed pair outside the 165-km prefilter is <=90 minutes; PBF/OSRM version fixed; no restricted coordinate leaves localhost.

6. `scripts/01-5_prepare_lodes_master.R`
   - Inputs: official Census LODES8 2023 AL main plus FL/GA/MS/TN aux JT00 files, 2020 work-tract geometry, and all validated Phase 1 analytic objects.
   - Outputs: `01_lodes_flows.rds`, restricted `01_analytic_master.rds`; frozen LODES files; source/hash metadata; aggregate master summary and SSOT keys.
   - Gate: hashes match; Alabama-resident flows only; tract work locations link to 2020 geography; master demand and observed counts both reconcile to 38,069 without join loss.

7. `scripts/02-1_summarize_observed.R`
   - Inputs: restricted dyads/routes/geography, participating provider geometry, and 2020 tracts.
   - Outputs: restricted aggregate `02_observed_summary.rds`; disclosure-masked distribution table; Black Belt definition provenance; observed-distribution SSOT keys.
   - Gate: all grouping dimensions reconcile to 38,069; all providers have official 2020 tracts; quantiles are monotone; cells below 10 are suppressed in public output.

8. `scripts/02-2_analyze_bypass.R`
   - Inputs: exact homes, observed routes, BG geography, participating supply, and BG candidate OD.
   - Outputs: restricted `02_bypass.rds` with dyad-level nearest/bypass data and models; masked summary and coefficient tables; shortlist routing metadata; bypass SSOT keys.
   - Gate: 40 routed centroid candidates per BG; every dyad has an exact routed shortlist minimum; attended route included as fallback; bypass nonnegative; ten independent reroutes match exactly; public cells below 10 masked.

9. `scripts/03-1_solve_lp_home.R`
   - Inputs: tract age demand, participating supply/capacity/age eligibility, tract candidate OD, observed summaries, and provider tract geography.
   - Outputs: restricted sparse-positive assignment `03_lp_home.rds`; aggregate LP summary; solver metadata; home T_min SSOT keys.
   - Gate: optimal status; all 38,069 demand allocated; provider capacity and age eligibility respected; no big-M assignment; continuous transportation solution integral; T_min overall/age never exceeds T_obs.

10. `scripts/03-2_compute_excess_commuting.R`
   - Inputs: home LP assignment, tract funding composition, observed routes/summaries, and dyad home geography.
   - Outputs: restricted `03_Tex.rds`; marginal and disclosure-masked cross-stratum tables; excess-commuting SSOT keys.
   - Gate: observed/optimal counts reconcile in every marginal stratum; funding decomposition exactly preserves each origin-age LP flow; marginal T_ex remains in [0,1]; public cross cells below 10 are masked.

11. `scripts/03-3_solve_lp_dual_anchor.R`
   - Inputs: home LP universe, LODES worker-weighted work centroids, home candidate OD, observed attended routes, and provider geometry.
   - Outputs: restricted `03_lp_workplace.rds`; dual-anchor comparison and solver metadata; tau=10 SSOT keys.
   - Gate: tau 5/10/15 LPs are optimal and integral; demand/capacity/age gates pass; no big-M flow; dual-anchor T_min never exceeds home-only T_min; redefined T_ex remains in [0,1].

12. `scripts/03-4_solve_lp_maup.R`
   - Inputs: block-group age demand and candidate OD, primary capacity/age eligibility, official 2020 BGs, and tract LP benchmark.
   - Outputs: restricted `03_maup.rds`; overall/age comparison tables; solver metadata; BG SSOT keys.
   - Gate: optimal integral solution; all demand allocated; capacity/age gates pass; no big-M flow; BG overall/age T_min <= T_obs; T_ex remains in [0,1].

13. `scripts/03-5_bootstrap_excess_commuting.R`
   - Inputs: retained dyads/routes/geography, tract-age cost matrix, fixed capacity/age eligibility, and validated home LP objective.
   - Outputs: restricted 1,000-replicate `03_Tex_bootstrap.rds`; percentile-CI table; engine/run metadata; CI SSOT keys.
   - Gate: exact short-transportation-simplex point objective matches lpSolve within 1e-6; every replicate recomputes demand, T_obs, LP, and T_ex; all replicate T_ex values are finite and in [0,1]; fixed seed 20260715.

14. `scripts/04-1_fit_decay.R`
   - Inputs: exact observed routes, tract-age demand, participating-provider age eligibility, and tract candidate OD.
   - Outputs: restricted `04_decay_fits.rds`; fit/bin tables; empirical decay parameter SSOT rows and headline keys.
   - Gate: opportunity exposure positive in all 5-minute bins under 90; exponential/power/Gaussian Poisson-offset fits decay monotonically; one AIC winner per stratum; all 38,069 routes reconcile between fit window and excluded tail.

15. `scripts/04-2_compare_export_decay.R`
   - Inputs: validated empirical decay fits, observed routes/geography, P01's active step convention, and Davis et al.'s primary technical appendix.
   - Outputs: restricted `04_decay_comparison.rds`; benchmark/curve/tail tables; assumption provenance; reusable empirical and assumed rows in `decay_params.csv`.
   - Gate: all curves remain in [0,1]; empirical winner is monotone; Davis beta=4 formula spot-check passes; home-area tail counts reconcile; empirical 5% reach exceeds the primary 15-minute hard cutoff.

16. `scripts/05-1_make_figures.R`
   - Inputs: aggregate excess/CI, observed/bypass, dual-anchor, MAUP, decay, official TIGER geography, and licensed participating-provider points.
   - Outputs: `F1`–`F7` PNG/PDF files and an aggregate/provider-only Leaflet map -- regenerated author-side and NOT shipped (the polished `exhibits/` figures supersede F1-F7; the map is git-ignored because it embeds exact provider coordinates); plus the chart contracts, numeric reconciliation, and privacy audit, which DO ship under `provenance/`.
   - Gate: all public artifacts exist; plotted headline numbers match `key_numbers.csv`; no child points or direct identifiers are exported; histogram cells below 10 are suppressed.

17. `scripts/05-2_make_tables.R`
   - Inputs: observed/bypass, excess/expanded bootstrap CI, dual-anchor, MAUP, decay, and SSOT outputs.
   - Outputs: public T1–T5 HTML/LaTeX/CSV tables, SSOT CI keys, numeric reconciliation, and privacy audit.
   - Gate: all publication files exist; every T2 stratum has B=1,000 CI and N>=10; headline values match `key_numbers.csv`; direct-identifier field tokens are absent.

18. `scripts/06-1_validate_synthesis.R`
   - Inputs: full aggregate analytic outputs, final bootstrap, Hu comparison constants, and restricted legacy Tuscaloosa travel object.
   - Outputs: aggregate Tuscaloosa concordance table, difference/claim inventories, and Tuscaloosa SSOT keys.
   - Gate: legacy/current Tuscaloosa mean/median/p95 each agree within 0.25 minutes; all 22 bootstrap point estimates lie within B=1,000 CIs; age interpretation distinguishes observed/excess burden from the minimum-time floor.

19. `scripts/06-2_validate_manuscript.R`
   - Inputs: evidence-checked synthesis, public SSOT values, F1–F7 figures, T1–T5 tables, local bibliography, and the rendered manuscript draft.
   - Outputs: `manuscript/P03_manuscript_draft.qmd` and embedded-resource HTML; manuscript claim and validation inventories.
   - Gate: all headline strings reconcile to `key_numbers.csv`; figures/tables have connected Quarto IDs and prose references; citations resolve; no forbidden direct-identifier field tokens appear; DHR, ACF, ethics, privacy, AI, and human-review gates are present; rendered HTML is self-contained.
