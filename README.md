# Replication package: How far do subsidized families travel to child care? Excess commuting in Alabama's child care subsidy system

[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![R >= 4.1](https://img.shields.io/badge/R-%3E%3D%204.1-1f65b7.svg)](https://www.r-project.org/)

This repository is the replication package for

> **How far do subsidized families travel to child care? Excess commuting in
> Alabama's child care subsidy system.**
> JoonHo Lee (2026). arXiv preprint (identifier forthcoming).
> <!-- TODO(author): replace with the arXiv identifier / DOI once posted. -->

It contains the code that produces every number, figure, and table in the paper;
the paper's shipped figures and tables; the aggregate result registries; and the
provenance and verification metadata. A rendered walkthrough — how the code works
and how to run it — is the
[replication guide](https://joonho112.github.io/childcare-excess-commuting-replication/)
(source in `docs/`).

The analysis runs on **confidential administrative data that cannot be
redistributed**, so this package ships **no data**. It ships everything else, and
a guide to obtaining the inputs yourself ([`DATA_ACCESS.md`](DATA_ACCESS.md)).

---

## Overview

Subsidized families often use a child-care provider that is not the nearest one
available. This paper measures the gap between *observed* and *minimum-possible*
travel: given where families live, where participating providers are, and those
providers' licensed capacity and age eligibility, what is the least average
travel that could serve the observed families — and how much farther do they
actually go? This is the **excess-commuting** framework (from the
journey-to-work literature), applied to the journey to child care with routed
travel times, a capacity-constrained transportation optimization, bootstrap
uncertainty, a work-corridor sensitivity, and a scale (MAUP) test.

## What is reproduced

From **38,069 geocoded child–provider dyads** and **1,237 participating
providers** (81,055 licensed day slots):

- Observed one-way travel averages **13.43 minutes** against a **5.40-minute**
  capacity-constrained minimum — an excess of **8.03 minutes**, or **59.80%** of
  observed time (95% bootstrap CI **59.18–60.14%**). Only **12.2%** of trips stay
  within the home tract, versus **49.1%** under the minimum.
- The result is robust: pricing work-corridor providers as nearly free leaves
  absolute excess at **7.4–8.2 minutes**; moving from tract to block-group origins
  changes the index by **0.54 pp**.
- Infants face the highest stratum excess (**65.30%**); realized excess is higher
  in **Birmingham (70.41%)** than the rural Black Belt (**54.83%**). Revealed use
  decays exponentially with a **6.5-minute half-life**; **29.7%** of trips exceed
  15 minutes.

Every one of these numbers lives in `outputs/key_numbers.csv` and is traced to its
script by `verification/reproduction-map.csv`.

## Data availability

- **This package ships no data.** The inputs are confidential Alabama DHR
  administrative records (obtained under Agreement A24-0563; privileged and
  confidential pursuant to Ala. Code § 38-2-6) and a commercially licensed
  geocoding product. Neither can be redistributed by the authors.
- **The public inputs are downloaded, not vendored:** Census LODES8 (2023), Census
  TIGER/Line 2020, and an OpenStreetMap Alabama extract for the local OSRM router.
- A reader who obtains the data can reproduce the full pipeline. See
  [`DATA_ACCESS.md`](DATA_ACCESS.md) for how to obtain each input, the expected
  layout, and the object/column contract.

## Quick start

You need **no data** to read and check the package. From the repository root
(or after opening `P03-replication.Rproj`):

```r
source("00_setup.R")                 # checks R, packages, and data status
```

```bash
Rscript verification/verify_reproduction.R   # confirms shipped results match the frozen reference
```

`verify_reproduction.R` reads only shipped files: it checks all 147 registry
values against a frozen copy, prints each headline number beside the paper's
wording, and confirms every figure, table, and builder is present.

To **reproduce** with data in place (see `DATA_ACCESS.md`):

```r
Sys.setenv(P03_DATA_ROOT = "/secure/volume/p03-data")
source("00_setup.R")
# then run scripts/ in order 01-1 … 06-1, and rebuild exhibits/
```

## Requirements

- **R ≥ 4.1** (base pipe `|>`). Results were produced under **R 4.6.0**; see
  `sessioninfo.txt`.
- CRAN packages `sf`, `dplyr`, `data.table`, `tigris`, `lpSolve`, `transport`,
  `future`, `future.apply`, `curl`, `jsonlite`, `digest`, `ggplot2`, `patchwork`,
  `scales`, `leaflet`, `htmlwidgets`, `ragg`, `gt` (versions in `DESCRIPTION`).
- To *re-run* routing: a local **OSRM** server (`osrm-backend`, tested v26.7.3) at
  `http://127.0.0.1:5001`. Reading and checking need neither OSRM nor data.

## Repository structure

```
childcare-excess-commuting-replication/
├── README.md  DATA_ACCESS.md  LICENSE  CITATION.cff  DESCRIPTION  sessioninfo.txt
├── 00_setup.R                 # environment check + helper loader
├── R/                         # 5 shared function files
│   ├── fct_io.R               #   portable paths, privacy-aware I/O, SSOT registries
│   ├── fct_commute.R          #   age/funding recodes, small-cell suppression, PII guard
│   ├── fct_routing.R          #   localhost-only OSRM routing + resumable cache
│   ├── fct_decay.R            #   distance-decay closed forms
│   └── fct_viz.R              #   analysis-figure theme + saver
├── scripts/                   # the 19-step analytic pipeline (00-2 … 06-2) + _run_order.md
├── exhibits/                  # 10 builders for the paper's figures/tables (00_common + 01–09)
├── data/                      # git-ignored; only data/README.md ships (the data contract)
├── outputs/                   # SHIPPED results
│   ├── figures/               #   fig1–6 + graphical abstract (PDF+PNG); OSM figures (PDF)
│   ├── tables/                #   T1–T5 (.tex/.html/.csv) + aggregate analysis CSVs
│   ├── key_numbers.csv        #   147 headline numbers — the single source of truth
│   └── decay_params.csv       #   41 fitted decay parameters
├── provenance/                # 19 metadata CSVs (source manifest, solver/routing logs, privacy audits)
├── verification/              # reproduction-map.csv + verify_reproduction.R + expected/ anchors
└── docs/                      # the replication guide (Quarto → GitHub Pages)
```

## Reproducibility

- **One seed.** Every randomized step uses `P03_SEED = 20260715` (in
  `R/fct_commute.R`); only the bootstrap (3.5) is randomized.
- **Single source of truth.** All headline numbers are in `outputs/key_numbers.csv`;
  every exhibit builder asserts its plotted values against it to 1e-9.
- **Verify.** `Rscript verification/verify_reproduction.R` gates the shipped
  results against the frozen `verification/expected/` copies.
- **One honest seam.** Arithmetic on the frozen analytic objects reproduces the
  paper's numbers exactly (exhibit PNGs regenerate byte-for-byte). A *from-scratch*
  rerun re-routes every trip on your OSM/OSRM build, which shifts the absolute
  minute figures slightly while leaving the findings stable; the frozen-graph
  fingerprints are in `provenance/01_routing_metadata.csv`.

## Citation

If you use this replication package, please cite the paper:

```bibtex
@article{lee2026excess,
  author  = {Lee, JoonHo},
  title   = {How Far Do Subsidized Families Travel to Child Care? Excess Commuting in {Alabama}'s Child Care Subsidy System},
  year    = {2026},
  journal = {arXiv preprint},
  note    = {arXiv preprint (identifier forthcoming)}
}
% TODO(author): add the arXiv identifier and DOI once posted.
```

Cite the original data providers (Alabama DHR; U.S. Census LEHD and TIGER/Line;
OpenStreetMap; Melissa) as described in `DATA_ACCESS.md`. Machine-readable
metadata is in [`CITATION.cff`](CITATION.cff).

## Author

**JoonHo Lee**, Assistant Professor, The University of Alabama — corresponding
author and package maintainer
([jlee296@ua.edu](mailto:jlee296@ua.edu), GitHub
[@joonho112](https://github.com/joonho112), ORCID
[0009-0006-4019-8703](https://orcid.org/0009-0006-4019-8703)).

## License

The **code** is released under the MIT License. Copyright © 2026 JoonHo Lee. See
[`LICENSE`](LICENSE). The **data** are not covered by this license and are
governed by the terms of their original sources (see `DATA_ACCESS.md`).
