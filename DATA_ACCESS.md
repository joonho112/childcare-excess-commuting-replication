# Data access

This is the data guide for the replication package of

> **How far do subsidized families travel to child care? Excess commuting in
> Alabama's child care subsidy system.**
> JoonHo Lee (2026). arXiv preprint (identifier forthcoming).
> <!-- TODO(author): replace with the arXiv identifier / DOI once posted. -->

**The short version:** this package ships the code, the paper's figures and
tables, the aggregate result registries, and the provenance metadata — but **no
data**. Every input is obtained separately. The confidential inputs (Alabama DHR
administrative records; a commercial geocoding product) cannot be redistributed
by the authors under the terms that govern them; the public inputs (Census
LODES, TIGER/Line, and an OpenStreetMap road network) you download yourself.
This document says what each input is, how to obtain it, where to place it, and
the exact object/column contract the scripts require.

If you only want to *read* the analysis, you need none of this: the annotated
code, the shipped `outputs/` exhibits, and `outputs/key_numbers.csv` let you
follow and check every reported number without any data. This guide is for
readers who have (or can obtain) the data and want to re-run the pipeline.

---

## 1. What ships, and what does not

| | Ships in this repo | Obtained separately |
|---|---|---|
| **Code** | all of `R/`, `scripts/`, `exhibits/` | — |
| **Results** | the paper's figures/tables, `outputs/key_numbers.csv`, `outputs/decay_params.csv`, `provenance/` | — |
| **Restricted data** | *nothing* | DHR administrative extract (§3); commercial geocoding (§4); curated provider layer (§5) |
| **Public data** | *nothing* | Census LODES8 (§6.1); TIGER/Line 2020 (§6.2); OpenStreetMap + OSRM graph (§6.3, §7) |

Nothing under `data/` is tracked by git except `data/README.md`. The confidential
inputs and every derived, row-level analytic object stay local.

## 2. Where the pipeline expects data

Paths resolve through two roots, set in [`R/fct_io.R`](R/fct_io.R):

- **`P03_CODEBASE_ROOT`** — this repository (holds `scripts/`, `outputs/`,
  `data/`). Defaults to the working directory; run scripts from the repo root.
- **`P03_DATA_ROOT`** — where you assemble the source inputs. Defaults to
  `data/source/` inside the repo; override with the `P03_DATA_ROOT` environment
  variable to point anywhere (e.g. an encrypted external volume for the
  restricted files). It need not exist for the code to load — only to run a step
  that reads a given asset.

Assemble the inputs in this layout (filenames are exactly what the scripts
expect; see the contracts in §8):

```
$P03_DATA_ROOT/
├── restricted/                                   # confidential (§3, §4)
│   ├── linked_clients_programs.rds               #   DHR: linked child–provider dyads (canonical)
│   ├── all_subsidy_households_geocoded.rds        #   DHR: enriched dyads (supplemental)
│   ├── subsidy_clients_geo.rds                    #   DHR: subsidy clients (cross-check)
│   ├── programs_all.rds                           #   DHR: statewide provider registry
│   ├── df_tuscaloosa_with_travel_metrics.rds      #   legacy single-county validation set
│   └── quarterly_licensing_surveys/               #   DHR: quarterly licensing survey workbooks
├── curated/
│   └── 01_supply_providers.rds                    #   geocoded provider-coordinate layer (§5)
├── osrm/
│   ├── alabama-latest.osm.pbf                      #   OpenStreetMap Alabama extract (§6.3)
│   └── alabama-latest.osrm* (sidecar files)        #   built OSRM graph (§7)
└── reference/                                     # optional; not needed to reproduce results
    ├── measure-travel-distances.R
    └── setup_osrm.sh
```

Set the location and check readiness with:

```r
Sys.setenv(P03_DATA_ROOT = "/secure/volume/p03-data")   # or drop files in ./data/source/
source("00_setup.R")     # reports how many of the source assets are present
```

## 3. The restricted DHR administrative data

**What it is.** Statewide child-care licensing and subsidy administrative records
from the **Alabama Department of Human Resources (DHR)**: child-level subsidy
records (child age, home address, and the program where the subsidy is used),
the licensed and license-exempt provider registry (capacity, ages served, hours,
QRIS rating), and quarterly licensing surveys. Home and provider locations were
geocoded (see §4) before analysis; only coordinates and derived fields enter the
pipeline.

**Governance.** These data were obtained under a one-way Data Transfer and Use
Agreement between the Alabama DHR (Provider) and The University of Alabama
(Recipient), **Agreement A24-0563**, for the project "Building Data and Research
Capacity to Improve Child Care Access in Alabama" (ACF grant 90YE0348). The data
are **privileged and confidential pursuant to Ala. Code § 38-2-6** and may not be
disclosed, released, sold, or otherwise provided to any third party without DHR's
prior written consent. **The authors therefore cannot share these data**, and
this package never contains them.

**How to obtain access.** There is no public download. A researcher seeking to
reproduce the analysis must establish their **own** data-use agreement with the
Alabama Department of Human Resources; access is at DHR's discretion and subject
to Alabama law. Inquiries about the administrative data go to the Alabama DHR
Office of Child Care (Child Care Services Division). Questions about *which*
fields and derivations the pipeline needs — so you can request a matching extract
— can go to the corresponding author (§11); the required fields are listed in §8.

## 4. The commercial geocoding data

Home and provider addresses were geocoded with a **commercial geocoding and
address-verification product (Melissa; melissa.com)**, licensed for this project.
The geocodes are embedded in the DHR-derived objects above (as the home/provider
latitude–longitude columns) and are covered by both the DHR agreement and the
vendor's license; they are **not redistributable**. A reader reproducing the
geocoding step would license the equivalent product from the vendor (or use
another geocoder and accept coordinate differences). The vendor's source Census
codes were used only for quality assurance, never as join keys.

## 5. The curated provider-coordinate layer

`curated/01_supply_providers.rds` is the statewide geocoded licensed-provider
layer (roughly 2,164 providers with routable coordinates), carried over from the
companion **P01** accessibility pipeline. It is derived from the DHR provider
registry (`programs_all.rds`) plus geocoding, so it is restricted on the same
terms. If you are reproducing P03 from a DHR extract, you can build the
equivalent layer by geocoding the provider registry; the pipeline needs provider
identifiers and projected coordinates (EPSG:26930) — see §8.

## 6. The public data

These three sources are freely available and are **not** in this repository (to
keep it small and to avoid pinning stale copies); the scripts fetch or expect
them as described.

### 6.1 LEHD LODES8 workplace-commuting flows (2023)

Used for the work-corridor sensitivity (Step 3.3). `scripts/01-5_prepare_lodes_master.R`
downloads the Alabama origin–destination main file and the Florida/Georgia/
Mississippi/Tennessee auxiliary files for residents commuting across state lines.
The URL is built in `R/fct_io.R` (`P03_LODES_OD_URL`), defaulting to LODES8,
`JT00` (all jobs), year 2023:

- `https://lehd.ces.census.gov/data/lodes/LODES8/al/od/al_od_main_JT00_2023.csv.gz`
- plus the `fl`, `ga`, `ms`, `tn` `*_od_aux_JT00_2023.csv.gz` files.

Change the year with the `P03_LODES_YEAR` environment variable. Each file's
SHA-256 is recorded to `provenance/01_lodes_metadata.csv` on ingest.

### 6.2 Census TIGER/Line 2020 geographies

Tract and block-group boundaries (the counterfactual origins) are downloaded via
the **`tigris`** R package with `options(tigris_use_cache = TRUE)`; no manual step
is needed beyond an internet connection on first run. The pipeline pins the 2020
vintage. The downloaded geometries are cached to
`data/interim/01_tiger2020_geographies.rds`.

### 6.3 OpenStreetMap road network + OSRM

All routed travel times come from a **local OSRM server** built from an
OpenStreetMap extract of Alabama, so that no restricted coordinate ever leaves
the local machine (`assert_local_osrm()` refuses any non-localhost endpoint).
Obtain a current Alabama `.osm.pbf` extract (e.g. from Geofabrik,
`https://download.geofabrik.de/north-america/us/alabama.html`) and place it at
`osrm/alabama-latest.osm.pbf`. Routed times depend on the OSM vintage and OSRM
version, so a different extract will shift travel times slightly from the paper's
frozen graph; the graph's MD5 and SHA-256 are recorded to
`provenance/01_routing_metadata.csv`.

## 7. Building the OSRM routing graph

The pipeline queries OSRM at `http://127.0.0.1:5001` (override with
`P03_OSRM_URL`). Build and serve the graph from your `.osm.pbf` with the standard
`osrm-backend` toolchain (tested with OSRM v26.7.3, car profile, multi-level
Dijkstra). Using Docker:

```sh
cd "$P03_DATA_ROOT/osrm"
PBF=alabama-latest.osm.pbf
docker run -t -v "$PWD:/data" ghcr.io/project-osrm/osrm-backend osrm-extract -p /opt/car.lua "/data/$PBF"
docker run -t -v "$PWD:/data" ghcr.io/project-osrm/osrm-backend osrm-partition "/data/${PBF%.osm.pbf}.osrm"
docker run -t -v "$PWD:/data" ghcr.io/project-osrm/osrm-backend osrm-customize "/data/${PBF%.osm.pbf}.osrm"
docker run -t -i -p 5001:5000 -v "$PWD:/data" ghcr.io/project-osrm/osrm-backend osrm-routed --algorithm mld "/data/${PBF%.osm.pbf}.osrm"
```

`assert_local_osrm()` health-checks the server before any restricted coordinate
is routed; if the check fails the routing step stops.

## 8. Object and column contracts

The scripts validate their inputs and stop on a missing field, so an extract must
match these shapes. Column *names* below are structural (they appear in the
shipped code) and are not confidential; the *values* are.

**`restricted/linked_clients_programs.rds`** — the canonical dyad source. A
`readRDS()` returns either a data frame or a list with a `$data` data frame (the
pipeline unwraps `$data`). It must contain, per child–provider dyad, at least
these columns (consumed in `scripts/01-1_prepare_dyads.R`):

| Column | Meaning |
|---|---|
| `hh_latitude`, `hh_longitude` | child home coordinates (WGS84 / EPSG:4326) |
| `latitude`, `longitude` | attended-provider coordinates (WGS84) |
| `child_age` | child age in years (drives the four age bands) |
| `funding_type` | subsidy funding category (recoded to six groups) |
| `provider_id`, `facility_id` | provider / facility identifiers |
| `facility_type`, `facility_tier` | facility category and QRIS star tier |
| `copay_weekly` | weekly family copayment |
| `county`, `county.program`, `region` | home county, provider county, DHR region |
| `hh_census_tract`, `hh_census_block` | source home tract / block (QA cross-check) |
| `census_tract` | source provider tract (QA cross-check) |
| `day_capacity`, `day_age_range` | linked licensed day capacity and age range |

The pipeline expects the canonical file to hold **41,101** dyads and to retain
**38,069** after keeping complete, finite coordinates inside the 2020 Alabama
boundary (a hard gate in Step 1.1).

**`restricted/programs_all.rds`** — the statewide provider registry (~2,167
facilities). `scripts/01-2_prepare_supply.R` reads provider identifiers, facility
type, licensed day capacity, age-eligibility, QRIS tier, and coordinates.

**`curated/01_supply_providers.rds`** — the geocoded provider layer (~2,164
routable providers) with provider identifiers and projected coordinates
(EPSG:26930), used as the destination set and as a coordinate cross-check.

**`restricted/df_tuscaloosa_with_travel_metrics.rds`** — the legacy single-county
travel calculation used only for the concordance check in Step 6.1 (aggregate
comparison; ~1,323 rows).

**`restricted/subsidy_clients_geo.rds`, `all_subsidy_households_geocoded.rds`,
`quarterly_licensing_surveys/`** — supplemental DHR objects used by the Step 0
source audit and the capacity cross-checks; not required to reproduce the
headline results.

## 9. Reproducing, once the data are in place

From the repository root (see [`scripts/_run_order.md`](scripts/_run_order.md) for
the full manifest and per-step gates):

```r
Sys.setenv(P03_DATA_ROOT = "/secure/volume/p03-data")
source("00_setup.R")                              # checks R, packages, data presence
# then, in a clean R session, run scripts/ in order 00-2 -> 06-2, e.g.
#   Rscript scripts/01-1_prepare_dyads.R
#   ...
#   Rscript scripts/06-2_validate_manuscript.R
# finally rebuild the paper's figures/tables:
#   Rscript exhibits/01_fig1_setting.R   ... through 09_referee_sensitivities.R
```

Each script re-derives its slice of `outputs/key_numbers.csv` (with
`overwrite = TRUE`), and the exhibit builders assert every plotted value against
that registry (tolerance 1e-9), so a drift anywhere surfaces immediately. To
compare a full rerun against the shipped numbers, first freeze the shipped
registry, then diff after the run:

```sh
cp outputs/key_numbers.csv verification/expected/key_numbers.csv   # frozen reference (already shipped)
Rscript verification/verify_reproduction.R                         # checks the map against the registry
```

Because routed travel times depend on the OSM/OSRM vintage (§6.3), a rerun on a
different road network reproduces the *structure* and the LP/bootstrap logic
exactly but may shift the absolute minute figures slightly; the frozen-graph
fingerprints in `provenance/01_routing_metadata.csv` document the network the
paper used.

## 10. Citing the data sources

Cite the original data providers, not this package:

- **Alabama Department of Human Resources**, Child Care Subsidy Program and
  child-care licensing administrative records (accessed under Agreement A24-0563).
- **U.S. Census Bureau**, LEHD Origin–Destination Employment Statistics (LODES8),
  2023; and TIGER/Line Shapefiles, 2020.
- **OpenStreetMap contributors**, Alabama extract (© OpenStreetMap, ODbL).
- **Melissa** (melissa.com), geocoding and address-verification services.

Per the DHR agreement, the Alabama Department of Human Resources is acknowledged
as the source of the administrative data. Redistribution of the restricted or
derived data is governed by the terms of the original sources, not by this
package's MIT license (which covers only the code).

## 11. Questions

Questions about this package or its reproduction go to **JoonHo Lee**
([jlee296@ua.edu](mailto:jlee296@ua.edu)). Questions about access to the Alabama
DHR administrative data go to the Alabama Department of Human Resources; the
authors cannot grant access or share the data.
