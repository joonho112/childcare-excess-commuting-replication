# The `data/` directory

**Nothing in this directory is tracked by git except this file.** The package
ships no data (see [`../DATA_ACCESS.md`](../DATA_ACCESS.md) for why and for how to
obtain the inputs). Everything else under `data/` is created locally when you
place the source inputs or run the pipeline, and is excluded by `.gitignore`.

## What goes here

```
data/
├── README.md          # this file (the only tracked entry)
├── source/            # (you create) the source inputs, if you use the default
│   │                  #   P03_DATA_ROOT; or point P03_DATA_ROOT elsewhere
│   ├── restricted/    #   confidential DHR objects + the legacy validation set
│   ├── curated/       #   01_supply_providers.rds (geocoded provider layer)
│   └── osrm/          #   alabama-latest.osm.pbf + the built .osrm graph
├── analytic/          # (pipeline writes) canonical analytic objects, e.g.
│   │                  #   01_dyads.rds, 01_supply.rds, 03_Tex.rds, …
│   └── …              #   all restricted, row-level; never released
└── interim/           # (pipeline writes) rebuildable caches: the TIGER 2020
                       #   geographies cache, LODES downloads, routing chunks
```

- **`source/`** is where the pipeline *reads* its inputs, if you leave
  `P03_DATA_ROOT` at its default (`data/source/`). You may instead set the
  `P03_DATA_ROOT` environment variable to a directory outside the repository
  (recommended for the restricted files — e.g. an encrypted volume). The exact
  filenames and the object/column contract are in `DATA_ACCESS.md` §2 and §8.
- **`analytic/`** and **`interim/`** are where the pipeline *writes* the derived
  objects (via `save_analytic()` in `R/fct_io.R`). These are restricted, contain
  row-level and linkable information, and must never be committed or shared.

## Why the separation matters

Keeping every row-level and linkable object under this git-ignored tree — and
releasing only the aggregate, disclosure-reviewed products in `outputs/` and
`provenance/` — is the mechanism that lets the code be public while the data stay
confidential. See `../DATA_ACCESS.md` and the privacy notes in the reproducibility
chapter of the guide.
