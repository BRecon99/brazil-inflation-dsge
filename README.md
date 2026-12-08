# Brazil 1964–1980 Inflation DSGE

Paper I: the oil shocks, persistent Brazilian inflation, external financing, fiscal policy and monetary accommodation in a small-open-economy DSGE framework.

## Status

The first empirical calibration checkpoint is commit [57534b7](https://github.com/BRecon99/brazil-inflation-dsge/commit/57534b751aa3e2fbf0a4bc6753a74042256da769): 42 selected research candidates, seven deferred registry rows and nine documented shock-scale candidates. These are **not** final structural estimates. The baseline Dynare file is frozen while the empirical audit proceeds.

## Repository layout

- `R/`: database builders, calibration scripts, the registry consolidator (99), and the pipeline runner.
- `data/raw/`: primary data and frozen historical snapshots; do not hand-edit observations.
- `data/processed/`: reproducible transformations.
- `docs/`: parameter registry, data dictionary, methodology, and audit notes.
- `output/`: estimates, figures, fiscal diagnostics, and Dynare candidate text files; no second outputs directory.
- `dynare/baseline/`: frozen model; do not overwrite during empirical review.
- `paper/`: manuscript and theoretical materials.

## Reproduce the calibration

Open the RStudio project from the repository root. First read [the reproducibility and source-access notes](docs/repository_reproducibility.md). A raw IGPC input is not distributed by Git and must be supplied separately; the committed processed series is not a substitute for reconstructing the raw-to-processed chain.

Install required R packages, including readxl, and jsonlite if using optional API retrieval. Then run:

```r
source("R/run_all.R")
```

The runner executes Script 00, Scripts 01–14a and their database builders in dependency order, with 013a following 013, and Script 99 last. The expanded runner has not yet been executed end-to-end on a fresh clone; its validation is part of the audit. Existing candidate tables remain the frozen evidence from the first pass.

Only Script 99 writes `docs/parameter_registry.csv`. Retain original baseline values, distinguish estimated, calibrated, derived and scenario-based quantities, and record uncertainty, data units, frequency and source. Do not manually edit generated result files.

## Research sequence

1. Repository organization and reproducibility.
2. Script-by-script empirical and econometric audit.
3. Validated corrections and updated evidence.
4. Structural model, accounting and wage-indexation review.
5. Dynare implementation, historical simulations and counterfactuals.

See [repository audit](docs/repository_reproducibility.md) for the scope and limitations of the organization changes.
