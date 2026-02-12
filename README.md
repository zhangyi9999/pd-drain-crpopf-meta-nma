# pd-drain-crpopf-meta-nma

Reproducible R workflow for RCT pairwise meta-analysis and frequentist NMA (CR-POPF outcome, 90-day priority rule).

## 1. Project structure
- `config/analysis_config.R`: all input paths, column names, treatment nodes, 90-day study IDs.
- `R/utils.R`: reusable helpers (robust RoB2 CSV reading, NMA extraction, QC manifest).
- `scripts/`: numbered scripts + `run_all.R` for one-click execution.
- `data/raw/`: put source files here (not tracked by Git).
- `output/`: generated figures, tables, logs.

## 2. Input files (required)
Put the following files under `data/raw/`:
1. `表头干净规则清晰.xlsx`
2. `RoB2_RCT_评估表.csv`

Default column mapping (editable in `config/analysis_config.R`):
- `study_id_fixed`
- `node_code`
- `arm_n`
- `cr_popf_events`

## 3. Reproduce all results
From project root in R/RStudio:
```r
source("scripts/run_all.R")
```

## 4. Main outputs
### Figures
- `output/figures/Figure3_Forest_RCTonly_CRPOPF_90Dpriority.pdf`
- `output/figures/Figure4_NMA_network_RCT_CRPOPF.pdf`
- `output/figures/FigureS1_Forest_RCT_90day_only_CRPOPF.pdf`
- `output/figures/FigureS2_Forest_RCT_exclude_HighRoB_CRPOPF.pdf`

### Tables
- `output/tables/Table2_pairwise_RCT_CRPOPF.csv`
- `output/tables/Table2_NMA_RCT_CRPOPF.csv`
- `output/tables/Table2_CRPOPF_RCT_pairwise_plus_NMA.csv`
- `output/tables/TableS_S1_90day.csv`
- `output/tables/TableS_S2_exHigh.csv`

### QC / reproducibility logs
- `output/logs/sessionInfo.txt`
- `output/logs/manifest.csv` (file hash + size)
- `output/tables/QC_RCT_*.csv`

## 5. Script map
- `01_prepare_pairwise.R`: read/clean arm-level RCT data and build pairwise object.
- `02_main_analysis.R`: Figure3, Figure4, and Table2 (pairwise + NMA).
- `03_sensitivity_analysis.R`: Figure S1/S2 and supplemental tables.
- `04_qc_and_sessioninfo.R`: session info and output manifest.

## 6. Reviewer notes
- Deprecated `meta` arguments were replaced with current API (`subgroup`, `random/common`, `method.random.ci`).
- RoB2 CSV ingestion is encoding-robust (handles malformed/encoding edge cases).
- NMA extraction is robust to `netmeta` object structure differences (`TE.fixed`/`TE.common`, matrix indexing by reference group).

## 7. Data confidentiality
Raw patient-level data are not included. Share only de-identified aggregate arm-level inputs needed for reproducibility.
