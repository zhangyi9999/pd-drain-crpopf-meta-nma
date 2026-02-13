# pd-drain-crpopf-meta-nma

R scripts for PD drain strategy meta-analysis, organized from your latest working console workflow.

## Project layout
- `config/analysis_config.R`: input path, sheet names, key columns, reference treatment.
- `scripts/00_install_packages.R`: package check/install.
- `scripts/01_obs_crpopf_e4_vs_c0_forest.R`: OBS direct comparison (`E4 vs C0`) for `cr_popf_events`, with forest plot export.
- `scripts/04_secondary_outcomes_RCT_auto.R`: batch RCT secondary outcomes (`E* vs C0`, direct comparisons only), output figures + tables + QC.
- `scripts/05_merge_rct_rr_tables.R`: merge `Table_RCT_*_RR.csv` into summary Excel/CSV.
- `scripts/run_all.R`: one-click runner.

## Input file
Put your workbook at:
- `data/raw/表头干净规则清晰.xlsx`

Default required columns in RCT sheet:
- `study_id_fixed`
- `node_code`
- `arm_n`
- outcome columns such as `*_events`, optional `*_mean` + `*_sd`

## Run
From repo root in R/RStudio:
```r
source("scripts/run_all.R")
```

## Main outputs
- Forest figures: `output/figures/*.pdf`, `output/figures/*.png`
- Outcome tables: `output/tables/Table_RCT_*_RR.csv`, `output/tables/Table_RCT_*_MD.csv`
- QC: `output/tables/QC_RCT_secondary_outcomes.csv`
- Summary tables:
  - `output/tables/Table_RCT_summary_primary_secondary.xlsx`
  - `output/tables/Table_RCT_secondary_summary.csv`

## Notes
- `run_all.R` continues even if one script fails, and prints the failure reason.
- OBS script auto-detects cohort/OBS sheets by common keywords.
