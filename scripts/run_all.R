# Run from project root: source("scripts/run_all.R")

scripts <- c(
  "scripts/00_install_packages.R",
  "scripts/01_obs_crpopf_e4_vs_c0_forest.R",
  "scripts/04_secondary_outcomes_RCT_auto.R",
  "scripts/05_merge_rct_rr_tables.R"
)

for (s in scripts) {
  message("Running: ", s)
  tryCatch(
    source(s),
    error = function(e) {
      message("Script failed: ", s)
      message("Reason: ", conditionMessage(e))
    }
  )
}

message("All scripts finished. Check output/figures and output/tables")
