# Run from project root: source("scripts/run_all.R")

scripts <- c(
  "scripts/00_install_packages.R",
  "scripts/01_prepare_pairwise.R",
  "scripts/02_main_analysis.R",
  "scripts/03_sensitivity_analysis.R",
  "scripts/04_qc_and_sessioninfo.R"
)

for (s in scripts) {
  message("Running: ", s)
  source(s)
}

message("All analyses completed. Check output/figures, output/tables, output/logs")
