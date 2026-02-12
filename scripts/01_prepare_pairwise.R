suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(meta)
})

source("R/utils.R")
root <- assert_project_root()
cfg <- load_config(root)
ensure_dirs(root)

path_xlsx <- file.path(root, cfg$path_xlsx)
if (!file.exists(path_xlsx)) {
  stop("Missing input file: ", path_xlsx)
}

rct_raw <- readxl::read_excel(path_xlsx, sheet = cfg$sheet_rct)
need_cols <- c(cfg$id_col, cfg$trt_col, cfg$n_col, cfg$event_col)
miss <- setdiff(need_cols, names(rct_raw))
if (length(miss) > 0) {
  stop("RCT sheet missing columns: ", paste(miss, collapse = ", "))
}

rct <- rct_raw[, need_cols] %>%
  setNames(c("study", "treat", "n", "event")) %>%
  mutate(
    study = trimws(as.character(study)),
    treat = trimws(as.character(treat)),
    n = as.integer(n),
    event = as.integer(event)
  ) %>%
  filter(!is.na(study), !is.na(treat), !is.na(n), !is.na(event)) %>%
  filter(treat %in% cfg$treatment_keep)

k <- table(rct$study)
rct <- rct[rct$study %in% names(k)[k >= 2], ]

pw <- meta::pairwise(
  treat = treat,
  event = event,
  n = n,
  studlab = study,
  data = rct,
  sm = "RR",
  incr = 0.5,
  allstudies = TRUE
)
pw$comparison <- paste(pw$treat1, "vs", pw$treat2)
pw$studlab <- trimws(as.character(pw$studlab))

saveRDS(rct, file.path(root, "data", "derived", "rct_clean.rds"))
saveRDS(pw, file.path(root, "data", "derived", "pw_rct.rds"))

write_csv_utf8(data.frame(study_id_fixed = sort(unique(pw$studlab))),
               file.path(root, "output", "tables", "QC_RCT_included_studies.csv"))

message("01_prepare_pairwise completed. Studies: ", length(unique(pw$studlab)))
