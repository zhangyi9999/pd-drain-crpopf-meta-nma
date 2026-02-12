suppressPackageStartupMessages({
  library(meta)
})

source("R/utils.R")
root <- assert_project_root()
cfg <- load_config(root)
ensure_dirs(root)

pw <- readRDS(file.path(root, "data", "derived", "pw_rct.rds"))
pw$studlab <- trimws(as.character(pw$studlab))

# -------- Figure S1: 90-day only --------
ids_90d <- trimws(as.character(cfg$ids_90d))
ids_hit <- intersect(unique(pw$studlab), ids_90d)
if (length(ids_hit) == 0) {
  stop("S1筛选后为空：请检查 config/analysis_config.R 里的 ids_90d")
}

pw_S1 <- pw[pw$studlab %in% ids_hit, ]
pw_S1$comparison <- paste(pw_S1$treat1, "vs", pw_S1$treat2)

m_S1 <- meta::metagen(
  TE,
  seTE,
  studlab = studlab,
  data = pw_S1,
  sm = "RR",
  random = TRUE,
  common = TRUE,
  method.tau = "DL",
  subgroup = comparison
)

pdf(file.path(root, "output", "figures", "FigureS1_Forest_RCT_90day_only_CRPOPF.pdf"), width = 9, height = 6)
meta::forest(
  m_S1,
  overall = FALSE,
  print.subgroup.name = TRUE,
  print.subgroup.labels = TRUE,
  xlab = "Risk Ratio (RR)",
  leftcols = "studlab",
  leftlabs = "Study",
  rightcols = c("effect", "ci"),
  smlab = ""
)
dev.off()

# -------- Figure S2: exclude Overall=High --------
path_rob2 <- file.path(root, cfg$path_rob2)
if (!file.exists(path_rob2)) stop("Missing RoB2 file: ", path_rob2)
rob2 <- read_rob2_safe(path_rob2)

need_cols <- c("study_id_fixed", "Overall")
if (!all(need_cols %in% names(rob2))) {
  stop("RoB2缺少必要列: study_id_fixed, Overall")
}

rob2$study_id_fixed <- trimws(as.character(rob2$study_id_fixed))
rob2$Overall <- tolower(trimws(as.character(rob2$Overall)))
idx_high <- grepl("^high", rob2$Overall)
high_ids <- unique(na.omit(rob2$study_id_fixed[idx_high]))

pw_S2 <- pw[!(pw$studlab %in% high_ids), ]
pw_S2$comparison <- paste(pw_S2$treat1, "vs", pw_S2$treat2)

m_S2 <- meta::metagen(
  TE,
  seTE,
  studlab = studlab,
  data = pw_S2,
  sm = "RR",
  random = TRUE,
  common = TRUE,
  method.tau = "DL",
  subgroup = comparison
)

pdf(file.path(root, "output", "figures", "FigureS2_Forest_RCT_exclude_HighRoB_CRPOPF.pdf"), width = 9, height = 6)
meta::forest(
  m_S2,
  overall = FALSE,
  print.subgroup.name = TRUE,
  print.subgroup.labels = TRUE,
  xlab = "Risk Ratio (RR)",
  leftcols = "studlab",
  leftlabs = "Study",
  rightcols = c("effect", "ci"),
  smlab = ""
)
dev.off()

# -------- Tables / QC --------
tab_S1 <- make_subgroup_table(pw_S1)
tab_S2 <- make_subgroup_table(pw_S2)

write_csv_utf8(tab_S1, file.path(root, "output", "tables", "TableS_S1_90day.csv"))
write_csv_utf8(tab_S2, file.path(root, "output", "tables", "TableS_S2_exHigh.csv"))

capture.output(summary(m_S1), file = file.path(root, "output", "logs", "FigureS1_summary.txt"))
capture.output(summary(m_S2), file = file.path(root, "output", "logs", "FigureS2_summary.txt"))

write_csv_utf8(data.frame(study_id_fixed = sort(unique(pw$studlab))),
               file.path(root, "output", "tables", "QC_RCT_included_studies.csv"))
write_csv_utf8(data.frame(study_id_fixed = sort(unique(pw_S1$studlab))),
               file.path(root, "output", "tables", "QC_RCT_S1_90day_studies.csv"))
write_csv_utf8(data.frame(study_id_fixed = sort(unique(pw_S2$studlab))),
               file.path(root, "output", "tables", "QC_RCT_S2_exHigh_studies.csv"))

write_csv_utf8(data.frame(high_ids = if (length(high_ids) == 0) NA_character_ else high_ids),
               file.path(root, "output", "tables", "QC_RCT_high_risk_studies.csv"))

message("03_sensitivity_analysis completed. Excluded High studies: ", paste(high_ids, collapse = ", "))
