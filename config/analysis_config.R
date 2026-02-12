analysis_config <- list(
  path_xlsx = "data/raw/表头干净规则清晰.xlsx",
  sheet_rct = "RCT",
  path_rob2 = "data/raw/RoB2_RCT_评估表.csv",

  id_col = "study_id_fixed",
  trt_col = "node_code",
  n_col = "arm_n",
  event_col = "cr_popf_events",

  treatment_keep = c("C0", "E1", "E2", "E3", "E4"),
  reference_group = "C0",

  ids_90d = c(
    "NCT03055676",
    "PMID:32410161",
    "Dai_2020_JPancreatol_10.1097-JP9.0000000000000049"
  )
)
