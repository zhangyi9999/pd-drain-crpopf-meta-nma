analysis_config <- list(
  path_xlsx = "data/raw/表头干净规则清晰.xlsx",
  sheet_rct = "RCT",
  sheet_obs_candidates = c("回顾性研究", "前瞻性队列", "OBS", "obs"),

  id_col = "study_id_fixed",
  trt_col = "node_code",
  n_col = "arm_n",
  ref_trt = "C0",

  obs_event_col = "cr_popf_events",
  obs_target_exp = "E4",
  obs_target_ctl = "C0"
)
