suppressPackageStartupMessages({
  library(dplyr)
  library(meta)
  library(netmeta)
})

source("R/utils.R")
root <- assert_project_root()
cfg <- load_config(root)
ensure_dirs(root)

pw <- readRDS(file.path(root, "data", "derived", "pw_rct.rds"))

# Orient direct pairwise as treatment vs C0
pw2 <- pw %>%
  mutate(
    trt_exp = ifelse(treat1 == cfg$reference_group, treat2, treat1),
    trt_ctl = cfg$reference_group,
    event_exp = ifelse(treat1 == cfg$reference_group, event2, event1),
    n_exp = ifelse(treat1 == cfg$reference_group, n2, n1),
    event_ctl = ifelse(treat1 == cfg$reference_group, event1, event2),
    n_ctl = ifelse(treat1 == cfg$reference_group, n1, n2),
    comp = paste0(trt_exp, " vs ", cfg$reference_group)
  ) %>%
  filter(treat1 == cfg$reference_group | treat2 == cfg$reference_group)

m_pair <- meta::metabin(
  event.e = event_exp,
  n.e = n_exp,
  event.c = event_ctl,
  n.c = n_ctl,
  studlab = studlab,
  data = pw2,
  sm = "RR",
  method = "Inverse",
  random = TRUE,
  common = TRUE,
  method.random.ci = "classic",
  incr = 0.5,
  allstudies = TRUE,
  subgroup = comp,
  print.subgroup.name = FALSE
)

pdf(file.path(root, "output", "figures", "Figure3_Forest_RCTonly_CRPOPF_90Dpriority.pdf"), width = 10, height = 6)
meta::forest(
  m_pair,
  sortvar = TE,
  leftcols = c("studlab", "event.e", "n.e", "event.c", "n.c"),
  leftlabs = c("Study", "Events", "Total", "Events", "Total"),
  label.e = "E*",
  label.c = "C0"
)
dev.off()

subgroups <- pick_first(m_pair, c("subgroup.levels", "bylevs"))
k_w <- pick_first(m_pair, c("k.w"))
te_rw <- pick_first(m_pair, c("TE.random.w"))
lo_rw <- pick_first(m_pair, c("lower.random.w"))
up_rw <- pick_first(m_pair, c("upper.random.w"))
i2_w <- pick_first(m_pair, c("I2.w"))

if (is.null(subgroups)) {
  subgroups <- names(te_rw)
}
extract_sub <- function(x, levels) {
  if (is.null(x)) return(rep(NA_real_, length(levels)))
  if (!is.null(names(x))) return(as.numeric(x[levels]))
  if (length(x) == length(levels)) return(as.numeric(x))
  rep(NA_real_, length(levels))
}
pair_tab <- data.frame(
  Comparison = as.character(subgroups),
  k = extract_sub(k_w, as.character(subgroups)),
  RR_random = exp(extract_sub(te_rw, as.character(subgroups))),
  L_random = exp(extract_sub(lo_rw, as.character(subgroups))),
  U_random = exp(extract_sub(up_rw, as.character(subgroups))),
  I2 = extract_sub(i2_w, as.character(subgroups)),
  row.names = NULL
)
write_csv_utf8(pair_tab, file.path(root, "output", "tables", "Table2_pairwise_RCT_CRPOPF.csv"))

# Main NMA
nma <- netmeta::netmeta(
  TE,
  seTE,
  treat1,
  treat2,
  studlab = studlab,
  data = pw,
  sm = "RR",
  random = TRUE,
  common = TRUE,
  reference.group = cfg$reference_group
)
saveRDS(nma, file.path(root, "data", "derived", "nma_rct.rds"))

pdf(file.path(root, "output", "figures", "Figure4_NMA_network_RCT_CRPOPF.pdf"), width = 9, height = 6)
netmeta::netgraph(
  nma,
  number.of.studies = TRUE,
  thickness = "number.of.studies",
  points = TRUE
)
dev.off()

nma_tab <- extract_nma_vs_ref(nma, ref = cfg$reference_group)
write_csv_utf8(nma_tab, file.path(root, "output", "tables", "Table2_NMA_RCT_CRPOPF.csv"))

nma_tab2 <- transform(nma_tab, Comparison = paste0(Treatment_vs_C0, " vs ", cfg$reference_group))
Table2 <- merge(
  pair_tab,
  nma_tab2[, c("Comparison", "RR_common", "L_common", "U_common", "RR_random", "L_random", "U_random")],
  by = "Comparison",
  all.x = TRUE
)
write_csv_utf8(Table2, file.path(root, "output", "tables", "Table2_CRPOPF_RCT_pairwise_plus_NMA.csv"))

message("02_main_analysis completed.")
