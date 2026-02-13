suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
  library(meta)
})

source("config/analysis_config.R")
cfg <- analysis_config

if (!file.exists(cfg$path_xlsx)) {
  stop("Missing input file: ", cfg$path_xlsx)
}

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

clean_colnames <- function(nm) {
  nm |>
    tolower() |>
    str_replace_all("[\\s\\(\\)\\[\\]（），,;；]+", "_") |>
    str_replace_all("__+", "_") |>
    str_replace_all("_$", "")
}

to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "N/A", "na", "Na", "UNCLEAR", "unclear", ".", "-", "—")] <- NA
  suppressWarnings(as.numeric(x))
}

filter_ge2arms <- function(dat, study_col = "study") {
  k <- table(dat[[study_col]])
  dat[dat[[study_col]] %in% names(k)[k >= 2], , drop = FALSE]
}

pick_obs_sheet <- function(path_xlsx, candidates) {
  sheets <- readxl::excel_sheets(path_xlsx)
  hit <- sheets[sheets %in% candidates]
  if (length(hit) > 0) return(hit[1])

  hit2 <- sheets[grepl("obs|队列|回顾|前瞻|cohort", sheets, ignore.case = TRUE)]
  if (length(hit2) > 0) return(hit2[1])

  stop("Cannot find OBS sheet. Available sheets: ", paste(sheets, collapse = ", "))
}

sheet_obs <- pick_obs_sheet(cfg$path_xlsx, cfg$sheet_obs_candidates)
obs_raw <- readxl::read_excel(cfg$path_xlsx, sheet = sheet_obs)
names(obs_raw) <- clean_colnames(names(obs_raw))

need_cols <- c(cfg$id_col, cfg$trt_col, cfg$n_col, cfg$obs_event_col)
miss <- setdiff(need_cols, names(obs_raw))
if (length(miss) > 0) {
  stop("OBS sheet missing columns: ", paste(miss, collapse = ", "))
}

obs <- obs_raw |>
  transmute(
    study = trimws(as.character(.data[[cfg$id_col]])),
    treat = trimws(as.character(.data[[cfg$trt_col]])),
    n = to_num(.data[[cfg$n_col]]),
    event = to_num(.data[[cfg$obs_event_col]])
  ) |>
  filter(!is.na(study), !is.na(treat), !is.na(n), !is.na(event))

obs <- filter_ge2arms(obs, "study")

pw <- meta::pairwise(
  treat = treat,
  event = event,
  n = n,
  studlab = study,
  data = obs,
  sm = "RR",
  incr = 0.5,
  allstudies = TRUE
)

pw_target <- pw |>
  filter((treat1 == cfg$obs_target_exp & treat2 == cfg$obs_target_ctl) |
           (treat1 == cfg$obs_target_ctl & treat2 == cfg$obs_target_exp)) |>
  mutate(
    event.e = ifelse(treat1 == cfg$obs_target_exp, event1, event2),
    n.e = ifelse(treat1 == cfg$obs_target_exp, n1, n2),
    event.c = ifelse(treat1 == cfg$obs_target_ctl, event1, event2),
    n.c = ifelse(treat1 == cfg$obs_target_ctl, n1, n2)
  )

if (nrow(pw_target) == 0) {
  stop("No direct comparison found for ", cfg$obs_target_exp, " vs ", cfg$obs_target_ctl)
}

m_obs <- meta::metabin(
  event.e = event.e,
  n.e = n.e,
  event.c = event.c,
  n.c = n.c,
  studlab = studlab,
  data = pw_target,
  sm = "RR",
  method = "Inverse",
  random = TRUE,
  common = TRUE,
  method.tau = "DL",
  incr = 0.5,
  allstudies = TRUE
)

sumtab <- data.frame(
  comparison = paste0(cfg$obs_target_exp, " vs ", cfg$obs_target_ctl),
  k = m_obs$k,
  RR_random = exp(m_obs$TE.random),
  L_random = exp(m_obs$lower.random),
  U_random = exp(m_obs$upper.random),
  I2 = m_obs$I2,
  stringsAsFactors = FALSE
)

write.csv(sumtab,
          file.path("output/tables", paste0("Table_OBS_", cfg$obs_event_col, "_", cfg$obs_target_exp, "_vs_", cfg$obs_target_ctl, "_RR.csv")),
          row.names = FALSE)

n_lines <- nrow(pw_target)
h <- max(6, 3 + 0.55 * n_lines)
w <- 11

pdf_file <- file.path("output/figures", paste0("Forest_OBS_", cfg$obs_event_col, "_", cfg$obs_target_exp, "_vs_", cfg$obs_target_ctl, ".pdf"))
png_file <- file.path("output/figures", paste0("Forest_OBS_", cfg$obs_event_col, "_", cfg$obs_target_exp, "_vs_", cfg$obs_target_ctl, ".png"))

pdf(pdf_file, width = w, height = h, paper = "special", useDingbats = FALSE)
meta::forest(
  m_obs,
  leftcols = c("studlab", "event.e", "n.e", "event.c", "n.c"),
  leftlabs = c("Study", "Events", "Total", "Events", "Total"),
  label.e = cfg$obs_target_exp,
  label.c = cfg$obs_target_ctl,
  xlab = "Risk Ratio (RR)"
)
dev.off()

png(png_file, width = 3200, height = round(3200 * h / w), res = 300)
meta::forest(
  m_obs,
  leftcols = c("studlab", "event.e", "n.e", "event.c", "n.c"),
  leftlabs = c("Study", "Events", "Total", "Events", "Total"),
  label.e = cfg$obs_target_exp,
  label.c = cfg$obs_target_ctl,
  xlab = "Risk Ratio (RR)"
)
dev.off()

cat("DONE:\n", normalizePath(pdf_file), "\n", normalizePath(png_file), "\n")
