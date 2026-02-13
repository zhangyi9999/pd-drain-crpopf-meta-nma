suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
  library(meta)
})

source("config/analysis_config.R")
cfg <- analysis_config

path_xlsx <- cfg$path_xlsx
stopifnot(file.exists(path_xlsx))

ref_trt <- cfg$ref_trt

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

pick_rct_sheet <- function(path_xlsx, preferred = "RCT") {
  sheets <- excel_sheets(path_xlsx)
  if (preferred %in% sheets) return(preferred)

  hit <- sheets[grepl("rct|随机|trial", sheets, ignore.case = TRUE)]
  if (length(hit) >= 1) return(hit[1])

  stop("Cannot find RCT sheet. Available sheets: ", paste(sheets, collapse = ", "))
}

sheet_rct <- pick_rct_sheet(path_xlsx, cfg$sheet_rct)
cat("Using RCT sheet:", sheet_rct, "\n")

clean_colnames <- function(nm) {
  nm |>
    tolower() |>
    str_replace_all("[\\s\\(\\)\\[\\]（），,;；]+", "_") |>
    str_replace_all("__+", "_") |>
    str_replace_all("_$", "")
}

to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "N/A", "na", "UNCLEAR", "unclear", ".", "-", "—")] <- NA
  suppressWarnings(as.numeric(x))
}

filter_ge2arms <- function(dat, study_col = "study") {
  k <- table(dat[[study_col]])
  dat[dat[[study_col]] %in% names(k)[k >= 2], , drop = FALSE]
}

standardize_vs_c0_bin <- function(pw, ref_trt) {
  pw |>
    filter(treat1 == ref_trt | treat2 == ref_trt) |>
    mutate(
      trt_exp = ifelse(treat1 == ref_trt, treat2, treat1),
      trt_ctl = ref_trt,
      event_exp = ifelse(treat1 == ref_trt, event2, event1),
      n_exp = ifelse(treat1 == ref_trt, n2, n1),
      event_ctl = ifelse(treat1 == ref_trt, event1, event2),
      n_ctl = ifelse(treat1 == ref_trt, n1, n2),
      comp = paste0(trt_exp, " vs ", ref_trt)
    ) |>
    filter(trt_exp != ref_trt)
}

standardize_vs_c0_cont <- function(pw, ref_trt) {
  pw |>
    filter(treat1 == ref_trt | treat2 == ref_trt) |>
    mutate(
      trt_exp = ifelse(treat1 == ref_trt, treat2, treat1),
      trt_ctl = ref_trt,
      mean_exp = ifelse(treat1 == ref_trt, mean2, mean1),
      sd_exp = ifelse(treat1 == ref_trt, sd2, sd1),
      n_exp = ifelse(treat1 == ref_trt, n2, n1),
      mean_ctl = ifelse(treat1 == ref_trt, mean1, mean2),
      sd_ctl = ifelse(treat1 == ref_trt, sd1, sd2),
      n_ctl = ifelse(treat1 == ref_trt, n1, n2),
      comp = paste0(trt_exp, " vs ", ref_trt)
    ) |>
    filter(trt_exp != ref_trt)
}

save_forest <- function(m, file_stub, width = 11, height = 7,
                        leftcols = NULL, leftlabs = NULL, xlab = NULL, smlab = "") {
  pdf_file <- file.path("output/figures", paste0(file_stub, ".pdf"))
  png_file <- file.path("output/figures", paste0(file_stub, ".png"))

  pdf(pdf_file, width = width, height = height, paper = "special", useDingbats = FALSE)
  meta::forest(
    m,
    overall = FALSE,
    print.byvar = TRUE,
    leftcols = leftcols,
    leftlabs = leftlabs,
    xlab = xlab,
    smlab = smlab
  )
  dev.off()

  png(png_file, width = width * 300, height = height * 300, res = 300)
  meta::forest(
    m,
    overall = FALSE,
    print.byvar = TRUE,
    leftcols = leftcols,
    leftlabs = leftlabs,
    xlab = xlab,
    smlab = smlab
  )
  dev.off()

  cat("Saved:\n", normalizePath(pdf_file), "\n", normalizePath(png_file), "\n\n")
}

rct_raw <- readxl::read_excel(path_xlsx, sheet = sheet_rct)
names(rct_raw) <- clean_colnames(names(rct_raw))

id_col <- cfg$id_col
trt_col <- cfg$trt_col
n_col <- cfg$n_col

miss_core <- setdiff(c(id_col, trt_col, n_col), names(rct_raw))
if (length(miss_core) > 0) {
  stop("RCT sheet missing core columns: ", paste(miss_core, collapse = ", "))
}

rct_raw[[id_col]] <- trimws(as.character(rct_raw[[id_col]]))
rct_raw[[trt_col]] <- trimws(as.character(rct_raw[[trt_col]]))
rct_raw[[n_col]] <- to_num(rct_raw[[n_col]])

bin_outcomes <- names(rct_raw)[str_detect(names(rct_raw), "events")]

mean_cols <- names(rct_raw)[str_detect(names(rct_raw), "_mean$")]
cont_prefix <- str_replace(mean_cols, "_mean$", "")
cont_prefix <- cont_prefix[paste0(cont_prefix, "_sd") %in% names(rct_raw)]

cat("Binary outcomes (events):\n")
print(bin_outcomes)
cat("\nContinuous outcome prefixes (_mean + _sd):\n")
print(cont_prefix)

qc_rows <- list()

for (out in bin_outcomes) {
  dat <- rct_raw |>
    transmute(
      study = .data[[id_col]],
      treat = .data[[trt_col]],
      n = .data[[n_col]],
      event = to_num(.data[[out]])
    ) |>
    filter(!is.na(study), !is.na(treat), !is.na(n), !is.na(event))

  dat <- filter_ge2arms(dat, "study")

  if (nrow(dat) == 0) {
    qc_rows[[length(qc_rows) + 1]] <- data.frame(
      outcome = out,
      type = "binary",
      runnable = FALSE,
      reason = "no valid rows or <2 arms/study"
    )
    next
  }

  pw <- try(meta::pairwise(
    treat = treat,
    event = event,
    n = n,
    studlab = study,
    data = dat,
    sm = "RR",
    incr = 0.5,
    allstudies = TRUE
  ), silent = TRUE)

  if (inherits(pw, "try-error") || nrow(pw) == 0) {
    qc_rows[[length(qc_rows) + 1]] <- data.frame(
      outcome = out,
      type = "binary",
      runnable = FALSE,
      reason = "pairwise failed/empty"
    )
    next
  }

  pw2 <- standardize_vs_c0_bin(pw, ref_trt)
  if (nrow(pw2) == 0) {
    qc_rows[[length(qc_rows) + 1]] <- data.frame(
      outcome = out,
      type = "binary",
      runnable = FALSE,
      reason = paste0("no direct comparisons vs ", ref_trt)
    )
    next
  }

  m <- meta::metabin(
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
    method.tau = "DL",
    incr = 0.5,
    allstudies = TRUE,
    subgroup = comp
  )

  sumtab <- data.frame(
    comparison = m$bylevs,
    k = m$k.w,
    RR_random = exp(m$TE.random.w),
    L_random = exp(m$lower.random.w),
    U_random = exp(m$upper.random.w),
    I2 = m$I2.w,
    stringsAsFactors = FALSE
  )

  out_csv <- file.path("output/tables", paste0("Table_RCT_", out, "_RR.csv"))
  write.csv(sumtab, out_csv, row.names = FALSE)

  n_lines <- nrow(pw2)
  h <- max(6, 3 + 0.55 * n_lines)

  save_forest(
    m,
    file_stub = paste0("Forest_RCT_", out, "_RR"),
    width = 11,
    height = h,
    leftcols = c("studlab", "event.e", "n.e", "event.c", "n.c"),
    leftlabs = c("Study", "Events", "Total", "Events", "Total"),
    xlab = "Risk Ratio (RR)",
    smlab = ""
  )

  qc_rows[[length(qc_rows) + 1]] <- data.frame(
    outcome = out,
    type = "binary",
    runnable = TRUE,
    reason = "OK"
  )
}

for (pref in cont_prefix) {
  mean_col <- paste0(pref, "_mean")
  sd_col <- paste0(pref, "_sd")

  dat <- rct_raw |>
    transmute(
      study = .data[[id_col]],
      treat = .data[[trt_col]],
      n = .data[[n_col]],
      mean = to_num(.data[[mean_col]]),
      sd = to_num(.data[[sd_col]])
    ) |>
    filter(!is.na(study), !is.na(treat), !is.na(n), !is.na(mean), !is.na(sd))

  dat <- filter_ge2arms(dat, "study")

  if (nrow(dat) == 0) {
    qc_rows[[length(qc_rows) + 1]] <- data.frame(
      outcome = pref,
      type = "continuous",
      runnable = FALSE,
      reason = "no valid rows or <2 arms/study (need mean+sd)"
    )
    next
  }

  pw <- try(meta::pairwise(
    treat = treat,
    mean = mean,
    sd = sd,
    n = n,
    studlab = study,
    data = dat,
    sm = "MD"
  ), silent = TRUE)

  if (inherits(pw, "try-error") || nrow(pw) == 0) {
    qc_rows[[length(qc_rows) + 1]] <- data.frame(
      outcome = pref,
      type = "continuous",
      runnable = FALSE,
      reason = "pairwise failed/empty"
    )
    next
  }

  pw2 <- standardize_vs_c0_cont(pw, ref_trt)
  if (nrow(pw2) == 0) {
    qc_rows[[length(qc_rows) + 1]] <- data.frame(
      outcome = pref,
      type = "continuous",
      runnable = FALSE,
      reason = paste0("no direct comparisons vs ", ref_trt)
    )
    next
  }

  m <- meta::metacont(
    n.e = n_exp,
    mean.e = mean_exp,
    sd.e = sd_exp,
    n.c = n_ctl,
    mean.c = mean_ctl,
    sd.c = sd_ctl,
    studlab = studlab,
    data = pw2,
    sm = "MD",
    method.tau = "DL",
    random = TRUE,
    common = TRUE,
    subgroup = comp
  )

  sumtab <- data.frame(
    comparison = m$bylevs,
    k = m$k.w,
    MD_random = m$TE.random.w,
    L_random = m$lower.random.w,
    U_random = m$upper.random.w,
    I2 = m$I2.w,
    stringsAsFactors = FALSE
  )

  out_csv <- file.path("output/tables", paste0("Table_RCT_", pref, "_MD.csv"))
  write.csv(sumtab, out_csv, row.names = FALSE)

  n_lines <- nrow(pw2)
  h <- max(6, 3 + 0.55 * n_lines)

  save_forest(
    m,
    file_stub = paste0("Forest_RCT_", pref, "_MD"),
    width = 11,
    height = h,
    leftcols = c("studlab", "n.e", "mean.e", "sd.e", "n.c", "mean.c", "sd.c"),
    leftlabs = c("Study", "N", "Mean", "SD", "N", "Mean", "SD"),
    xlab = paste0(pref, " (Mean Difference)"),
    smlab = ""
  )

  qc_rows[[length(qc_rows) + 1]] <- data.frame(
    outcome = pref,
    type = "continuous",
    runnable = TRUE,
    reason = "OK"
  )
}

qc <- bind_rows(qc_rows)
write.csv(qc, file.path("output/tables", "QC_RCT_secondary_outcomes.csv"), row.names = FALSE)

cat("\nDONE.\n- QC: output/tables/QC_RCT_secondary_outcomes.csv\n- Figures: output/figures/\n- Tables: output/tables/\n")
