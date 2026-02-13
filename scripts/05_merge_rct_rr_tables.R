suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readr)
  library(writexl)
  library(purrr)
})

dir_tables <- "output/tables"
stopifnot(dir.exists(dir_tables))

files <- list.files(
  dir_tables,
  pattern = "^Table_RCT_.*_RR\\.csv$",
  full.names = TRUE,
  recursive = TRUE,
  ignore.case = TRUE
)
files <- files[!grepl("summary", basename(files), ignore.case = TRUE)]

if (length(files) == 0) {
  stop("No Table_RCT_*_RR.csv found under output/tables")
}

dat <- purrr::map_dfr(files, function(fp) {
  x <- readr::read_csv(fp, show_col_types = FALSE)
  x$file <- basename(fp)
  x
})

dat <- dat |>
  mutate(outcome_key = str_match(file, "^Table_RCT_(.*)_RR\\.csv$")[, 2]) |>
  mutate(outcome = case_when(
    outcome_key == "cr_popf_events" ~ "CR-POPF（主结局）",
    outcome_key == "cd_ge3_events" ~ "严重并发症（CD≥III）",
    outcome_key == "reintervention_events" ~ "再介入",
    outcome_key == "reoperation_events" ~ "再手术",
    outcome_key == "mortality_events_30d" ~ "30天死亡",
    outcome_key == "pph_events" ~ "PPH",
    TRUE ~ outcome_key
  )) |>
  mutate(I2_pct = case_when(
    is.na(I2) ~ NA_real_,
    I2 <= 1 ~ 100 * I2,
    TRUE ~ I2
  )) |>
  mutate(cell = sprintf(
    "k=%s; RR=%.2f [%.2f, %.2f]%s",
    k, RR_random, L_random, U_random,
    ifelse(is.na(I2_pct), "", sprintf("; I²=%.1f%%", I2_pct))
  ))

wide <- dat |>
  mutate(comp = recode(comparison,
                       "E2 vs C0" = "E2 vs C0",
                       "E4 vs C0" = "E4 vs C0",
                       .default = comparison)) |>
  select(outcome, comp, cell) |>
  pivot_wider(names_from = comp, values_from = cell)

tab_secondary <- wide |> filter(outcome != "CR-POPF（主结局）")
tab_all <- wide

writexl::write_xlsx(
  list(
    Secondary_only = tab_secondary,
    Primary_plus_secondary = tab_all
  ),
  path = file.path(dir_tables, "Table_RCT_summary_primary_secondary.xlsx")
)

write.csv(tab_secondary,
          file.path(dir_tables, "Table_RCT_secondary_summary.csv"),
          row.names = FALSE)

cat("DONE. Output:\n",
    normalizePath(file.path(dir_tables, "Table_RCT_summary_primary_secondary.xlsx")), "\n",
    normalizePath(file.path(dir_tables, "Table_RCT_secondary_summary.csv")), "\n")

say_thanks <- function() {
  message("感谢努力的自己和一路引领的你！")
  invisible(NULL)
}

.on_analysis_done <- function() say_thanks()
.on_analysis_done()
