assert_project_root <- function() {
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  required <- c("scripts", "config", "R")
  miss <- required[!file.exists(file.path(root, required))]
  if (length(miss) > 0) {
    stop("Please set working directory to project root. Missing: ", paste(miss, collapse = ", "))
  }
  root
}

load_config <- function(root) {
  source(file.path(root, "config", "analysis_config.R"), local = TRUE)
  if (!exists("analysis_config")) stop("analysis_config not found")
  analysis_config
}

ensure_dirs <- function(root) {
  dirs <- c(
    file.path(root, "data", "derived"),
    file.path(root, "output", "figures"),
    file.path(root, "output", "tables"),
    file.path(root, "output", "logs")
  )
  for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

write_csv_utf8 <- function(x, path) {
  utils::write.csv(x, file = path, row.names = FALSE, fileEncoding = "UTF-8")
}

pick_first <- function(obj, candidates) {
  for (nm in candidates) {
    if (!is.null(obj[[nm]])) return(obj[[nm]])
  }
  NULL
}

read_rob2_safe <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(lines) <= 1) {
    lines <- readLines(path, warn = FALSE)
  }
  x <- try(utils::read.csv(text = lines, stringsAsFactors = FALSE, check.names = FALSE), silent = TRUE)
  if (!inherits(x, "try-error") && nrow(x) >= 1) return(x)

  for (enc in c("UTF-8-BOM", "UTF-8", "GBK", "")) {
    x2 <- try(utils::read.csv(path, fileEncoding = enc, stringsAsFactors = FALSE, check.names = FALSE), silent = TRUE)
    if (!inherits(x2, "try-error") && nrow(x2) >= 1) return(x2)
  }
  stop("Failed to read RoB2 CSV: ", path)
}

extract_nma_vs_ref <- function(nma, ref = "C0") {
  TE_common <- pick_first(nma, c("TE.fixed", "TE.common"))
  lower_common <- pick_first(nma, c("lower.fixed", "lower.common"))
  upper_common <- pick_first(nma, c("upper.fixed", "upper.common"))

  TE_random <- pick_first(nma, c("TE.random"))
  lower_random <- pick_first(nma, c("lower.random"))
  upper_random <- pick_first(nma, c("upper.random"))

  if (is.null(TE_common) || is.null(TE_random)) {
    stop("Cannot find TE.fixed/TE.common or TE.random in nma object")
  }
  trts <- rownames(TE_common)
  if (is.null(trts) || !(ref %in% trts)) {
    stop("Reference group not found in NMA matrices: ", ref)
  }
  others <- setdiff(trts, ref)

  data.frame(
    Treatment_vs_C0 = others,
    RR_common = exp(TE_common[others, ref, drop = TRUE]),
    L_common = exp(lower_common[others, ref, drop = TRUE]),
    U_common = exp(upper_common[others, ref, drop = TRUE]),
    RR_random = exp(TE_random[others, ref, drop = TRUE]),
    L_random = exp(lower_random[others, ref, drop = TRUE]),
    U_random = exp(upper_random[others, ref, drop = TRUE]),
    row.names = NULL
  )
}

one_meta_by_comparison <- function(dat) {
  m <- meta::metagen(
    TE, seTE,
    studlab = studlab,
    data = dat,
    sm = "RR",
    random = TRUE,
    common = TRUE,
    method.tau = "DL"
  )
  data.frame(
    k = pick_first(m, c("k", "k.all")),
    RR_common = exp(pick_first(m, c("TE.common", "TE.fixed", "TE.common.w"))),
    L_common = exp(pick_first(m, c("lower.common", "lower.fixed", "lower.common.w"))),
    U_common = exp(pick_first(m, c("upper.common", "upper.fixed", "upper.common.w"))),
    RR_random = exp(pick_first(m, c("TE.random", "TE.random.w"))),
    L_random = exp(pick_first(m, c("lower.random", "lower.random.w"))),
    U_random = exp(pick_first(m, c("upper.random", "upper.random.w"))),
    I2 = pick_first(m, c("I2", "I2.w")),
    tau2 = pick_first(m, c("tau2", "tau2.w")),
    stringsAsFactors = FALSE
  )
}

make_subgroup_table <- function(pw_dat) {
  pw_dat$comparison <- paste(pw_dat$treat1, "vs", pw_dat$treat2)
  cmps <- sort(unique(pw_dat$comparison))
  out <- do.call(rbind, lapply(cmps, function(cmp) {
    dat <- pw_dat[pw_dat$comparison == cmp, ]
    cbind(comparison = cmp, one_meta_by_comparison(dat))
  }))
  rownames(out) <- NULL
  out
}

write_manifest <- function(root) {
  files <- list.files(file.path(root, "output"), recursive = TRUE, full.names = TRUE)
  files <- files[file.info(files)$isdir == FALSE]
  abs_root <- normalizePath(root, winslash = "/")
  abs_files <- normalizePath(files, winslash = "/")
  rel <- substring(abs_files, nchar(abs_root) + 2)
  md5 <- unname(tools::md5sum(files))
  sz <- as.numeric(file.info(files)$size)
  manifest <- data.frame(path = rel, size_bytes = sz, md5 = md5, stringsAsFactors = FALSE)
  write_csv_utf8(manifest, file.path(root, "output", "logs", "manifest.csv"))
}
