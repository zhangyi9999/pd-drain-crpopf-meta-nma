required_pkgs <- c(
  "readxl", "dplyr", "meta", "netmeta", "readr", "tidyr"
)

missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs)
}

message("Package check complete.")
