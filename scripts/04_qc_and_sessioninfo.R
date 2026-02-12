source("R/utils.R")
root <- assert_project_root()
ensure_dirs(root)

session_file <- file.path(root, "output", "logs", "sessionInfo.txt")
capture.output(sessionInfo(), file = session_file)

write_manifest(root)

message("04_qc_and_sessioninfo completed.")
