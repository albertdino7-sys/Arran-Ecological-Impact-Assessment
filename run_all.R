# Run from the repository root in a fresh R session.
stopifnot(file.exists("README.md"), dir.exists("scripts"))
packages <- c("dplyr", "tidyr", "readxl", "stringr", "ggplot2", "gt", "sf", "ggspatial", "readr")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Run source('install_packages.R') first. Missing: ", paste(missing, collapse = ", "))
inputs <- read.csv("data/metadata/input_manifest.csv", stringsAsFactors = FALSE)
absent <- inputs$relative_path[!file.exists(inputs$relative_path)]
if (length(absent)) stop("Missing files: ", paste(absent, collapse = ", "))
for (script in sort(list.files("scripts", pattern = "[.]R$", full.names = TRUE))) {
  message("Running ", script)
  source(script, local = new.env(parent = globalenv()), encoding = "UTF-8")
}
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
message("Completed. See outputs/ and outputs/session_info.txt.")
