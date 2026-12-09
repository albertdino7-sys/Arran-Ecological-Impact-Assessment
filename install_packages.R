# Install the packages required by the supplied analysis scripts (run once).
packages <- c("dplyr", "tidyr", "readxl", "stringr", "ggplot2", "gt", "sf", "ggspatial", "readr")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
