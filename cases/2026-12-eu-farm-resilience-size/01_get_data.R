# 01_get_data.R: checks packages and the FSDN export (manual download, no API).
# Case: 2026-12-eu-farm-resilience-size (local folder: AgEcon/Issue 11/)
# Input: FSDN export named in 00_meta.yml (plan: fsdn_file; see manual_steps)
# Output: data_raw/_access_log.csv

stopifnot("Run this script from the issue folder (AgEcon/Issue 11)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")

if (!requireNamespace("acutils", quietly = TRUE)) {
  stop("Install acutils first: remotes::install_github('Mithril-Metrics/mithril-metrics.github.io', subdir = 'acutils')")
}
needed <- c("dplyr", "tidyr", "readr", "readxl", "ggplot2", "yaml", "svglite", "scales",
            "lpSolve", "np")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing)
}
suppressPackageStartupMessages(library(acutils))
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
dir.create("output/cache", recursive = TRUE, showWarnings = FALSE)

fsdn_file <- meta$plan$fsdn_file
if (!file.exists(fsdn_file)) {
  stop("FSDN export not found: ", fsdn_file, ". Copy the Issue 9 export of 2026-12-09 here ",
       "(see manual_steps in 00_meta.yml).")
}
cat("FSDN export:", fsdn_file, "|", round(file.size(fsdn_file) / 1e6, 1), "MB | modified",
    format(file.mtime(fsdn_file), "%Y-%m-%d"), "\n")

# The export date is in the file name; log it once like an automatic download.
log_file <- file.path(ac_data_dir(), "_access_log.csv")
logged <- if (file.exists(log_file)) access_log()$file else character()
if (!basename(fsdn_file) %in% logged) {
  row <- data.frame(source = "FSDN Public Database (SO), manual export", name = "fsdn_region_tf8",
                    url = meta$sources[[1]]$url, file = basename(fsdn_file),
                    accessed = sub(".*_(\\d{4}-\\d{2}-\\d{2})\\.xlsx$", "\\1", basename(fsdn_file)),
                    version = NA)
  readr::write_csv(row, log_file, append = file.exists(log_file))
}
print(access_log())
