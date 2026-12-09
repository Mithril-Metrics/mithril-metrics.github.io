# 01_get_data.R: checks the FSDN export and fetches the Eurostat price indices and N use.
# Case: 2026-12-eu-field-crop-nitrogen-gap (local folder: AgEcon/Issue 9/)
# Input: FSDN manual export named in 00_meta.yml (plan: fsdn_file; see manual_steps)
# Output: data_raw/eurostat_*.rds, data_raw/_access_log.csv, output/cache/raw.rds

stopifnot("Run this script from the issue folder (AgEcon/Issue 9)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw", timeout = 600, vroom.show_progress = FALSE)

if (!requireNamespace("acutils", quietly = TRUE)) {
  stop("Install acutils first: remotes::install_github('Mithril-Metrics/mithril-metrics.github.io', subdir = 'acutils')")
}
needed <- c("dplyr", "tidyr", "readr", "readxl", "ggplot2", "yaml", "svglite", "knitr",
            "eurostat", "countrycode", "Benchmarking")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing)
}
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
dir.create("output/cache", recursive = TRUE, showWarnings = FALSE)

# ---- FSDN export (manual, no API) ----
fsdn_file <- meta$plan$fsdn_file
if (!file.exists(fsdn_file)) {
  stop("FSDN export not found: ", fsdn_file, ". See manual_steps in 00_meta.yml.")
}
crops_file <- meta$plan$fsdn_crops_file
if (!is.null(crops_file) && !file.exists(crops_file)) {
  stop("FSDN crop-components export not found: ", crops_file, ". See manual_steps in 00_meta.yml.")
}
cat("FSDN export:", fsdn_file, "|", round(file.size(fsdn_file) / 1e6, 1), "MB | modified",
    format(file.mtime(fsdn_file), "%Y-%m-%d"), "\n")

# ---- Eurostat price indices ----
# The 2020-based tables are tried first; feasibility found only the older ids working
# through the eurostat package, so those are the fallback. Whole tables, filtered later.
first_working <- function(ids) {
  for (id in ids) {
    d <- tryCatch(get_eurostat(id, labels = TRUE), error = function(e) {
      message(id, " failed: ", conditionMessage(e))
      NULL
    })
    if (!is.null(d)) {
      cat("Using", id, "| rows", nrow(d), "| time", paste(range(d$time), collapse = " to "), "\n")
      attr(d, "id") <- id
      return(d)
    }
  }
  stop("None of these Eurostat tables could be read: ", paste(ids, collapse = ", "))
}
pi_inq <- first_working(c("apri_pi20_inq", "apri_pi_inq"))
pi_ina <- first_working(c("apri_pi20_ina", "apri_pi_ina"))
pi_outa <- first_working(c("apri_pi20_outa", "apri_pi_outa"))

show_dims <- function(d) {
  dims <- setdiff(names(d), c("geo", "geo_label", "time", "values", "freq", "freq_label"))
  for (v in dims[!grepl("_label$", dims)]) {
    lab <- paste0(v, "_label")
    u <- distinct(d[, intersect(c(v, lab), names(d))])
    cat("\n", attr(d, "id"), "-", v, "(", nrow(u), "codes )\n")
    print(as.data.frame(u), row.names = FALSE)
  }
}
show_dims(pi_inq)
show_dims(pi_outa)

# ---- Eurostat mineral N use (cross-check of tonnes only) ----
fert_use <- tryCatch(get_eurostat("aei_fm_usefert", labels = TRUE), error = function(e) {
  message("aei_fm_usefert failed: ", conditionMessage(e), " (tonnes cross-check skipped)")
  NULL
})
if (!is.null(fert_use)) show_dims(fert_use)

# ---- Save ----
version_of <- function(d) {
  v <- attr(d, "source")$version
  if (is.null(v)) NA_character_ else as.character(v)
}
raw <- list(
  pi_inq = pi_inq, pi_ina = pi_ina, pi_outa = pi_outa, fert_use = fert_use,
  ids = c(inq = attr(pi_inq, "id"), ina = attr(pi_ina, "id"), outa = attr(pi_outa, "id")),
  versions = list(inq = version_of(pi_inq), ina = version_of(pi_ina), outa = version_of(pi_outa),
                  fert_use = if (is.null(fert_use)) NA else version_of(fert_use))
)
saveRDS(raw, "output/cache/raw.rds")
message("Access log (copy versions and dates into 00_meta.yml -> sources):")
print(access_log())
