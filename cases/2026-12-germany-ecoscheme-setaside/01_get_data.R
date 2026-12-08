# 01_get_data.R: downloads the two parliamentary answers, the census tables and the district
# boundaries; checks the two manual files (FSDN export, yields 2020-2025).
# Case: 2026-12-germany-ecoscheme-setaside (local folder: AgEcon/Issue 10/)
# Output: data_raw/* with _access_log.csv

stopifnot("Run this script from the issue folder (AgEcon/Issue 10)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw", timeout = 600)

if (!requireNamespace("acutils", quietly = TRUE)) {
  stop("Install acutils first: remotes::install_github('Mithril-Metrics/mithril-metrics.github.io', subdir = 'acutils')")
}
needed <- c("dplyr", "tidyr", "readr", "readxl", "ggplot2", "ggrepel", "yaml", "svglite", "knitr",
            "pdftools", "sf", "httr")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing)
}
suppressPackageStartupMessages(library(acutils))
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan

# ---- Manual files ----
for (f in c(plan$fsdn_file, plan$yields_file)) {
  if (!file.exists(f)) stop("Manual file not found: ", f, ". See manual_steps in 00_meta.yml.")
  cat("Found", f, "|", round(file.size(f) / 1e3), "kB | modified", format(file.mtime(f), "%Y-%m-%d"), "\n")
}

# ---- Downloads ----
get_file <- function(name, ext, url, source) {
  cached_fetch(name, ext, source = source, url = url, fetch = function(path) {
    r <- httr::GET(url, httr::timeout(300), httr::write_disk(path, overwrite = TRUE))
    if (httr::status_code(r) != 200) {
      unlink(path)
      stop("HTTP ", httr::status_code(r), " for ", url)
    }
  })
}
bt <- get_file("bt_drs_21_910", "pdf", "https://dserver.bundestag.de/btd/21/009/2100910.pdf",
               "Bundestag Drucksache 21/910")
by <- get_file("bylt_drs_19_11969", "pdf",
               "https://www.bayern.landtag.de/www/ElanTextAblage_WP19/Drucksachen/Schriftliche%20Anfragen/19_0011969.pdf",
               "Bayerischer Landtag Drucksache 19/11969")

# Census tables, latest year only (the guest API needs a login; the CSV downloader does not)
dl <- "https://www.regionalstatistik.de/genesisws/downloader/00/tables/"
# District results exist only for the 2020 full census (the 2023 survey is a sample)
census <- c(land_use = "41141-01-01-4", livestock = "41141-03-02-4", organic = "41141-04-02-4",
            crops = "41141-02-02-4")
for (nm in names(census)) {
  p <- get_file(paste0("regio_", census[[nm]]), "csv", paste0(dl, census[[nm]], "_00.csv"),
                paste("Regionaldatenbank", census[[nm]]))
  cat(census[[nm]], "->", basename(p), "\n")
}

# District boundaries (centroids for the spatial standard errors)
vg <- get_file("bkg_vg2500", "zip",
               "https://daten.gdz.bkg.bund.de/produkte/vg/vg2500/aktuell/vg2500_12-31.utm32s.shape.zip",
               "BKG VG2500")
unzip(vg, exdir = file.path("data_raw", "vg2500"))
krs <- list.files(file.path("data_raw", "vg2500"), pattern = "KRS\\.shp$", recursive = TRUE, full.names = TRUE)
stopifnot("VG2500_KRS.shp not found in the BKG archive" = length(krs) == 1)
cat("District boundaries:", krs, "\n")

# Keep only the sources this case uses (an earlier run fetched the 2016 organic table 41141-04-01-4)
used <- c("bt_drs_21_910", "bylt_drs_19_11969", paste0("regio_", census), "bkg_vg2500")
log_file <- file.path("data_raw", "_access_log.csv")
if (file.exists(log_file)) {
  lg <- readr::read_csv(log_file, col_types = readr::cols(.default = "c"))
  if (any(!lg$name %in% used)) {
    cat("Removed from the access log (not used):", paste(lg$name[!lg$name %in% used], collapse = ", "), "\n")
    readr::write_csv(lg[lg$name %in% used, ], log_file, na = "")
  }
}
print(access_log())
