# 01_get_data.R — fetch and cache raw data ------------------------------------
# Case: 2026-12-coffee-income-swings (local folder: AgEcon/Issue 8/)
# Output: data_raw/<source>_<date>.* plus data_raw/_access_log.csv, output/cache/raw.rds
# Everything is written inside this folder. Expected size of data_raw/: ~50 MB.

stopifnot("Run this script from the issue folder (AgEcon/Issue 8)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw", timeout = 600)

if (!requireNamespace("acutils", quietly = TRUE)) {
  stop("Install acutils first: remotes::install_github('Mithril-Metrics/mithril-metrics.github.io', subdir = 'acutils')")
}
needed  <- c("dplyr", "tidyr", "readr", "readxl", "ggplot2", "WDI", "yaml", "svglite")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing)
}
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
})
dir.create("output/cache", recursive = TRUE, showWarnings = FALSE)

# ---- Countries ----
# Fixed at P3: at least 15 years of farmgate price and yield, data to 2022 or later.
# Areas are passed by FAO name: the ISO3 route in get_faostat() can match M49 codes by mistake.
# type = main coffee in national output, used only for the farmgate-to-world price check.
# regime = how the farmgate price is set; verify before publishing.
countries <- tibble::tribble(
  ~iso3, ~fao_name,        ~type,     ~regime,
  "BRA", "Brazil",         "Arabica", "Market",
  "VNM", "Viet Nam",       "Robusta", "Market",
  "IDN", "Indonesia",      "Robusta", "Market",
  "COL", "Colombia",       "Arabica", "Purchase guarantee",
  "HND", "Honduras",       "Arabica", "Market",
  "PER", "Peru",           "Arabica", "Market",
  "MEX", "Mexico",         "Arabica", "Market",
  "CRI", "Costa Rica",     "Arabica", "Regulated settlement",
  "CIV", "Côte d'Ivoire",  "Robusta", "Administered",
  "KEN", "Kenya",          "Arabica", "Market (auction)",
  "SLV", "El Salvador",    "Arabica", "Market"
)

plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
stopifnot("Country list differs from 00_meta.yml plan" =
            setequal(countries$iso3, unlist(plan$countries)))

check_areas <- function(d, label) {
  found <- unique(d$area)
  miss <- setdiff(countries$fao_name, found)
  if (length(miss)) stop(label, ": countries not found: ", paste(miss, collapse = ", "))
  extra <- setdiff(found, countries$fao_name)
  if (length(extra)) stop(label, ": unrequested areas returned: ", paste(extra, collapse = ", "))
  cat(label, ": rows", nrow(d), "| years", paste(range(d$year), collapse = "-"),
      "| units:", paste(unique(paste(d$element, d$unit, sep = " = ")), collapse = "; "), "\n")
}

# ---- FAOSTAT producer prices (PP): coffee, green ----
pp <- get_faostat("PP", items = "Coffee, green", areas = countries$fao_name, years = 2000:2026)
check_areas(pp, "PP coffee")
stopifnot("PP: no 'months' column, layout changed" = "months" %in% names(pp))
print(table(pp$element, pp$months == "Annual value"))

# ---- FAOSTAT production (QCL): coffee, green ----
qcl <- get_faostat("QCL", items = "Coffee, green",
                   elements = c("Yield", "Area harvested", "Production"),
                   areas = countries$fao_name, years = 2000:2026)
check_areas(qcl, "QCL coffee")
print(table(qcl$element, qcl$flag, useNA = "ifany"))

# ---- WDI: consumer prices and official exchange rate ----
wdi <- get_wdi(c(cpi = "FP.CPI.TOTL", fx = "PA.NUS.FCRF"), countries = countries$iso3,
               years = 2000:2025)
cat("WDI: rows", nrow(wdi), "| CPI to", max(wdi$year[!is.na(wdi$cpi)]),
    "| FX to", max(wdi$year[!is.na(wdi$fx)]), "\n")

# ---- World Bank Pink Sheet: Arabica and Robusta, monthly ----
pink <- get_pinksheet(commodities = "Coffee")
cat("Pink Sheet:", attr(pink, "source")$version, "| series:",
    paste(unique(paste(pink$commodity, pink$unit)), collapse = "; "),
    "| last month:", format(max(pink$date[!is.na(pink$price)])), "\n")
stopifnot("Expected the Arabica and Robusta series" =
            setequal(unique(pink$commodity), c("Coffee, Arabica", "Coffee, Robusta")))

saveRDS(list(pp = pp, qcl = qcl, wdi = wdi, pink = pink, countries = countries,
             versions = list(pp = attr(pp, "source")$version,
                             qcl = attr(qcl, "source")$version,
                             pink = attr(pink, "source")$version),
             accessed = as.character(Sys.Date())),
        "output/cache/raw.rds")

message("Access log (for 00_meta.yml -> sources):")
print(access_log())
