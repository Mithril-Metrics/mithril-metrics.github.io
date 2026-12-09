# 02_clean.R: farm-group cells (FADN region x type of farming), six resilience indicators, size.
# Case: 2026-12-eu-farm-resilience-size
# Input: FSDN export (00_meta.yml -> plan$fsdn_file)
# Output: output/cache/cells.rds, output/tab_sample.csv, output/tab_leaf_check.csv

stopifnot("Run this script from the issue folder (AgEcon/Issue 11)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(tidyr)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
plan <- meta$plan
yrs <- unlist(plan$years)
leaves <- unlist(plan$diversity_leaves)

# ---- Read the export ----
# Everything arrives as text; '-' marks suppressed cells.
num <- function(x) suppressWarnings(readr::parse_number(x, na = c("-", "", "NA", "..", ":")))
sheet <- readxl::read_excel(plan$fsdn_file, sheet = 1, col_names = FALSE, col_types = "text",
                            .name_repair = "minimal")
hdr_row <- which(apply(sheet, 1, function(r) any(grepl("SE010", r))))[1]
if (is.na(hdr_row)) {
  print(utils::head(sheet, 10))
  stop("No header row with SE010 in the FSDN export: check the export settings.")
}
hdr <- trimws(as.character(unlist(sheet[hdr_row, ])))
raw <- sheet[-seq_len(hdr_row), ]
names(raw) <- make.unique(ifelse(is.na(hdr) | hdr == "", "blank", hdr))

find_col <- function(pattern) {
  hit <- names(raw)[grepl(pattern, names(raw), ignore.case = TRUE)]
  if (length(hit) != 1) stop("Expected one column for '", pattern, "', found: ", paste(hit, collapse = " | "))
  hit
}
codes <- c("SE005", "SE010", "SE015", "SE131", "SE425", "SE430", "SE436", "SE485", "SE521",
           "SYS02", leaves)
code_cols <- vapply(codes, function(cd) find_col(paste0("\\(", cd, "\\)")), character(1))
fsdn <- raw |>
  transmute(year = as.integer(num(.data[[find_col("^year")]])),
            ms = .data[[find_col("member state")]],
            region = .data[[find_col("^region")]],
            tf = .data[[find_col("type.*farm|^tf")]],
            samp = .data[[find_col("\\(SYS03\\)")]],
            across(all_of(unname(code_cols)), num))
names(fsdn)[match(code_cols, names(fsdn))] <- codes
cat("FSDN rows:", nrow(fsdn), "| years", paste(range(fsdn$year, na.rm = TRUE), collapse = "-"), "\n")

# Rows repeat each region under aggregate labels (EU27_2020, EU-28): keep country rows only.
fsdn <- fsdn |>
  filter(!grepl("EU", ms), year %in% yrs) |>
  mutate(geo = sub("^\\(([A-Z]{2})\\).*$", "\\1", ms))
stopifnot("Member State labels not of the form '(XX) Name'" = all(grepl("^[A-Z]{2}$", fsdn$geo)))
stopifnot("Duplicate region x type x year rows" = !anyDuplicated(fsdn[c("geo", "region", "tf", "year")]))
cat("Country rows 2021-2023:", nrow(fsdn), "| member states:", n_distinct(fsdn$geo), "\n")
print(table(fsdn$tf, fsdn$year))

# ---- Leaf check: output components against total output ----
# The diversity index needs non-overlapping leaves; SE131 also holds the change in livestock value.
fsdn <- fsdn |>
  mutate(leaf_sum = rowSums(across(all_of(leaves), ~ pmax(coalesce(.x, 0), 0))),
         leaf_ratio = leaf_sum / SE131)
leaf_tab <- fsdn |>
  filter(!is.na(SE131), SE131 > 0) |>
  group_by(tf) |>
  summarise(rows = n(), median_ratio = median(leaf_ratio),
            share_within_tol = mean(abs(leaf_ratio - 1) <= plan$leaf_tolerance), .groups = "drop")
cat("\nLeaf sum / SE131 by type of farming (should be close to 1):\n")
print(leaf_tab)
readr::write_csv(leaf_tab, "output/tab_leaf_check.csv")

# ---- Indicators by cell-year ----
need <- c("SE005", "SE010", "SE015", "SE425", "SE430", "SE436", "SE485", "SE521", "SYS02")
cy <- fsdn |>
  mutate(ok = if_all(all_of(need), ~ !is.na(.x)) & SE010 > 0 & SE015 > 0 & leaf_sum > 0,
         ffi_fwu = SE430,
         fnva_awu = SE425,
         netinv_awu = SE521 / SE010,
         liab_awu = SE485 / SE010,
         assets_awu = SE436 / SE010)

# ---- Cells: all three years required (2022 was an income outlier) ----
all_keys <- distinct(cy, geo, region, tf)
cell_status <- cy |>
  group_by(geo, region, tf) |>
  summarise(n_years = n_distinct(year), n_ok = sum(ok), fwu_zero = any(!is.na(SE015) & SE015 == 0),
            farms = mean(SYS02, na.rm = TRUE), .groups = "drop") |>
  mutate(status = case_when(n_years < length(yrs) ~ "dropped: year missing",
                            fwu_zero ~ "dropped: no unpaid labour",
                            n_ok < length(yrs) ~ "dropped: variable suppressed",
                            TRUE ~ "kept"))
sample_tab <- cell_status |>
  group_by(status) |>
  summarise(cells = n(), farms = sum(farms, na.rm = TRUE), .groups = "drop") |>
  mutate(share_farms = farms / sum(farms))
cat("\nCells 2021-2023 by status:\n")
print(sample_tab)
readr::write_csv(sample_tab, "output/tab_sample.csv")

keep <- filter(cell_status, status == "kept") |>
  select(geo, region, tf)
shares <- cy |>
  semi_join(keep, by = c("geo", "region", "tf")) |>
  group_by(geo, region, tf) |>
  summarise(across(all_of(leaves), ~ sum(pmax(coalesce(.x, 0), 0))), .groups = "drop")
leaf_mat <- as.matrix(shares[leaves])
p <- leaf_mat / rowSums(leaf_mat)
shares$diversity <- -rowSums(ifelse(p > 0, p * log(p), 0))   # Shannon entropy of 3-year output shares

cells <- cy |>
  semi_join(keep, by = c("geo", "region", "tf")) |>
  group_by(geo, region, tf) |>
  summarise(size = mean(SE005),
            farms = mean(SYS02),
            awu = mean(SYS02 * SE010),
            ffi_fwu = mean(ffi_fwu),
            fnva_awu = mean(fnva_awu),
            netinv_awu = mean(netinv_awu),
            liab_awu = mean(liab_awu),
            assets_awu = mean(assets_awu),
            samp = last(samp),
            .groups = "drop") |>
  left_join(select(shares, geo, region, tf, diversity), by = c("geo", "region", "tf")) |>
  mutate(tf = sub("^\\(\\d\\)\\s*", "", tf),
         cell = paste(geo, region, tf, sep = " | "))
stopifnot("NA in a kept cell" = !anyNA(select(cells, -samp)))
cat("\nCells kept:", nrow(cells), "| member states:", n_distinct(cells$geo),
    "| farms represented:", round(sum(cells$farms)), "\n")
cat("Units: ffi_fwu EUR per family work unit; fnva_awu, netinv_awu, liab_awu, assets_awu EUR per AWU;",
    "size EUR '000 standard output per farm; diversity Shannon entropy (nats)\n")
print(summary(select(cells, size, ffi_fwu, fnva_awu, netinv_awu, liab_awu, assets_awu, diversity)))
saveRDS(cells, "output/cache/cells.rds")
