# 02_clean.R: parses the two parliamentary answers and the census tables, builds the Länder
# table (Part A) and the Bavarian district table (Part B).
# Case: 2026-12-germany-ecoscheme-setaside
# Output: output/cache/clean.rds

stopifnot("Run this script from the issue folder (AgEcon/Issue 10)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
})
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
dir.create("output/cache", recursive = TRUE, showWarnings = FALSE)
latest <- function(pattern) {
  f <- sort(list.files("data_raw", pattern = pattern, full.names = TRUE))
  if (!length(f)) stop("No file in data_raw/ matching ", pattern, ". Run 01_get_data.R.")
  tail(f, 1)
}

# German number formats: "1.234.567" in the PDFs, "79,0" in the census CSVs.
# "-" means exactly zero; "/", "x", "." and "..." mean suppressed or unknown.
de_num <- function(v, dash = 0) {
  v <- trimws(v)
  zero <- v %in% c("-", "–", "–.", "-.")
  out <- suppressWarnings(as.numeric(gsub(",", ".", gsub("[. ]", "", v))))
  out[zero] <- dash
  out
}

# ---- Bundestag 21/910: ÖR 1a by Land ----
land_labels <- c("BW" = "BW", "BY" = "BY", "BB/BE" = "BB_BE", "BB & BE" = "BB_BE", "HE" = "HE",
                 "MV" = "MV", "NI/HB/HH" = "NI_HB_HH", "NI & HB & HH" = "NI_HB_HH", "NW" = "NW",
                 "RP" = "RP", "SL" = "SL", "SN" = "SN", "ST" = "ST", "SH" = "SH", "TH" = "TH")
parse_bt <- function(lines) {
  pat <- paste0("^\\s*(", paste(names(land_labels), collapse = "|"), ")\\s{2,}")
  row_idx <- grep(pat, lines)
  a4 <- grep("^\\s*Anlage 4 zu Frage 8", lines)
  stopifnot("Anlage 4 heading not found in BT 21/910" = length(a4) >= 1)
  a4 <- a4[1]
  get_rows <- function(idx) {
    lab <- sub("\\s{2,}.*$", "", trimws(lines[idx]))
    txt <- sub(pat, "", lines[idx])
    nums <- lapply(regmatches(txt, gregexpr("[0-9][0-9.]*", txt)), de_num)
    list(land = unname(land_labels[lab]), nums = nums)
  }
  after <- head(row_idx[row_idx > a4], 13)
  before <- tail(row_idx[row_idx < a4], 13)       # Anlage 2, application year 2024
  r25 <- get_rows(after)
  r24 <- get_rows(before)
  stopifnot("Expected 13 Land rows in Anlage 4" = length(unique(r25$land)) == 13,
            "Expected 13 Land rows in Anlage 2" = length(unique(r24$land)) == 13)
  tibble(land = r25$land, oer1a_ha_2025 = vapply(r25$nums, `[`, numeric(1), 6)) |>
    left_join(tibble(land = r24$land, oer1a_eur_2024 = vapply(r24$nums, `[`, numeric(1), 4)), by = "land")
}
bt <- parse_bt(unlist(strsplit(pdftools::pdf_text(latest("^bt[-_]drs[-_]21[-_]910.*\\.pdf$")), "\n")))
cat("BT 21/910: ÖR 1a 2025 sum", format(sum(bt$oer1a_ha_2025), big.mark = ","), "ha; 2024 payments sum",
    format(sum(bt$oer1a_eur_2024), big.mark = ","), "EUR\n")
stopifnot("ÖR 1a 2025 hectares do not add up to the published total" =
            abs(sum(bt$oer1a_ha_2025) - plan$checks$oer1a_ha_de_2025) <= 5,
          "ÖR 1a 2024 payments do not add up to the Anlage 2 total" =
            abs(sum(bt$oer1a_eur_2024) - plan$checks$oer1a_eur_de_2024) <= 5)

# ---- Bavarian Landtag 19/11969: ÖR 1a by district ----
# Rows look like "176  Eichstätt  1 244  8  11": 3-digit district key, name, then the scheme
# columns (ÖR 1a first) separated by wide gaps; thousands are separated by a single space.
parse_by <- function(lines) {
  m <- regmatches(lines, regexec("^\\s*([0-9]{3})\\s{2,}(\\S.*?)\\s{2,}(\\S.*)$", lines, perl = TRUE))
  m <- m[lengths(m) == 4]
  d <- tibble(code = vapply(m, `[`, "", 2), name = vapply(m, `[`, "", 3),
              rest = vapply(m, `[`, "", 4))
  if (any(duplicated(d$code))) d <- d[seq_len(which(duplicated(d$code))[1] - 1), ]   # first table only
  d$oer1a_ha <- de_num(vapply(strsplit(trimws(d$rest), "\\s{2,}"), `[`, "", 1))
  d |>
    transmute(ags = paste0("09", code), name, oer1a_ha)
}
by <- parse_by(unlist(strsplit(pdftools::pdf_text(latest("^bylt[-_]drs[-_]19[-_]11969.*\\.pdf$")), "\n")))
cat("BY 19/11969:", nrow(by), "districts | ÖR 1a sum", format(sum(by$oer1a_ha, na.rm = TRUE), big.mark = ","),
    "ha | Anlage 4 BY:", format(plan$checks$oer1a_ha_by_2025, big.mark = ","), "ha | missing", sum(is.na(by$oer1a_ha)), "\n")
stopifnot("Expected 96 Bavarian districts" = nrow(by) == 96,
          "Bavarian district sum is more than 10% off the BT 21/910 figure" =
            abs(sum(by$oer1a_ha, na.rm = TRUE) / plan$checks$oer1a_ha_by_2025 - 1) < 0.10)

# ---- Regionaldatenbank CSVs ----
# Metadata lines on top, header lines starting with ";", then data rows. Time-series tables
# have rows "year;key;name;values"; census tables have "key;name;values" and the year in the
# header. Column names paste the header lines that sit directly above the first data row.
read_regio <- function(path) {
  x <- iconv(readLines(path, warn = FALSE, encoding = "latin1"), "latin1", "UTF-8")
  timed <- grep("^[0-9][0-9.]{3,9};(DG|[0-9]{2,5});", x)
  if (length(timed)) {
    data_idx <- timed
    id_cols <- c("time", "key", "name")
  } else {
    data_idx <- grep("^(DG|[0-9]{2,5});[^;]*[A-Za-z]", x)
    id_cols <- c("key", "name")
  }
  first <- min(data_idx)
  h <- first - 1
  while (h > 1 && startsWith(x[h - 1], ";")) h <- h - 1
  head_rows <- strsplit(x[h:(first - 1)], ";", fixed = TRUE)
  width <- max(lengths(strsplit(x[data_idx], ";", fixed = TRUE)), lengths(head_rows))
  pad <- function(r) c(r, rep("", width - length(r)))
  nm <- apply(do.call(rbind, lapply(head_rows, pad)), 2,
              function(p) paste(unique(trimws(p[nzchar(trimws(p))])), collapse = " | "))
  nm[seq_along(id_cols)] <- id_cols
  d <- as.data.frame(do.call(rbind, lapply(strsplit(x[data_idx], ";", fixed = TRUE), pad)),
                     stringsAsFactors = FALSE)
  names(d) <- make.unique(nm)
  if (length(timed)) {
    tt <- trimws(d$time)
    d$year <- as.integer(substr(tt, nchar(tt) - 3, nchar(tt)))
  } else {
    yr <- regmatches(x[seq_len(first - 1)], regexpr("(19|20)[0-9]{2}", x[seq_len(first - 1)]))
    d$year <- if (length(yr)) as.integer(tail(yr, 1)) else NA_integer_
  }
  d$key <- trimws(d$key)
  d$name <- trimws(d$name)
  tibble::as_tibble(d)
}
col_num <- function(d, pattern, what, n = 1, dash = 0) {
  hit <- grep(pattern, names(d), value = TRUE)
  cat(sprintf("  %-22s <- %s\n", what, if (length(hit)) hit[n] else "NOT FOUND"))
  if (length(hit) < n) return(rep(NA_real_, nrow(d)))
  de_num(d[[hit[n]]], dash = dash)
}

lu <- read_regio(latest("^regio[-_]41141-01-01-4.*\\.csv$"))
cat("41141-01-01-4: years", unique(lu$year), "| columns:\n")
print(names(lu))
arable_cols <- grep("Ackerland", names(lu), value = TRUE)
arable_area_col <- arable_cols[grepl("\\bha\\b", arable_cols)][1]   # else Betriebe first, area second
if (is.na(arable_area_col)) arable_area_col <- arable_cols[2]
arable_farm_col <- setdiff(arable_cols, arable_area_col)[1]
cat("  arable area <-", arable_area_col, "\n  farms with arable <-", arable_farm_col, "\n")
census <- lu |>
  filter(year == max(year)) |>
  transmute(key, name, year,
            arable_ha = de_num(.data[[arable_area_col]]),
            arable_farms = de_num(.data[[arable_farm_col]]),
            lf_ha = col_num(filter(lu, year == max(year)), "^Landwirtschaftlich genutzte Fl", "LF (ha)"))

lv <- read_regio(latest("^regio[-_]41141-03-02-4.*\\.csv$"))
cat("41141-03-02-4: years", unique(lv$year), "| columns:\n")
print(names(lv))
lv <- filter(lv, year == max(year))
lv$lu_gv <- col_num(lv, "\\| GV$", "livestock units (GV)")       # unit row says GV
og <- read_regio(latest("^regio[-_]41141-04-02-4.*\\.csv$"))
cat("41141-04-02-4: years", unique(og$year), "| columns:\n")
print(names(og))
og <- filter(og, year == max(year))
og_col <- grep("kologisch bewirtschaftete LF \\| ha$", names(og), value = TRUE)[1]
cat("  organic LF (ha)        <-", og_col, "\n")
og$organic_lf <- if (is.na(og_col)) NA_real_ else de_num(og[[og_col]])
stopifnot("Census tables are from different years" =
            length(unique(c(max(lu$year), max(lv$year), max(og$year)))) == 1)
census <- census |>
  left_join(select(lv, key, lu_gv), by = "key") |>
  left_join(select(og, key, organic_lf), by = "key")
cat("Census year", unique(census$year), "| Germany arable", format(census$arable_ha[census$key == "DG"], big.mark = ","), "ha\n")

# ---- Länder (Part A) ----
land_key <- c("01" = "SH", "02" = "NI_HB_HH", "03" = "NI_HB_HH", "04" = "NI_HB_HH", "05" = "NW",
              "06" = "HE", "07" = "RP", "08" = "BW", "09" = "BY", "10" = "SL", "11" = "BB_BE",
              "12" = "BB_BE", "13" = "MV", "14" = "SN", "15" = "ST", "16" = "TH")
# A suppressed Land row is replaced by the sum of its districts (printed below)
sum_or_na <- function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
from_kreise <- census |>
  filter(nchar(key) == 5) |>
  group_by(lkey = substr(key, 1, 2)) |>
  summarise(arable_kreise = sum_or_na(arable_ha), n_missing = sum(is.na(arable_ha)), .groups = "drop")
land_rows <- census |>
  filter(key %in% names(land_key)) |>
  left_join(from_kreise, by = c("key" = "lkey")) |>
  mutate(land = land_key[key],
         source = if_else(is.na(arable_ha), "sum of districts", "Land row"),
         arable_ha = coalesce(arable_ha, arable_kreise))
stopifnot("A Land row was replaced by an incomplete sum of districts" =
            all(land_rows$n_missing[land_rows$source == "sum of districts" & !is.na(land_rows$arable_kreise)] == 0))
# Second fallback: arable land from the crop table of the same census (41141-02-02-4)
if (anyNA(land_rows$arable_ha)) {
  cr <- read_regio(latest("^regio[-_]41141-02-02-4.*\\.csv$"))
  cr_col <- grep("Ackerland insgesamt", names(cr), value = TRUE)
  cr_col <- c(cr_col[grepl("\\bha\\b", cr_col)], cr_col)[1]
  cat("41141-02-02-4: years", unique(cr$year), "| arable column:", cr_col, "\n")
  cr <- cr |>
    filter(year == max(year)) |>
    mutate(arable2 = de_num(.data[[cr_col]]))
  cr_kreise <- cr |>
    filter(nchar(key) == 5) |>
    group_by(lkey = substr(key, 1, 2)) |>
    summarise(arable2_kreise = sum_or_na(arable2), .groups = "drop")
  land_rows <- land_rows |>
    left_join(select(cr, key, arable2), by = "key") |>
    left_join(cr_kreise, by = c("key" = "lkey")) |>
    mutate(source = case_when(!is.na(arable_ha) ~ source,
                              !is.na(arable2) ~ "crop table, Land row",
                              !is.na(arable2_kreise) ~ "crop table, sum of districts",
                              TRUE ~ "not published"),
           arable_ha = coalesce(arable_ha, arable2, arable2_kreise))
}
print(select(land_rows, key, name, arable_ha, source))
land_arable <- land_rows |>
  group_by(land) |>
  summarise(arable_ha = sum_or_na(arable_ha), .groups = "drop")

fsdn_region <- c("15" = "SH", "30" = "NI_HB_HH", "50" = "NW", "60" = "HE", "70" = "RP", "80" = "BW",
                 "90" = "BY", "100" = "SL", "112" = "BB_BE", "113" = "MV", "114" = "SN",
                 "115" = "ST", "116" = "TH")
fs <- readxl::read_excel(plan$fsdn_file)
code_col <- function(code) grep(paste0("^\\(", code, "\\)"), names(fs), value = TRUE)
xl_num <- function(v) suppressWarnings(as.numeric(v))   # "-" marks a suppressed FSDN cell
fs <- fs |>
  filter(grepl(plan$type_of_farming, .data[["8 Types of Farming"]]), Year %in% plan$fsdn_years) |>
  transmute(year = Year,
            region = sub("^\\(([0-9]+)\\).*$", "\\1", Region),
            land = unname(fsdn_region[region]),
            uaa = xl_num(.data[[code_col("SE025")]]),
            arable = xl_num(.data[[code_col("SE026")]]),
            rented = xl_num(.data[[code_col("SE030")]]),
            crop_out = xl_num(.data[[code_col("SE135")]]),
            crop_cost_ha = xl_num(.data[[code_col("SE284")]]),
            rent = xl_num(.data[[code_col("SE375")]]),
            farms = xl_num(.data[[code_col("SYS02")]]),
            sample = .data[[code_col("SYS03")]]) |>
  mutate(margin_ha = crop_out / uaa - crop_cost_ha,
         rent_ha = rent / rented)
cat("FSDN field crops: rows", nrow(fs), "| years", paste(range(fs$year), collapse = "-"),
    "| regions", n_distinct(fs$land), "| missing margins", sum(is.na(fs$margin_ha)), "\n")
print(select(fs, year, land, margin_ha, rent_ha, sample), n = 40)
stopifnot("FSDN: not all 13 regions have field-crop margins" = n_distinct(fs$land[!is.na(fs$margin_ha)]) == 13)

fs_land <- fs |>
  group_by(land) |>
  summarise(margin_min = min(margin_ha, na.rm = TRUE),
            margin_max = max(margin_ha, na.rm = TRUE),
            margin_ha = mean(margin_ha, na.rm = TRUE),
            rent_ha = mean(rent_ha, na.rm = TRUE),
            sample_2024 = sample[year == max(year)],
            .groups = "drop")

laender <- bt |>
  left_join(land_arable, by = "land") |>
  left_join(fs_land, by = "land") |>
  mutate(share_pct = 100 * oer1a_ha_2025 / arable_ha,
         pay_share_pct = 100 * oer1a_eur_2024 / sum(oer1a_eur_2024),
         arable_share_pct = 100 * arable_ha / sum(arable_ha))
print(select(laender, land, oer1a_ha_2025, arable_ha, margin_ha, rent_ha))
# A Land without published arable land leaves Part A (deviation logged in 00_meta.yml)
dropped <- laender$land[is.na(laender$arable_ha)]
if (length(dropped)) cat("L\u00e4nder without published arable land, excluded from Part A:", dropped, "\n")
laender <- laender |>
  filter(!is.na(arable_ha)) |>
  mutate(pay_share_pct = 100 * oer1a_eur_2024 / sum(oer1a_eur_2024),
         arable_share_pct = 100 * arable_ha / sum(arable_ha))
stopifnot("L\u00e4nder table incomplete" = !anyNA(select(laender, share_pct, margin_ha, rent_ha)),
          "Fewer than 10 L\u00e4nder left" = nrow(laender) >= 10)
print(select(laender, land, oer1a_ha_2025, arable_ha, share_pct, margin_ha, rent_ha))

# ---- Bavarian districts (Part B) ----
merge <- readr::read_csv("city_merge.csv", col_types = "ccccl")
if (any(merge$check)) cat("City merges marked check = TRUE (confirm on a map):",
                          paste(merge$city[merge$check], "->", merge$target[merge$check], collapse = "; "), "\n")
yl <- read_regio(plan$yields_file)
cat("Yields file: years", paste(sort(unique(yl$year)), collapse = ", "), "\n")
yl <- yl |>
  filter(grepl("^09[0-9]{3}$", key)) |>
  transmute(key, year,
            wheat = col_num(yl[grepl("^09[0-9]{3}$", yl$key), ], "Winterweizen", "winter wheat", dash = NA),
            barley = col_num(yl[grepl("^09[0-9]{3}$", yl$key), ], "Wintergerste", "winter barley", dash = NA),
            rape = col_num(yl[grepl("^09[0-9]{3}$", yl$key), ], "Winterraps", "winter rapeseed", dash = NA))

# Yields of a merged region: arable-weighted mean of its parts (city yields are mostly suppressed)
by_cen <- census |>
  filter(grepl("^09[0-9]{3}$", key)) |>
  select(ags = key, arable_ha, arable_farms, lf_ha, lu_gv, organic_lf)
dist <- by |>
  left_join(by_cen, by = "ags") |>
  left_join(yl |>
              filter(year %in% plan$yield_years) |>
              group_by(key) |>
              summarise(across(c(wheat, barley, rape), \(v) mean(v, na.rm = TRUE)), .groups = "drop"),
            by = c("ags" = "key")) |>
  mutate(region = coalesce(merge$ags_target[match(ags, merge$ags_city)], ags))
# Ratios of a merged region use only the parts where numerator and denominator are both reported
pair_ratio <- function(num, den) {
  ok <- !is.na(num) & !is.na(den)
  if (!any(ok)) NA_real_ else sum(num[ok]) / sum(den[ok])
}
kreis <- dist |>
  group_by(region) |>
  summarise(n_parts = n(),
            share = pair_ratio(oer1a_ha, arable_ha),
            oer1a_ha = sum(oer1a_ha, na.rm = TRUE),
            lu_ha = pair_ratio(lu_gv, lf_ha),
            arable_per_farm = pair_ratio(arable_ha, arable_farms),
            organic_share = pair_ratio(organic_lf, lf_ha),
            across(c(wheat, barley, rape), \(v) weighted.mean(v, arable_ha, na.rm = TRUE)),
            arable_ha = sum_or_na(arable_ha),
            .groups = "drop") |>
  mutate(name = dist$name[match(region, dist$ags)],
         rb = substr(region, 1, 3))
cat("District regions:", nrow(kreis), "| share range", paste(round(100 * range(kreis$share, na.rm = TRUE), 2), collapse = " to "),
    "% | missing wheat", sum(is.na(kreis$wheat)), "| missing controls",
    sum(!complete.cases(select(kreis, lu_ha, arable_per_farm, organic_share))), "\n")
print(summary(select(kreis, share, wheat, barley, rape, lu_ha, arable_per_farm, organic_share)))
cat("District regions with a missing share:", paste(kreis$name[is.na(kreis$share)], collapse = "; "), "\n")
for (v in c("share", "lu_ha", "arable_per_farm", "organic_share")) {
  o <- order(kreis[[v]])
  o <- o[!is.na(kreis[[v]][o])]
  cat(sprintf("%-16s lowest: %s | highest: %s\n", v,
              paste(sprintf("%s %.3g", kreis$name[head(o, 3)], kreis[[v]][head(o, 3)]), collapse = ", "),
              paste(sprintf("%s %.3g", kreis$name[tail(o, 3)], kreis[[v]][tail(o, 3)]), collapse = ", ")))
}

saveRDS(list(laender = laender, laender_dropped = dropped, fs = fs, kreis = kreis, dist = dist,
             census_year = unique(census$year), de_oer1a = sum(bt$oer1a_ha_2025),
             de_arable = census$arable_ha[census$key == "DG"],
             by_oer1a_districts = sum(by$oer1a_ha, na.rm = TRUE)),
        "output/cache/clean.rds")
