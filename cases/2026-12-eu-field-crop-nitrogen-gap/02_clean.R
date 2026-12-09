# 02_clean.R: field-crop cells (FADN region x TF8), real inputs and output, 2026 price change.
# Case: 2026-12-eu-field-crop-nitrogen-gap
# Input: FSDN export, output/cache/raw.rds, climate_lookup.csv
# Output: output/cache/analysis.rds, output/tab_regions_climate.csv, output/tab_dropped.csv

stopifnot("Run this script from the issue folder (AgEcon/Issue 9)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(tidyr)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
plan <- meta$plan
raw <- readRDS("output/cache/raw.rds")
yrs <- unlist(plan$years)

# ---- Read the FSDN export(s) ----
# Everything arrives as text; '-' marks suppressed cells. The crop output components can come from
# a second export of the same table (plan$fsdn_crops_file), joined on year, member state, region and
# type of farming; every row of the main export must find its match.
num <- function(x) suppressWarnings(readr::parse_number(x, na = c("-", "", "NA", "..", ":")))

read_fsdn <- function(path, codes, hdr_code) {
  sheet <- readxl::read_excel(path, sheet = 1, col_names = FALSE, col_types = "text",
                              .name_repair = "minimal")
  hdr_row <- which(apply(sheet, 1, function(r) any(grepl(hdr_code, r))))[1]
  if (is.na(hdr_row)) {
    print(utils::head(sheet, 10))
    stop("No header row with ", hdr_code, " in ", path, ": check the export settings.")
  }
  hdr <- trimws(as.character(unlist(sheet[hdr_row, ])))
  out <- sheet[-seq_len(hdr_row), ]
  names(out) <- make.unique(ifelse(is.na(hdr) | hdr == "", "blank", hdr))
  cat("Columns in", path, ":\n")
  print(names(out))
  find_col <- function(pattern) {
    hit <- names(out)[grepl(pattern, names(out), ignore.case = TRUE)]
    if (length(hit) != 1) stop("Expected one column for '", pattern, "' in ", path, ", found: ", paste(hit, collapse = " | "))
    hit
  }
  key_cols <- c(year = find_col("^year"), ms = find_col("member state"), region = find_col("^region"),
                tf = find_col("type.*farm|^tf"))
  code_cols <- vapply(codes, function(cd) find_col(paste0("\\b", cd, "\\b")), character(1))
  out <- out |>
    transmute(year = as.integer(num(.data[[key_cols[["year"]]]])),
              ms = .data[[key_cols[["ms"]]]],
              region = .data[[key_cols[["region"]]]],
              tf = .data[[key_cols[["tf"]]]],
              across(all_of(unname(code_cols)), num, .names = "{.col}"))
  names(out)[match(code_cols, names(out))] <- names(codes)
  out
}

main_codes <- c(labour = "SE010", land = "SE025", crop = "SE135", ic = "SE275", fert = "SE295",
                n_q = "SE296", dep = "SE360", fnva = "SE415", ffi = "SE420", farms = "SYS02")
crop_codes <- c(cereals = "SE140", protein = "SE145", sugar_beet = "SE155", oilseeds = "SE160")
keys <- c("year", "ms", "region", "tf")

if (is.null(plan$fsdn_crops_file)) {
  fsdn <- read_fsdn(plan$fsdn_file, c(main_codes, crop_codes), "SE025")
} else {
  fsdn <- read_fsdn(plan$fsdn_file, main_codes, "SE025")
  crops <- read_fsdn(plan$fsdn_crops_file, crop_codes, "SE140")
  # Aggregate rows (EU27_2020, EU-28) are dropped further down anyway; match country rows only.
  crops <- filter(crops, !grepl("EU", ms))
  stopifnot("Duplicate key rows in the crop-components export" = !anyDuplicated(crops[keys]))
  unmatched <- anti_join(filter(fsdn, !grepl("EU", ms)), crops, by = keys)
  cat("Rows of the main export without a match in the crop-components export:", nrow(unmatched), "\n")
  if (nrow(unmatched) > 0) {
    print(utils::head(unmatched[keys], 20))
    stop("The two FSDN exports do not cover the same rows: check years, regions and types of farming.")
  }
  fsdn <- left_join(fsdn, crops, by = keys)
}
cat("FSDN rows:", nrow(fsdn), "| years", paste(range(fsdn$year, na.rm = TRUE), collapse = "-"), "\n")
cat("Types of farming:\n")
print(table(fsdn$tf))

# ---- Countries ----
# Rows repeat each region under aggregate 'Member State' labels (EU27_2020, EU28): keep countries.
ms_key <- distinct(fsdn, ms) |>
  mutate(iso3 = sub("^.*\\(([A-Z]{3})\\).*$", "\\1", ms),
         iso3 = if_else(grepl("^[A-Z]{3}$", iso3), iso3, NA_character_),
         name = trimws(gsub("\\([^)]*\\)", "", ms)),
         geo = coalesce(countrycode::countrycode(iso3, "iso3c", "eurostat", warn = FALSE),
                        countrycode::countrycode(name, "country.name", "eurostat", warn = FALSE)),
         geo = if_else(grepl("EU2[78]|European Union", ms), NA_character_, geo))
cat("\nMember State labels dropped as aggregates or not matched:\n")
print(ms_key$ms[is.na(ms_key$geo)])
stopifnot("Fewer than 20 countries matched: check the Member State column" =
            n_distinct(ms_key$geo, na.rm = TRUE) >= 20)
fsdn <- fsdn |>
  inner_join(select(ms_key, ms, geo), by = "ms") |>
  filter(!is.na(geo))

field <- fsdn |>
  filter(grepl(plan$type_of_farming, tf, ignore.case = TRUE), year %in% yrs)
stopifnot("No field-crop rows: check type_of_farming in 00_meta.yml" = nrow(field) > 0)
stopifnot("Duplicate region-year rows after dropping aggregates" =
            !anyDuplicated(field[c("geo", "region", "year")]))
cat("\nField-crop regions per year (region definitions can change between years):\n")
print(count(field, year))

# ---- Price indices ----
# One series per table: nominal index (p_adj NI where the dimension exists), 2020 base if offered.
# Item codes sit in 'product' (2020-based tables) or 'am_item' (older tables).
item_dim <- function(d) intersect(c("product", "am_item"), names(d))[1]
pick_product <- function(d, patterns, label) {
  v <- item_dim(d)
  items <- distinct(d, code = .data[[v]], lab = .data[[paste0(v, "_label")]])
  for (pattern in patterns) {
    hit <- filter(items, grepl(pattern, lab, ignore.case = TRUE))
    if (nrow(hit) > 1) hit <- slice_min(hit, nchar(lab), n = 1, with_ties = FALSE)
    if (nrow(hit) == 1) break
  }
  if (nrow(hit) != 1) {
    print(as.data.frame(items), row.names = FALSE)
    stop("No item label matches '", paste(patterns, collapse = "' or '"), "' (", label, ")")
  }
  cat(label, ": ", hit$code, " ", hit$lab, "\n", sep = "")
  hit$code
}
one_series <- function(d, prod) {
  d <- d[d[[item_dim(d)]] == prod, ]
  if ("p_adj" %in% names(d)) d <- filter(d, p_adj == "NI")
  u <- intersect(c("I20", "I15", "I10"), unique(d$unit))[1]
  if (is.na(u)) stop("No index unit found; units: ", paste(unique(d$unit), collapse = ", "))
  d |>
    filter(unit == u) |>
    transmute(geo, time = round(time, 2), index = values, unit)
}
p_fert <- pick_product(raw$pi_inq, "^fertilisers and soil improvers", "Fertiliser index")
p_n <- pick_product(raw$pi_inq, c("^nitrogen", "nitrogen"), "Nitrogen fertiliser index (check only)")
p_in1 <- pick_product(raw$pi_ina, "currently consumed", "Current inputs index")
p_inv <- pick_product(raw$pi_ina, "investment", "Investment goods index")
# Older tables call crop output "Total crop, including fruit and vegetables" (AM100000),
# the scope of FSDN SE135.
p_crop <- pick_product(raw$pi_outa, c("^crop (output|products)", "^total crop, including fruit"),
                       "Crop output index")

fert_q <- one_series(raw$pi_inq, p_fert)
n_q <- one_series(raw$pi_inq, p_n)
quarter_change <- function(d) {
  d |>
    group_by(geo) |>
    summarise(base = mean(index[time >= 2024 & time < 2025]),
              target = mean(index[time %in% c(2026, 2026.25)]),
              n_target = sum(time %in% c(2026, 2026.25)),
              yoy_q4_2025 = index[time == 2025.75][1] / index[time == 2024.75][1] - 1,
              .groups = "drop") |>
    mutate(dp = target / base - 1)
}
dp_fert <- quarter_change(fert_q)
dp_n <- quarter_change(n_q)
cat("\nFertiliser price change, mean Q1-Q2 2026 vs 2024 mean (%):\n")
print(dp_fert |>
        mutate(across(c(dp, yoy_q4_2025), ~ round(100 * .x, 1))) |>
        select(geo, dp, n_target, yoy_q4_2025) |>
        as.data.frame(), row.names = FALSE)

# Price check for countries whose index fell (Poland, Bulgaria) against the EU index.
price_check <- bind_rows(mutate(fert_q, index_item = "fertilisers"), mutate(n_q, index_item = "nitrogen")) |>
  filter(geo %in% c("PL", "BG", "EU27_2020"), time >= 2024) |>
  arrange(index_item, geo, time)
cat("\nQuarterly index, PL, BG and EU, 2024 Q1 onwards (time 2024.25 = Q2):\n")
print(as.data.frame(price_check), row.names = FALSE)
readr::write_csv(price_check, "output/tab_price_check.csv")

deflator <- function(d) {
  d |>
    group_by(geo) |>
    mutate(defl = index / index[time == 2020][1]) |>
    ungroup() |>
    filter(time %in% yrs) |>
    transmute(geo, year = as.integer(time), defl)
}
defl <- deflator(one_series(raw$pi_outa, p_crop)) |>
  rename(d_crop = defl) |>
  full_join(rename(deflator(one_series(raw$pi_ina, p_in1)), d_in1 = defl), by = c("geo", "year")) |>
  full_join(rename(deflator(one_series(raw$pi_ina, p_inv)), d_inv = defl), by = c("geo", "year"))

# Countries without a national index take the EU index, flagged.
eu_geo <- intersect(c("EU27_2020", "EU"), unique(defl$geo))[1]
fill_eu <- function(d, value, eu) {
  ok <- unique(d$geo[!is.na(d[[value]])])
  miss <- setdiff(unique(field$geo), ok)
  if (length(miss) && !is.na(eu)) {
    eu_rows <- filter(d, geo == eu)
    d <- bind_rows(filter(d, !geo %in% miss),
                   bind_rows(lapply(miss, function(g) mutate(eu_rows, geo = g))))
  }
  attr(d, "eu_filled") <- miss
  d
}
defl <- fill_eu(defl, "d_crop", eu_geo)
dp_fert <- fill_eu(dp_fert, "dp", eu_geo)
cat("\nCountries using the EU index (deflators):", paste(attr(defl, "eu_filled"), collapse = ", "),
    "\nCountries using the EU index (fertiliser price change):",
    paste(attr(dp_fert, "eu_filled"), collapse = ", "), "\n")

# ---- Real quantities per farm, by year ----
yr <- field |>
  left_join(defl, by = c("geo", "year")) |>
  mutate(n_kg = n_q * 100,                       # SE296 is in quintals (100 kg) per farm
         crop_real = crop / d_crop,
         other = dep / d_inv + (ic - fert) / d_in1,
         dea_ok = if_all(c(n_kg, land, labour, crop_real, other), ~ !is.na(.x) & .x > 0),
         arable = rowSums(cbind(cereals, protein, sugar_beet, oilseeds), na.rm = TRUE))
cat("\nShare of field-crop region-years usable for the DEA:", round(mean(yr$dea_ok), 3), "\n")
cat("Median N per ha (kg):", round(median(yr$n_kg / yr$land, na.rm = TRUE)), "\n")

cat("Arable component values missing in usable region-years:",
    sum(is.na(as.matrix(yr[yr$dea_ok, c("cereals", "protein", "sugar_beet", "oilseeds")]))), "\n")

# Arable share: cereals, protein crops, sugar beet and oilseeds in nominal crop output, summed
# over the usable years (a crop not reported counts as zero).
cells <- yr |>
  filter(dea_ok) |>
  group_by(geo, region) |>
  summarise(n_years = n(),
            arable_share = sum(arable) / sum(crop),
            across(c(n_kg, land, labour, crop_real, other, farms), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop") |>
  filter(n_years >= plan$min_years)

# Burden denominator: mean nominal FNVA over the years observed (one weak year does not set it).
fnva_mean <- yr |>
  filter(!is.na(fnva)) |>
  group_by(geo, region) |>
  summarise(fnva_mean = mean(fnva), fnva_years = n(),
            ffi_mean = mean(ffi, na.rm = TRUE), .groups = "drop")
cells <- left_join(cells, fnva_mean, by = c("geo", "region"))

# Exposure uses the latest year with fertiliser cost, land and crop output.
latest <- yr |>
  filter(!is.na(fert), !is.na(land), land > 0, !is.na(crop), crop > 0) |>
  group_by(geo, region) |>
  slice_max(year, n = 1) |>
  ungroup() |>
  transmute(geo, region, exp_year = year, fert_cost = fert, crop_nom = crop, fnva, ffi,
            land_exp = land)
cells <- left_join(cells, latest, by = c("geo", "region"))

# ---- Climate groups (EEA biogeographical regions, fixed in climate_lookup.csv) ----
lookup <- readr::read_csv("climate_lookup.csv", show_col_types = FALSE)
lookup$row <- seq_len(nrow(lookup))
rule_for <- function(g, reg) {
  rules <- filter(lookup, geo == g)
  if (nrow(rules) == 0) return(NA_integer_)
  pat <- filter(rules, region_pattern != "*")
  if (nrow(pat) == 0) return(rules$row[1])
  hit <- which(vapply(pat$region_pattern, grepl, logical(1), x = tolower(reg), ignore.case = TRUE))
  if (length(hit) == 0) NA_integer_ else pat$row[hit[1]]
}
reg_list <- yr |>
  distinct(geo, region) |>
  mutate(row = mapply(rule_for, geo, region),
         group = lookup$group[row],
         check = lookup$check[row],
         note = lookup$note[row])
readr::write_csv(select(reg_list, -row), "output/tab_regions_climate.csv")
if (anyNA(reg_list$group)) {
  print(filter(reg_list, is.na(group)), n = Inf)
  stop("Regions above have no climate group: add a pattern to climate_lookup.csv before any results.")
}
cat("\nRegions assigned by a rule marked check = TRUE (confirm on the EEA map):\n")
print(reg_list |>
        filter(check) |>
        select(geo, region, group, note) |>
        arrange(geo, region), n = Inf)
cells <- left_join(cells, select(reg_list, geo, region, group), by = c("geo", "region"))
excluded <- filter(cells, group == "EXCLUDE")
cells <- filter(cells, group != "EXCLUDE")

# ---- Selection: farms represented in dropped cells ----
present <- yr |>
  group_by(geo, region) |>
  summarise(farms = mean(farms, na.rm = TRUE), .groups = "drop") |>
  filter(is.finite(farms))
dropped <- present |>
  mutate(kept = paste(geo, region) %in% paste(cells$geo, cells$region)) |>
  group_by(geo) |>
  summarise(farms_total = sum(farms), farms_dropped = sum(farms[!kept]),
            cells_total = n(), cells_dropped = sum(!kept), .groups = "drop") |>
  mutate(share_dropped = farms_dropped / farms_total)
readr::write_csv(dropped, "output/tab_dropped.csv")
cat("\nFarms represented in field-crop cells dropped (missing variables):",
    round(100 * sum(dropped$farms_dropped) / sum(dropped$farms_total), 1), "%\n")

cat("\nCells by climate group (all field-crop cells, and arable-commodity cells):\n")
print(count(cells, group, arable = arable_share >= plan$arable$min_share))
cat("Cells:", nrow(cells), "| countries:", n_distinct(cells$geo), "| NA share:",
    round(mean(is.na(select(cells, n_kg, land, labour, crop_real, other))), 3), "\n")
cat("Units: n_kg kg N per farm; land ha; labour AWU; crop_real and other EUR at 2020 prices per farm\n")

saveRDS(list(cells = cells, dp_fert = dp_fert, dp_n = dp_n, fert_q = fert_q, n_q = n_q, eu_geo = eu_geo,
             excluded = excluded, dropped = dropped,
             products = c(fert = p_fert, n = p_n, in1 = p_in1, inv = p_inv, crop = p_crop),
             eu_filled = list(defl = attr(defl, "eu_filled"), dp = attr(dp_fert, "eu_filled"))),
        "output/cache/analysis.rds")
