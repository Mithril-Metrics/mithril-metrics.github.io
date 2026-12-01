# 02_clean.R — real revenue per hectare and its components ----------------------
# Case: 2026-12-coffee-income-swings (local folder: AgEcon/Issue 8/)
# Input:  output/cache/raw.rds
# Output: output/cache/panel.rds, output/cache/world.rds, output/tab_currency.csv,
#         output/tab_breaks.csv, output/tab_ratio.csv

stopifnot("Run this script from the issue folder (AgEcon/Issue 8)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(tidyr)
})
raw <- readRDS("output/cache/raw.rds")
countries <- raw$countries
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan

# ---- Farmgate price, annual rows only ----
# PP mixes annual and monthly values. SLC (standard local currency) removes currency
# redenominations; use it when it covers every year that LCU covers, else LCU.
pp <- raw$pp |>
  filter(months == "Annual value", !is.na(value)) |>
  left_join(countries, by = c("area" = "fao_name")) |>
  mutate(cur = case_when(grepl("SLC", element) ~ "SLC",
                         grepl("LCU", element) ~ "LCU",
                         grepl("USD", element) ~ "USD",
                         TRUE ~ NA_character_)) |>
  filter(!is.na(cur))

pick <- pp |>
  filter(cur %in% c("SLC", "LCU")) |>
  group_by(iso3) |>
  summarise(lcu_years = list(year[cur == "LCU"]),
            slc_years = list(year[cur == "SLC"]), .groups = "drop") |>
  mutate(n_lcu = lengths(lcu_years),
         n_slc = lengths(slc_years),
         slc_full = mapply(function(l, s) length(s) > 0 && all(l %in% s), lcu_years, slc_years),
         cur = ifelse(slc_full, "SLC", "LCU")) |>
  select(iso3, n_lcu, n_slc, cur)
print(pick)
readr::write_csv(pick, "output/tab_currency.csv")

price <- pp |>
  semi_join(pick, by = c("iso3", "cur")) |>
  transmute(iso3, year, p_local = value, cur)
stopifnot(!anyDuplicated(price[c("iso3", "year")]))

price_usd_fao <- pp |>
  filter(cur == "USD") |>
  transmute(iso3, year, p_usd_fao = value)

# El Salvador adopted the US dollar in 2001. If its series is in LCU, drop 2000 so no
# window spans the colon-dollar change; its prices are then in USD and FX = 1.
slv_cur <- pick$cur[pick$iso3 == "SLV"]
if (length(slv_cur) && slv_cur == "LCU") {
  price <- filter(price, !(iso3 == "SLV" & year < 2001))
}

# ---- Yield (kg/ha), production and imputation flags ----
yield_factor <- function(unit) {
  case_when(unit %in% c("hg/ha", "100 g/ha") ~ 0.1,
            unit == "kg/ha" ~ 1,
            unit == "t/ha" ~ 1000,
            TRUE ~ NA_real_)
}
qcl <- raw$qcl |>
  left_join(countries, by = c("area" = "fao_name"))

yield <- qcl |>
  filter(element == "Yield", !is.na(value)) |>
  transmute(iso3, year, yield = value * yield_factor(unit),
            imputed = flag %in% c("E", "I"))
stopifnot(!anyNA(yield$yield))

weights <- qcl |>
  filter(element == "Production", year %in% 2020:2024) |>
  group_by(iso3) |>
  summarise(prod_t = mean(value, na.rm = TRUE), .groups = "drop")

# ---- CPI and exchange rate ----
wdi <- raw$wdi |>
  transmute(iso3 = iso3c, year, cpi, fx) |>
  mutate(fx = ifelse(iso3 == "SLV", 1, fx))

# ---- Panel ----
# Real revenue per hectare R = (P_local / CPI) * yield. With P_usd = P_local / FX:
# ln R = ln P_usd + ln FX - ln CPI + ln yield, so changes split exactly into world-dollar
# price, exchange rate, inflation and yield.
panel <- price |>
  inner_join(yield, by = c("iso3", "year")) |>
  inner_join(wdi, by = c("iso3", "year")) |>
  left_join(price_usd_fao, by = c("iso3", "year")) |>
  filter(!is.na(cpi), !is.na(fx)) |>
  left_join(select(countries, iso3, fao_name, type, regime), by = "iso3") |>
  arrange(iso3, year) |>
  mutate(p_usd = p_local / fx,
         ln_usd = log(p_usd),
         ln_fx = log(fx),
         ln_cpi = log(cpi / 100),
         ln_y = log(yield),
         ln_r = ln_usd + ln_fx - ln_cpi + ln_y)

# revenue in constant 2024 US dollars per hectare, for policy units
base <- wdi |>
  filter(year == 2024) |>
  transmute(iso3, cpi_2024 = cpi, fx_2024 = fx)
panel <- panel |>
  left_join(base, by = "iso3") |>
  mutate(r_usd24 = p_local / 1000 * yield * (cpi_2024 / cpi) / fx_2024)

# ---- Checks ----
check_panel(panel, id = "iso3", time = "year", vars = c("ln_usd", "ln_fx", "ln_cpi", "ln_y"))
stopifnot(!anyDuplicated(panel[c("iso3", "year")]))
stopifnot(all(is.finite(panel$ln_r)))

cover <- panel |>
  group_by(iso3) |>
  summarise(first = min(year), last = max(year), n = n(),
            share_imputed = mean(imputed), cur = first(cur), .groups = "drop")
print(cover, n = 20)
cat("Units: farmgate price", paste(unique(panel$cur), collapse = "/"),
    "per tonne of green coffee; yield kg/ha; CPI 2010 = 100; FX local currency per USD\n")

# FAO's own USD price against ours: a large gap points to a currency-unit mismatch
fx_check <- panel |>
  filter(!is.na(p_usd_fao)) |>
  group_by(iso3) |>
  summarise(median_ratio = median(p_usd / p_usd_fao), .groups = "drop")
print(fx_check)

# Breaks: logged and kept, never dropped silently
breaks <- panel |>
  group_by(iso3) |>
  mutate(d_p = ln_usd + ln_fx - lag(ln_usd + ln_fx),
         d_y = ln_y - lag(ln_y),
         gap = year - lag(year)) |>
  ungroup() |>
  filter(gap == 1, abs(d_p) > log(3) | abs(d_y) > log(2)) |>
  select(iso3, year, d_p, d_y)
cat("Year-on-year breaks (|d ln P| > ln 3 or |d ln Y| > ln 2):", nrow(breaks), "\n")
print(breaks, n = 50)
readr::write_csv(breaks, "output/tab_breaks.csv")

# ---- World prices and the farmgate-to-world ratio ----
# Pink Sheet prices are $/kg; annual means of complete years only.
world <- raw$pink |>
  filter(!is.na(price)) |>
  mutate(year = as.integer(format(date, "%Y")),
         type = sub("Coffee, ", "", commodity)) |>
  group_by(type, year) |>
  summarise(world_usd_t = mean(price) * 1000, n_months = n(), .groups = "drop")
saveRDS(world, "output/cache/world.rds")

# Countries report farmgate prices for cherry, parchment or green coffee. Levels differ, but
# log changes cancel a fixed basis: only a jump in this ratio would signal a change of definition.
ratio <- panel |>
  left_join(filter(world, n_months == 12), by = c("type", "year")) |>
  group_by(iso3) |>
  mutate(ratio = p_usd / world_usd_t,
         jump = abs(log(ratio) - lag(log(ratio))) > log(1.5) & year - lag(year) == 1) |>
  ungroup() |>
  select(iso3, year, type, p_usd, world_usd_t, ratio, jump)

# Screen (added at P6, see 00_meta.yml): a farmgate price more than a factor of two away
# from the country's usual ratio to the world price points to a change of definition or a
# stale value, not to a real price move. Windows that start or end in such a year are dropped
# in the main results; the unscreened version is kept as a robustness check.
ratio <- ratio |>
  group_by(iso3) |>
  mutate(price_flag = !is.na(ratio) &
           abs(log(ratio / median(ratio, na.rm = TRUE))) > log(plan$price_screen$factor)) |>
  ungroup()
cat("Country-years flagged by the price screen:", sum(ratio$price_flag), "\n")
print(filter(ratio, price_flag) |> select(iso3, year, ratio), n = 50)
panel <- panel |>
  left_join(select(ratio, iso3, year, price_flag), by = c("iso3", "year")) |>
  mutate(price_flag = coalesce(price_flag, FALSE))

ratio_sum <- ratio |>
  group_by(iso3) |>
  summarise(median_ratio = median(ratio, na.rm = TRUE), min_ratio = min(ratio, na.rm = TRUE),
            max_ratio = max(ratio, na.rm = TRUE), n_jumps = sum(jump, na.rm = TRUE),
            n_flagged = sum(price_flag), .groups = "drop")
print(ratio_sum, n = 20)
readr::write_csv(ratio, "output/tab_ratio.csv")

# Real farmgate price alone, for the 2022-2025 change where yields are not yet published
price_real <- price |>
  inner_join(wdi, by = c("iso3", "year")) |>
  filter(!is.na(cpi), !is.na(fx)) |>
  mutate(ln_p_real = log(p_local) - log(cpi / 100))

saveRDS(list(panel = panel, price_real = price_real, weights = weights,
             ratio_sum = ratio_sum, cover = cover),
        "output/cache/panel.rds")
