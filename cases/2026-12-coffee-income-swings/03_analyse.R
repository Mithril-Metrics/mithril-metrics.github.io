# 03_analyse.R — three-year revenue swings, their split and key numbers ---------
# Case: 2026-12-coffee-income-swings (local folder: AgEcon/Issue 8/)
# Input:  output/cache/panel.rds, output/cache/world.rds
# Output: output/key_numbers.csv, output/tab_country.csv, output/tab_robustness.csv,
#         output/cache/results.rds, output/sessionInfo.txt

stopifnot("Run this script from the issue folder (AgEcon/Issue 8)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(tidyr)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
plan <- meta$plan
set.seed(plan$seed)
kn_file <- "output/key_numbers.csv"

d <- readRDS("output/cache/panel.rds")
panel <- d$panel
world <- readRDS("output/cache/world.rds")
no_split <- unlist(plan$exclude_from_split)   # imputed yields, fixed at P4
end_max <- plan$last_end_year
fall <- log(1 - plan$fall_threshold)
use_screen <- isTRUE(plan$price_screen$use)
doubtful <- plan$doubtful_years
min_win <- plan$min_windows_for_interval

# ---- Windows ----
# h-year change ending in year t, only where both t and t - h are observed.
# a = dollar farmgate price (P_local / FX), b = exchange rate net of inflation, y = yield;
# a + b + y = change in ln R. screen = TRUE drops windows that start or end in a year flagged by the price screen (02_clean.R).
windows <- function(df, h, lag_y = 0, screen = use_screen) {
  df <- df |>
    select(iso3, year, ln_usd, ln_fx, ln_cpi, ln_y, r_usd24, price_flag)
  if (lag_y > 0) {
    y_lag <- transmute(df, iso3, year = year + lag_y, ln_y_used = ln_y)
    df <- df |>
      select(-ln_y) |>
      inner_join(y_lag, by = c("iso3", "year")) |>
      rename(ln_y = ln_y_used)
  }
  start <- transmute(df, iso3, year = year + h, ln_usd0 = ln_usd, ln_fx0 = ln_fx,
                     ln_cpi0 = ln_cpi, ln_y0 = ln_y, r_usd0 = r_usd24, flag0 = price_flag)
  df |>
    inner_join(start, by = c("iso3", "year")) |>
    filter(year - h >= 2000, year <= end_max) |>
    filter(!screen | !(price_flag | flag0)) |>
    transmute(iso3, end = year,
              a = ln_usd - ln_usd0,
              b = (ln_fx - ln_fx0) - (ln_cpi - ln_cpi0),
              y = ln_y - ln_y0,
              r = a + b + y,
              r_usd_change = r_usd24 - r_usd0)
}

# Variance split of r = p + y with p = a + b. RR: share of the variance that disappears
# if the real local price is fixed (only y remains); RR_USD: if only the dollar price is
# fixed (b + y remain).
# RR < 0 means fixing the price would raise revenue risk: the harvest-price hedge would be lost.
split_stats <- function(a, b, y) {
  p <- a + b
  r <- p + y
  v <- var(r)
  c(price_share = var(p) / v,
    yield_share = var(y) / v,
    cov_share = 2 * cov(p, y) / v,
    usd_share = var(a) / v,
    fxinf_share = var(b) / v,
    cov_ab_share = 2 * cov(a, b) / v,
    rr = 1 - var(y) / v,
    rr_usd = 1 - var(b + y) / v,
    cor_py = cor(p, y))
}

swing_stats <- function(r) {
  c(n = length(r),
    median = median(r),
    p10 = unname(quantile(r, 0.1)),
    worst = min(r),
    share30 = mean(r < fall))
}

pct <- function(x) 100 * (exp(x) - 1)

country_table <- function(w, split_countries) {
  sw <- w |>
    group_by(iso3) |>
    summarise(as_tibble(as.list(swing_stats(r))),
              worst_end = end[which.min(r)],
              p10_usd = unname(quantile(r_usd_change, 0.1)),
              worst_usd = min(r_usd_change),
              .groups = "drop")
  sp <- w |>
    filter(iso3 %in% split_countries) |>
    group_by(iso3) |>
    summarise(as_tibble(as.list(split_stats(a, b, y))), .groups = "drop")
  left_join(sw, sp, by = "iso3")
}

all_iso <- sort(unique(panel$iso3))
split_iso <- setdiff(all_iso, no_split)

w3 <- windows(panel, plan$horizon)
tab <- country_table(w3, split_iso)
print(tab, width = Inf)

# ---- Bootstrap ----
# Resample blocks of calendar years jointly for all countries (shocks are common across
# countries within a year), rebuild each country's annual changes and its h-year sums.
annual <- panel |>
  group_by(iso3) |>
  arrange(year, .by_group = TRUE) |>
  mutate(gap = year - lag(year),
         flag = price_flag | lag(price_flag),
         a1 = ln_usd - lag(ln_usd),
         b1 = (ln_fx - lag(ln_fx)) - (ln_cpi - lag(ln_cpi)),
         y1 = ln_y - lag(ln_y)) |>
  ungroup() |>
  filter(gap == 1, year <= end_max, !use_screen | !flag) |>
  select(iso3, year, a1, b1, y1)

years <- sort(unique(annual$year))
block <- plan$bootstrap$block_length
B <- plan$bootstrap$draws
starts <- years[seq_len(length(years) - block + 1)]
by_iso <- split(annual, annual$iso3)
h <- plan$horizon

roll <- function(x, h) {
  n <- length(x)
  if (n < h) return(numeric(0))
  vapply(seq_len(n - h + 1), function(i) sum(x[i:(i + h - 1)]), numeric(1))
}

boot_once <- function() {
  s <- sample(starts, ceiling(length(years) / block), replace = TRUE)
  yrs <- head(as.vector(outer(0:(block - 1), s, "+")), length(years))
  out <- lapply(names(by_iso), function(iso) {
    x <- by_iso[[iso]]
    x <- x[match(yrs, x$year), ]
    x <- x[!is.na(x$year), ]
    a <- roll(x$a1, h)
    b <- roll(x$b1, h)
    y <- roll(x$y1, h)
    if (length(a) < 8) return(NULL)
    st <- c(p10 = unname(quantile(a + b + y, 0.1)), share30 = mean(a + b + y < fall))
    if (iso %in% split_iso) st <- c(st, split_stats(a, b, y)[c("price_share", "rr", "rr_usd")])
    tibble(iso3 = iso, stat = names(st), value = unname(st))
  })
  bind_rows(out)
}

draws <- bind_rows(lapply(seq_len(B), function(i) mutate(boot_once(), draw = i)))
ci_country <- draws |>
  group_by(iso3, stat) |>
  summarise(lo = quantile(value, 0.025, na.rm = TRUE),
            hi = quantile(value, 0.975, na.rm = TRUE), .groups = "drop")
# Median intervals only from draws in which every country returns, so each median is taken
# over the same set of countries as the point estimate.
n_expected <- c(p10 = length(all_iso), share30 = length(all_iso), price_share = length(split_iso),
                rr = length(split_iso), rr_usd = length(split_iso))
dropout <- draws |>
  distinct(draw, iso3) |>
  count(iso3, name = "draws_in") |>
  right_join(tibble(iso3 = all_iso), by = "iso3") |>
  mutate(draws_in = coalesce(draws_in, 0L), share_out = 1 - draws_in / B)
print(dropout)
readr::write_csv(dropout, "output/tab_bootstrap_dropout.csv")
ci_median <- draws |>
  group_by(draw, stat) |>
  filter(n() == n_expected[stat[1]]) |>
  summarise(med = median(value, na.rm = TRUE), .groups = "drop") |>
  group_by(stat) |>
  summarise(lo = quantile(med, 0.025, na.rm = TRUE),
            hi = quantile(med, 0.975, na.rm = TRUE), .groups = "drop")
print(ci_median)

# ---- Cross-country medians (equal weights) and production-weighted median ----
wmedian <- function(x, w) {
  o <- order(x)
  x <- x[o]
  w <- w[o] / sum(w[o])
  x[which(cumsum(w) >= 0.5)[1]]
}
split_tab <- filter(tab, iso3 %in% split_iso) |>
  left_join(d$weights, by = "iso3")
med <- list(
  p10 = median(tab$p10),
  share30 = median(tab$share30),
  worst = median(tab$worst),
  p10_usd = median(tab$p10_usd),
  price_share = median(split_tab$price_share),
  yield_share = median(split_tab$yield_share),
  cov_share = median(split_tab$cov_share),
  usd_share = median(split_tab$usd_share),
  fxinf_share = median(split_tab$fxinf_share),
  rr = median(split_tab$rr),
  rr_usd = median(split_tab$rr_usd),
  rr_w = wmedian(split_tab$rr, split_tab$prod_t)
)
ci <- function(s) unlist(ci_median[ci_median$stat == s, c("lo", "hi")])

# ---- Robustness: horizons 2 and 4, yield lagged one year ----
robust <- bind_rows(lapply(list(
  list(label = "h = 2", h = 2, lag = 0, screen = use_screen),
  list(label = "h = 3 (main)", h = 3, lag = 0, screen = use_screen),
  list(label = "h = 4", h = 4, lag = 0, screen = use_screen),
  list(label = "h = 3, yield lagged one year", h = 3, lag = 1, screen = use_screen),
  list(label = "h = 3, no price screen", h = 3, lag = 0, screen = FALSE)
), function(s) {
  t <- country_table(windows(panel, s$h, s$lag, s$screen), split_iso)
  ts <- filter(t, iso3 %in% split_iso)
  tibble(spec = s$label,
         p10_pct = pct(median(t$p10)),
         share30 = 100 * median(t$share30),
         price_share = 100 * median(ts$price_share),
         cov_share = 100 * median(ts$cov_share),
         rr = 100 * median(ts$rr),
         rr_usd = 100 * median(ts$rr_usd))
}))
print(robust)
readr::write_csv(robust, "output/tab_robustness.csv")

# ---- Recent prices: real farmgate 2022-2025 and world prices in 2026 ----
# FAOSTAT publishes 2025 farmgate prices only as monthly values so far: skip if no annual value.
pr <- d$price_real
recent <- pr |>
  filter(year %in% c(2022, 2025)) |>
  select(iso3, year, ln_p_real) |>
  pivot_wider(names_from = year, values_from = ln_p_real, names_prefix = "y")
if (all(c("y2022", "y2025") %in% names(recent))) {
  recent <- recent |>
    filter(!is.na(y2022), !is.na(y2025)) |>
    mutate(change_pct = pct(y2025 - y2022))
} else {
  message("No annual farmgate prices for 2025 yet: 2022-2025 change skipped.")
  recent <- tibble(iso3 = character(), change_pct = numeric())
}
print(recent)

w2325 <- world |>
  filter(year %in% c(2023, 2025), n_months == 12) |>
  select(type, year, world_usd_t) |>
  pivot_wider(names_from = year, values_from = world_usd_t, names_prefix = "y") |>
  mutate(change_pct = 100 * (y2025 / y2023 - 1))
w26 <- world |>
  filter(year %in% c(2025, 2026)) |>
  select(type, year, world_usd_t, n_months) |>
  pivot_wider(names_from = year, values_from = c(world_usd_t, n_months)) |>
  mutate(change_pct = 100 * (world_usd_t_2026 / world_usd_t_2025 - 1))
print(w26)

# ---- Tables ----
tab_out <- tab |>
  left_join(select(d$cover, iso3, first, last, share_imputed, cur), by = "iso3") |>
  left_join(distinct(panel, iso3, country = fao_name, regime), by = "iso3") |>
  left_join(pivot_wider(ci_country, names_from = stat, values_from = c(lo, hi)), by = "iso3") |>
  mutate(in_split = iso3 %in% split_iso,
         across(starts_with("lo_") | starts_with("hi_"), ~ ifelse(n < min_win, NA, .x)),
         across(c(median, p10, worst), pct),
         share30 = 100 * share30,
         across(any_of(c("price_share", "yield_share", "cov_share", "usd_share", "fxinf_share",
                         "cov_ab_share", "rr", "rr_usd", "lo_price_share", "hi_price_share",
                         "lo_rr", "hi_rr", "lo_rr_usd", "hi_rr_usd")), ~ 100 * .x),
         across(any_of(c("lo_p10", "hi_p10")), pct),
         across(any_of(c("lo_share30", "hi_share30")), ~ 100 * .x)) |>
  relocate(country, iso3, regime, cur, first, last, share_imputed, in_split)
# Listed by region, never ranked: coffee types, quality and price stage differ across countries
region_order <- c("BRA", "COL", "CRI", "HND", "MEX", "PER", "SLV", "CIV", "KEN", "IDN", "VNM")
tab_out <- tab_out |>
  select(-regime) |>
  arrange(match(iso3, region_order))
readr::write_csv(tab_out, "output/tab_country.csv")
saveRDS(list(w3 = w3, tab = tab_out, robust = robust, ci_median = ci_median,
             recent = recent, w26 = w26), "output/cache/results.rds")

# ---- Key numbers ----
src <- "FAOSTAT PP and QCL, WDI; Mithril Metrics calculation"
kn_reset(kn_file)
kn_add("n_countries", length(all_iso), "countries", 0, "Countries in the sample", src,
       file = kn_file)
kn_add("n_split", length(split_iso), "countries", 0,
       "Countries in the price-yield split (imputed yields excluded)", src, file = kn_file)
kn_add("first_year", 2000, "", 0, "First year of the sample", src, big_mark = "",
       file = kn_file)
kn_add("last_end", end_max, "", 0, "Last window end-year", src, big_mark = "",
       file = kn_file)
kn_add("n_windows", nrow(w3), "windows", 0, "Country three-year windows, main sample", src,
       file = kn_file)
kn_add("med_p10_pct", pct(med$p10), "%", 0,
       paste("Median across countries of the 10th-percentile three-year change",
             "in real gross revenue per ha"),
       src, file = kn_file)
kn_add("med_p10_lo", pct(ci("p10")[1]), "%", 0, "95% bootstrap interval, lower", src,
       file = kn_file)
kn_add("med_p10_hi", pct(ci("p10")[2]), "%", 0, "95% bootstrap interval, upper", src,
       file = kn_file)
kn_add("med_share30", 100 * med$share30, "%", 0,
       "Median share of three-year windows with a fall in real revenue per ha of more than 30%",
       src, file = kn_file)
kn_add("n_with_fall30", sum(tab$worst < fall), "countries", 0,
       "Countries with at least one three-year fall of more than 30%", src, file = kn_file)
# The same count without windows that start or end in a doubtful year (named in a caveat)
is_doubtful <- function(iso, yr) {
  mapply(function(i, y) y %in% unlist(doubtful[[i]]), iso, yr)
}
w3_strict <- filter(w3, !is_doubtful(iso3, end), !is_doubtful(iso3, end - h))
strict <- w3_strict |>
  group_by(iso3) |>
  summarise(worst = min(r), .groups = "drop")
kn_add("n_with_fall30_strict", sum(strict$worst < fall), "countries", 0,
       "Countries with a fall of more than 30%, without windows touching doubtful years",
       src, file = kn_file)
kn_add("n_worst_2000_03", sum(tab$worst_end == 2003), "countries", 0,
       "Countries whose worst three-year window is 2000-03", src, file = kn_file)
kn_add("n_worst_2011_14", sum(tab$worst_end %in% 2014), "countries", 0,
       "Countries whose worst three-year window is 2011-14", src, file = kn_file)
kn_add("med_worst_pct", pct(med$worst), "%", 0,
       "Median across countries of the worst three-year change", src, file = kn_file)
kn_add("med_p10_usd", med$p10_usd, "USD/ha", 0,
       "Median 10th-percentile three-year change in gross revenue, constant 2024 USD per ha",
       src, file = kn_file)
kn_add("med_price_share", 100 * med$price_share, "%", 0,
       "Median share of the variance of three-year revenue changes due to the real price", src,
       file = kn_file)
kn_add("med_yield_share", 100 * med$yield_share, "%", 0, "Median yield share of the variance", src,
       file = kn_file)
kn_add("med_cov_share", 100 * med$cov_share, "%", 0, "Median price-yield covariance share", src,
       file = kn_file)
kn_add("med_usd_share", 100 * med$usd_share, "%", 0,
       "Median variance share of the dollar farmgate price", src, file = kn_file)
kn_add("med_fxinf_share", 100 * med$fxinf_share, "%", 0,
       "Median variance share of the exchange rate net of inflation", src, file = kn_file)
kn_add("med_rr", 100 * med$rr, "%", 0,
       "Median share of three-year revenue variance removed if the real local price were fixed",
       src, file = kn_file)
kn_add("med_rr_lo", 100 * ci("rr")[1], "%", 0, "95% bootstrap interval, lower", src, file = kn_file)
kn_add("med_sd_cut", 100 * (1 - sqrt(1 - med$rr)), "%", 0,
       "Median RR expressed as the cut in the standard deviation of three-year changes",
       src, file = kn_file)
kn_add("med_rr_hi", 100 * ci("rr")[2], "%", 0, "95% bootstrap interval, upper", src, file = kn_file)
kn_add("med_rr_usd", 100 * med$rr_usd, "%", 0,
       "Median share of three-year revenue variance removed if only the dollar price were fixed",
       src, file = kn_file)
kn_add("med_rr_usd_lo", 100 * ci("rr_usd")[1], "%", 0, "95% bootstrap interval, lower", src,
       file = kn_file)
kn_add("med_rr_usd_hi", 100 * ci("rr_usd")[2], "%", 0, "95% bootstrap interval, upper", src,
       file = kn_file)
kn_add("med_rr_weighted", 100 * med$rr_w, "%", 0,
       "Production-weighted median of RR (2020-2024 output)", src, file = kn_file)
kn_add("n_flagged_years", sum(panel$price_flag), "country-years", 0,
       "Country-years flagged by the farmgate-to-world price screen", src, file = kn_file)
unscreened <- filter(robust, spec == "h = 3, no price screen")
kn_add("unscreened_p10_pct", unscreened$p10_pct, "%", 0,
       "Median 10th-percentile three-year change, without the price screen", src, file = kn_file)
kn_add("unscreened_rr", unscreened$rr, "%", 0, "Median RR without the price screen", src,
       file = kn_file)
for (iso in intersect(c("BRA", "VNM"), split_iso)) {
  kn_add(paste0("cov_share_", tolower(iso)), 100 * tab$cov_share[tab$iso3 == iso], "%", 0,
         paste("Price-yield covariance share,", iso), src, file = kn_file)
}
kn_add("n_rr_majority", sum(split_tab$rr > 0.5), "countries", 0,
       "Countries where a fixed local price would remove more than half of the three-year swings",
       src, file = kn_file)

# Country by country, for the step-by-step text: each country against its own history
for (i in seq_len(nrow(tab))) {
  iso <- tolower(tab$iso3[i])
  kn_add(paste0("worst_pct_", iso), pct(tab$worst[i]), "%", 0,
         paste("Worst three-year change,", tab$iso3[i]), src, file = kn_file)
  kn_add(paste0("worst_end_", iso), tab$worst_end[i], "", 0,
         paste("End year of the worst three-year window,", tab$iso3[i]), src, big_mark = "",
         file = kn_file)
  kn_add(paste0("p10_pct_", iso), pct(tab$p10[i]), "%", 0,
         paste("10th-percentile three-year change,", tab$iso3[i]), src, file = kn_file)
  kn_add(paste0("share30_", iso), 100 * tab$share30[i], "%", 0,
         paste("Share of windows with a fall of more than 30%,", tab$iso3[i]), src, file = kn_file)
  kn_add(paste0("n_windows_", iso), tab$n[i], "windows", 0,
         paste("Three-year windows,", tab$iso3[i]), src, file = kn_file)
  if (tab$iso3[i] %in% split_iso) {
    kn_add(paste0("rr_", iso), 100 * tab$rr[i], "%", 0,
           paste("Share of swings removed by a fixed local price,", tab$iso3[i]), src,
           file = kn_file)
    kn_add(paste0("rr_usd_", iso), 100 * tab$rr_usd[i], "%", 0,
           paste("Share of swings removed by a fixed dollar price,", tab$iso3[i]), src,
           file = kn_file)
    kn_add(paste0("price_share_", iso), 100 * tab$price_share[i], "%", 0,
           paste("Price share of the variance of three-year changes,", tab$iso3[i]), src,
           file = kn_file)
  }
}
for (i in seq_len(nrow(recent))) {
  kn_add(paste0("real_price_2022_2025_", tolower(recent$iso3[i])), recent$change_pct[i], "%", 0,
         paste("Real farmgate price change 2022-2025,", recent$iso3[i]), src, file = kn_file)
}
for (i in seq_len(nrow(w26))) {
  tp <- tolower(w26$type[i])
  kn_add(paste0("world_", tp, "_2026_vs_2025"), w26$change_pct[i], "%", 0,
         paste0("World ", w26$type[i], " price, 2026 average to date vs 2025 (",
                w26$n_months_2026[i], " months of 2026)"),
         "World Bank Pink Sheet, nominal USD", file = kn_file)
}

for (i in seq_len(nrow(w2325))) {
  kn_add(paste0("world_", tolower(w2325$type[i]), "_2025_vs_2023"), w2325$change_pct[i], "%", 0,
         paste("World", w2325$type[i], "price, 2025 average vs 2023 average"),
         "World Bank Pink Sheet, nominal USD", file = kn_file)
}

print(kn_read(kn_file), n = 60)
write_session_info("output")
