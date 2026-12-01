# 04_figures.R — two figures, each country read against its own history ---------
# Case: 2026-12-coffee-income-swings (local folder: AgEcon/Issue 8/)
# Input:  output/cache/panel.rds, output/cache/results.rds, output/key_numbers.csv
# Output: output/fig1_hero.png/.svg, output/fig2_fixed_price.png/.svg

stopifnot("Run this script from the issue folder (AgEcon/Issue 8)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
kn_file <- "output/key_numbers.csv"
k <- function(key, ...) kn(key, file = kn_file, ...)
d <- readRDS("output/cache/panel.rds")
res <- readRDS("output/cache/results.rds")
raw <- readRDS("output/cache/raw.rds")
tab <- res$tab
accessed <- raw$accessed
src_fao <- "FAOSTAT Producer Prices and Crops (Coffee, green); World Bank WDI (CPI, exchange rate)"
wrap <- function(x, n) {
  lines <- unlist(strsplit(x, "\n"))
  paste(unlist(lapply(lines, strwrap, width = n)), collapse = "\n")
}

# Countries are not ranked against each other: types, quality and price stage differ.
# They are grouped by region and read against their own history.
regions <- tibble::tribble(
  ~iso3, ~region,
  "BRA", "Latin America", "COL", "Latin America", "CRI", "Latin America",
  "HND", "Latin America", "MEX", "Latin America", "PER", "Latin America",
  "SLV", "Latin America", "CIV", "Africa", "KEN", "Africa", "IDN", "Asia", "VNM", "Asia"
)
names_tab <- distinct(tab, iso3, country, in_split) |>
  left_join(regions, by = "iso3") |>
  mutate(region = factor(region, levels = c("Latin America", "Africa", "Asia"))) |>
  arrange(region, country)

# ---- Figure 1 (hero): each country's revenue path and its worst three-year fall ----
# Index: real gross revenue per ha relative to the country's own 2000-2024 average (= 100).
# Lines break at flagged years (open circles), so a doubtful price never looks like a crash.
names_tab <- names_tab |>
  left_join(select(tab, iso3, n), by = "iso3") |>
  mutate(panel = paste0(country, ifelse(in_split, "", "*"), "\n", n, " three-year windows"))
path <- d$panel |>
  group_by(iso3) |>
  mutate(index = 100 * exp(ln_r) / mean(exp(ln_r))) |>
  ungroup() |>
  select(iso3, year, index, price_flag) |>
  complete(iso3, year = 2000:2024) |>
  left_join(select(names_tab, iso3, panel, region, country), by = "iso3") |>
  mutate(panel = factor(panel, levels = names_tab$panel),
         line = ifelse(price_flag %in% TRUE, NA, index))

worst <- tab |>
  transmute(iso3, end = worst_end, start = worst_end - meta$plan$horizon, worst) |>
  left_join(select(path, iso3, year, y_end = index, panel), by = c("iso3", "end" = "year")) |>
  left_join(select(path, iso3, year, y_start = index), by = c("iso3", "start" = "year")) |>
  mutate(label = paste0(sprintf("%+.0f%%", worst), "\n", start, "-", substr(end, 3, 4)),
         # put the label on the side away from the arrow
         lab_x = ifelse(end >= 2012, 2000, 2024),
         lab_h = ifelse(end >= 2012, 0, 1))

p1 <- ggplot(path, aes(x = year, y = index)) +
  geom_hline(yintercept = 100, linewidth = 0.3, colour = "grey60") +
  geom_line(aes(y = line), colour = "#2f5d8a", linewidth = 0.7, na.rm = TRUE) +
  geom_point(data = filter(path, price_flag), shape = 21, fill = "white", colour = "grey45",
             size = 1.8) +
  geom_segment(data = worst, aes(x = start, xend = end, y = y_start, yend = y_end),
               colour = "#c8553d", linewidth = 1.3,
               arrow = arrow(length = unit(0.12, "cm"), type = "closed")) +
  geom_text(data = worst, aes(x = lab_x, y = Inf, label = label, hjust = lab_h), vjust = 1.2,
            size = 2.8, colour = "#c8553d", lineheight = 0.9) +
  facet_wrap(~ panel, ncol = 4) +
  scale_x_continuous(breaks = c(2000, 2010, 2020)) +
  labs(
    title = wrap(paste0("In ", k("n_with_fall30_strict"), " of ", k("n_countries"),
                        " coffee-producing countries, revenue per hectare fell by more than ",
                        100 * meta$plan$fall_threshold, "% within three years at least once"), 62),
    subtitle = wrap(paste0("Real gross coffee revenue per hectare, each country against its own ",
                           "2000-2024 average (= 100). Red arrow: the country's worst three-year ",
                           "fall. Most worst falls are 2000-03 (end of the 1999-2002 price crisis) ",
                           "or 2011-14 (price fall; leaf rust in Central America and Peru). ",
                           k("n_with_fall30"), " of ", k("n_countries"),
                           " if Colombia's doubtful 2020 price is taken at face value."), 95),
    x = "Year",
    y = "Revenue per hectare (own average = 100)",
    caption = wrap(source_caption(src_fao, accessed = accessed,
                                  note = paste("Before costs, national averages, after inflation.",
                                               "* Yields mostly estimated by FAO. Open circles:",
                                               "farmgate price flagged by the data screen, not",
                                               "used as a window start or end. Gaps: no data.")),
                   125)
  ) +
  theme_ac(base_size = 11) +
  theme(panel.spacing = unit(0.8, "lines"))
save_fig(p1, "fig1_hero", height_px = 1400)

# ---- Figure 2: how much of each country's own swings a fixed price would remove ----
# RR: fixed local price (only yield swings remain). RR_USD: fixed dollar price (exchange rate,
# inflation and yield swings remain). Lines: 95% intervals from the joint block bootstrap.
f2 <- tab |>
  filter(in_split) |>
  select(iso3, rr, rr_usd, lo_rr, hi_rr, lo_rr_usd, hi_rr_usd) |>
  inner_join(names_tab, by = "iso3") |>
  arrange(region, country) |>
  mutate(pos = -(row_number() + 0.8 * (as.integer(region) - 1)))
f2_long <- bind_rows(
  transmute(f2, pos = pos + 0.15, fix = "Fixed local price", value = rr, lo = lo_rr, hi = hi_rr),
  transmute(f2, pos = pos - 0.15, fix = "Fixed dollar farmgate price", value = rr_usd,
            lo = lo_rr_usd, hi = hi_rr_usd)
) |>
  mutate(fix = factor(fix, levels = c("Fixed local price", "Fixed dollar farmgate price")),
         cut = lo < -100,
         lo = pmax(lo, -100))
region_lab <- f2 |>
  group_by(region) |>
  summarise(pos = max(pos) + 0.6, .groups = "drop")

p2 <- ggplot(f2_long, aes(y = pos)) +
  geom_vline(xintercept = c(0, 100), linewidth = 0.3, colour = "grey60") +
  geom_vline(xintercept = 50, linewidth = 0.3, linetype = "dashed", colour = "grey60") +
  geom_linerange(aes(xmin = lo, xmax = hi, colour = fix), linewidth = 0.8) +
  geom_point(data = filter(f2_long, cut), aes(x = -100, colour = fix), shape = "<", size = 3.5,
             show.legend = FALSE) +
  geom_point(aes(x = value, colour = fix, shape = fix), size = 3) +
  geom_text(data = region_lab, aes(x = -Inf, y = pos, label = region), hjust = 0,
            fontface = "bold", size = 3.4, colour = "grey25") +
  scale_y_continuous(breaks = f2$pos, labels = f2$country, expand = expansion(add = 0.6)) +
  scale_x_continuous(limits = c(-100, 100)) +
  scale_colour_ac(name = NULL) +
  scale_shape_manual(values = c(18, 5), name = NULL) +
  labs(
    title = wrap(paste0("Holding the real local price constant would have removed about ",
                        k("med_rr", unit = TRUE), " of the variance of three-year revenue ",
                        "changes in the median country"), 62),
    subtitle = wrap(paste0("95% interval ", k("med_rr_lo"), "-", k("med_rr_hi", unit = TRUE),
                           ", roughly cutting a typical swing by ", k("med_sd_cut", unit = TRUE),
                           ". Country estimates are imprecise. A constant dollar farmgate price ",
                           "still leaves exchange-rate and inflation swings."), 95),
    x = "Share of the variance of the country's own three-year changes removed (%)",
    y = "Country",
    caption = wrap(source_caption(src_fao, accessed = accessed,
                                  note = paste("Lines: 95% bootstrap intervals; '<' marks an",
                                               "interval cut at -100%. Below 0: fixing the price",
                                               "would have increased swings, because yields",
                                               "(local price) or the exchange rate (dollar price)",
                                               "moved against the price. Countries with mostly",
                                               "estimated yields left out.")), 125)
  ) +
  theme_ac(base_size = 12, grid = "x") +
  theme(legend.position = "top")
save_fig(p2, "fig2_fixed_price", height_px = 1300)
message("Figures written to output/.")
