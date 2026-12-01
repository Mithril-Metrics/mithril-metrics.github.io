# 04_figures.R — two figures; titles take their numbers from key_numbers.csv ------
# Case: 2026-12-coffee-income-swings (local folder: AgEcon/Issue 8/)
# Input:  output/cache/results.rds, output/key_numbers.csv
# Output: output/fig1_hero.png/.svg, output/fig2_split.png/.svg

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
res <- readRDS("output/cache/results.rds")
raw <- readRDS("output/cache/raw.rds")
tab <- res$tab
accessed <- raw$accessed
src_fao <- "FAOSTAT Producer Prices and Crops (Coffee, green); World Bank WDI (CPI, exchange rate)"
wrap <- function(x, n) {
  lines <- unlist(strsplit(x, "\n"))
  paste(unlist(lapply(lines, strwrap, width = n)), collapse = "\n")
}

# ---- Figure 1 (hero): three-year swings by country ----
# Imputed yields are marked: their revenue swings are shown but not split into price and yield.
f1 <- tab |>
  mutate(label = paste0(country, ifelse(in_split, "", "*"), "\n", regime),
         label = reorder(label, -p10)) |>
  select(label, median, p10, worst, worst_end)
f1_long <- f1 |>
  pivot_longer(c(median, p10, worst), names_to = "stat", values_to = "value") |>
  mutate(stat = factor(stat, levels = c("median", "p10", "worst"),
                       labels = c("Typical (median)", "One period in ten (10th percentile)",
                                  "Worst three-year period")))

med_p10 <- with(kn_read(kn_file), value[key == "med_p10_pct"])
swing <- if (med_p10 < 0) {
  paste0("fell by ", k("med_p10_pct", abs = TRUE, unit = TRUE), " or more")
} else {
  paste0("changed by ", k("med_p10_pct", sign = TRUE, unit = TRUE), " or less")
}
p1 <- ggplot(f1_long, aes(x = value, y = label)) +
  geom_vline(xintercept = 0, linewidth = 0.4, colour = "grey40") +
  geom_vline(xintercept = -100 * meta$plan$fall_threshold, linewidth = 0.3,
             linetype = "dashed", colour = "grey55") +
  geom_line(aes(group = label), colour = "grey75", linewidth = 0.6) +
  geom_point(aes(colour = stat, shape = stat), size = 3) +
  geom_text(data = f1, aes(x = worst, y = label, label = worst_end),
            nudge_y = 0.32, size = 3, colour = "grey30") +
  scale_colour_ac(name = NULL) +
  scale_shape_manual(values = c(16, 17, 4), name = NULL) +
  labs(
    title = wrap(paste0("In one three-year period in ten, real coffee revenue per hectare ",
                        swing, " in the median country"), 62),
    subtitle = wrap(paste0(k("n_countries"), " producing countries, three-year windows ending ",
                           as.integer(k("first_year")) + 3, "-", k("last_end"),
                           ". Gross revenue before costs, national averages. ",
                           "Year label: end of the worst period."), 95),
    x = "Three-year change in real gross coffee revenue per hectare (%)",
    y = "Country and how its farmgate price is set",
    caption = wrap(source_caption(src_fao, accessed = accessed,
                                  note = paste("* Yields mostly estimated by FAO, not used in",
                                               "Figure 2. Dashed line: a 30% fall.")),
                   120)
  ) +
  theme_ac(base_size = 12, grid = "x") +
  theme(legend.position = "top")
save_fig(p1, "fig1_hero", height_px = 1250)

# ---- Figure 2: what a fixed price would remove ----
comp <- tab |>
  filter(in_split) |>
  select(country, usd_share, fxinf_share, cov_ab_share, yield_share, cov_share, rr, rr_usd) |>
  mutate(country = reorder(country, rr))
comp_long <- comp |>
  pivot_longer(c(usd_share, fxinf_share, cov_ab_share, yield_share, cov_share),
               names_to = "part", values_to = "share") |>
  mutate(part = factor(part,
                       levels = c("usd_share", "fxinf_share", "cov_ab_share", "yield_share",
                                  "cov_share"),
                       labels = c("World dollar price", "Exchange rate net of inflation",
                                  "Dollar price x exchange rate (covariance)", "Yield",
                                  "Price x yield (covariance)")))
marks <- comp |>
  select(country, rr, rr_usd) |>
  pivot_longer(c(rr, rr_usd), names_to = "fix", values_to = "value") |>
  mutate(fix = factor(fix, levels = c("rr", "rr_usd"),
                      labels = c("Risk removed by a fixed local price",
                                 "Risk removed by a fixed dollar price")))

p2 <- ggplot(comp_long, aes(x = share, y = country)) +
  geom_col(aes(fill = part), width = 0.7) +
  geom_vline(xintercept = 0, linewidth = 0.4, colour = "grey40") +
  geom_point(data = marks, aes(x = value, y = country, shape = fix), size = 3, colour = "grey10") +
  scale_fill_ac(name = NULL) +
  scale_shape_manual(values = c(18, 5), name = NULL) +
  labs(
    title = wrap(paste0("Fixing the local price would have removed ", k("med_rr", unit = TRUE),
                        " of three-year revenue variance in the median country"), 62),
    subtitle = wrap(paste0("Fixing only the dollar price: ", k("med_rr_usd", unit = TRUE),
                           ". Bars split the variance of three-year changes in real gross revenue ",
                           "per ha; negative parts offset others."), 95),
    x = "Share of the variance of three-year revenue changes (%)",
    y = "Country",
    caption = wrap(source_caption(src_fao, accessed = accessed,
                                  note = "Countries with mostly estimated yields left out."), 120)
  ) +
  guides(fill = guide_legend(nrow = 3, order = 1), shape = guide_legend(nrow = 2, order = 2)) +
  theme_ac(base_size = 12, grid = "x") +
  theme(legend.position = "bottom", legend.box = "vertical", legend.justification = "left")
save_fig(p2, "fig2_split", height_px = 1400)
message("Figures written to output/.")
