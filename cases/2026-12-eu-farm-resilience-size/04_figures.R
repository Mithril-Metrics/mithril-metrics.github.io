# 04_figures.R: two figures; titles take their numbers from key_numbers.csv.
# Case: 2026-12-eu-farm-resilience-size
# Output: output/fig1_hero.png/.svg (low-scoring third by size band), output/fig2_ratio_size.png/.svg
#         and a few descriptive keys (added here, from the cached results, so they survive the
#         full bootstrap script, which re-sources this file)

stopifnot("Run this script from the issue folder (AgEcon/Issue 11)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(ggplot2)
})
kn_file <- "output/key_numbers.csv"
k <- function(key, ...) kn(key, file = kn_file, ...)
thousand <- function(key) {
  d <- kn_read(kn_file)
  format(round(d$value[d$key == key] / 1000), big.mark = ",")
}
res <- readRDS("output/cache/results.rds")
cells <- res$cells
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
fsdn_date <- as.Date(regmatches(plan$fsdn_file, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", plan$fsdn_file)))
src <- "FSDN standard results, FADN region x type of farming, 2021-2023"
wrap <- function(x, width) paste(unlist(lapply(strsplit(x, "\n")[[1]], strwrap, width)), collapse = "\n")
note <- paste("Group averages of FADN region x type of farming, not individual farms.",
              "Commission-style score rebuilt on group data; size bands are groups by average standard output.")
# ---- Descriptive keys used in titles, captions and the text (second red team, 2026-12-10) ----
add <- function(key, value, unit, digits, description) {
  kn_add(key, value = value, unit = unit, digits = digits, description = description,
         source = src, file = kn_file)
}
large_band <- levels(cells$band)[nlevels(cells$band)]
lg <- cells[cells$band == large_band, ]
add("large_q_below1", 100 * sum(lg$farms[lg$q < 1]) / sum(lg$farms), "%", 0,
    "Share of farms in the largest band whose similar-size score is below their EU-wide score")
add("large_neigh_median", median(lg$neighbours), "groups", 0,
    "Median number of similar-sized groups within the bandwidth, largest band")
add("plro_share_farms", 100 * sum(cells$farms[cells$geo %in% c("PL", "RO")]) / sum(cells$farms), "%", 0,
    "PL and RO share of all represented farms")
add("low_only_u", sum(cells$farms[cells$ter_u == "low" & cells$ter_c != "low"]), "farms", 0,
    "Farms in the low third EU-wide only")
add("low_only_c", sum(cells$farms[cells$ter_c == "low" & cells$ter_u != "low"]), "farms", 0,
    "Farms in the low third among similar-sized groups only")
d_kn <- kn_read(kn_file)
add("gap_pct", 100 * (exp(d_kn$value[d_kn$key == "gap_log"] / 100) - 1), "%", 0,
    "Gap in log points expressed as a percentage difference in the score")
d_kn <- kn_read(kn_file)
# Signed value in log points, "0" when it rounds to zero
signed <- function(key) {
  v <- round(d_kn$value[d_kn$key == key])
  if (v == 0) "0" else if (v > 0) paste0("+", v) else as.character(v)
}
has <- function(key) key %in% d_kn$key
# Intervals: full re-estimation bootstrap if extra_full_bootstrap.R has run, else the pre-set fallback.
full <- has("share_low_stay_full_lo")
ci_txt <- function(lo, hi, lo_full, hi_full) {
  if (full) paste0(k(lo_full), " to ", k(hi_full)) else paste0(k(lo), " to ", k(hi))
}
boot_note <- if (full) "90% intervals: member-state cluster bootstrap with re-estimated scores." else
  "90% intervals: member-state cluster bootstrap, scores held fixed."

# ---- Fig 1: farms in the low-scoring third, by size band ----
# Each band has two bars (EU-wide, similar size); the darker part of each bar is the farms
# that are low in both comparisons, so the stay-low share in the title is visible.
lab_both <- "Low in both"
lab_u <- "Low only EU-wide"
lab_c <- "Low only against similar size"
f1 <- cells |>
  group_by(band) |>
  summarise(both = sum(farms[ter_u == "low" & ter_c == "low"]) / 1000,
            only_u = sum(farms[ter_u == "low" & ter_c != "low"]) / 1000,
            only_c = sum(farms[ter_c == "low" & ter_u != "low"]) / 1000,
            .groups = "drop") |>
  mutate(b = as.integer(band))
f1_long <- bind_rows(
  transmute(f1, x = b - 0.19, part = lab_both, farms = both),
  transmute(f1, x = b - 0.19, part = lab_u, farms = only_u),
  transmute(f1, x = b + 0.19, part = lab_both, farms = both),
  transmute(f1, x = b + 0.19, part = lab_c, farms = only_c)
) |>
  mutate(part = factor(part, levels = c(lab_u, lab_c, lab_both)))
bar_lab <- bind_rows(
  transmute(f1, x = b - 0.19, y = both + only_u, txt = "EU-wide"),
  transmute(f1, x = b + 0.19, y = both + only_c, txt = "Similar size")
)
pal2 <- ac_palette(2)
p1 <- ggplot(f1_long, aes(x = x, y = farms, fill = part)) +
  geom_col(width = 0.36) +
  geom_text(data = bar_lab, aes(x = x, y = y, label = txt), inherit.aes = FALSE,
            vjust = -0.4, size = 2.9, colour = "grey30") +
  scale_fill_manual(values = setNames(c(pal2[1], pal2[2], "grey35"), c(lab_u, lab_c, lab_both)),
                    breaks = c(lab_both, lab_u, lab_c), name = NULL) +
  scale_x_continuous(breaks = seq_len(nlevels(cells$band)), labels = paste0(levels(cells$band), "k")) +
  scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.1))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title = wrap(paste0(k("share_low_stay", unit = TRUE), " of the farms in the low-scoring third stay there ",
                        "when each group is compared only with similar-sized groups"), 62),
    subtitle = wrap(paste0("90% interval ", ci_txt("share_low_stay_lo", "share_low_stay_hi",
                                                   "share_low_stay_full_lo", "share_low_stay_full_hi"),
                           "%; about 33% would stay if the two rankings were unrelated. Farms in the low third ",
                           "of a Commission-style resilience score, by size band."), 88),
    x = "Farm groups by average economic size (EUR '000 standard output per farm)",
    y = "Farms in the low-scoring third (thousand)",
    caption = wrap(source_caption(src, accessed = fsdn_date, note = paste(
      note, "Farms move between thirds a whole group at a time; each comparison places about a third",
      "of farms in the low group by design. For groups averaging", paste0(res$large, "k,"),
      "similar-sized peers are stronger than a random EU-wide draw, so their benchmark is stricter",
      paste0("(lower score for ", k("large_q_below1", unit = TRUE), " of their farms), not thinner."),
      boot_note)), 130)
  ) +
  theme_ac(base_size = 12) +
  theme(legend.position = "top")
save_fig(p1, "fig1_hero", height_px = 1100)

# ---- Fig 2: Q along economic size ----
# Q = similar-size score / EU-wide score; order-m scores, so Q can fall below 1 where peers are strong.
p2 <- ggplot(cells, aes(x = size, y = q)) +
  geom_hline(yintercept = 1, colour = "grey45", linetype = "dashed") +
  geom_point(aes(colour = tf, size = farms), alpha = 0.7) +
  geom_smooth(aes(weight = farms), method = "loess", method.args = list(degree = 1), span = 0.75,
              se = FALSE, colour = "grey20", linewidth = 0.8, formula = y ~ x) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_colour_ac(name = "Type of farming") +
  scale_size_area(max_size = 6, guide = "none") +
  labs(
    title = wrap(paste0("EU-wide, groups ", res$large, "k score ", k("gap_log"),
                        " log points (about ", k("gap_pct", unit = TRUE), ") above groups ",
                        res$small, "k; among similar-sized groups the gap is small and its ",
                        "sign depends on the specification"), 64),
    subtitle = wrap(paste0("Gap of ", k("gap_log"), " log points: ", k("frontier_log"),
                           " from the size-specific benchmark (90% interval ",
                           ci_txt("frontier_lo", "frontier_hi", "frontier_full_lo", "frontier_full_hi"),
                           ") and ", k("within_log"), " within size (", ci_txt("within_lo", "within_hi",
                           "within_full_lo", "within_full_hi"), "; ", signed("r1_within_log"),
                           " with percentile ranks, ", signed("r2_within_log"), " within type of farming). ",
                           "The two comparisons bound, not measure, the advantage not due to size."), 92),
    x = "Average economic size of the group (EUR '000 standard output per farm, log scale)",
    y = "Similar-size score / EU-wide score",
    caption = wrap(source_caption(src, accessed = fsdn_date, note = paste(
      note, "Robust (order-m) scores: each group is compared with the expected best of 30 randomly drawn",
      "peers. Ratios below 1 for the largest groups mean their similar-sized peers are stronger than a",
      "random EU-wide draw, not that they have few peers. Line: farm-weighted local-linear fit.",
      boot_note)), 130)
  ) +
  theme_ac(base_size = 12) +
  theme(legend.position = "right", legend.title = element_text(size = 10))
save_fig(p2, "fig2_ratio_size", height_px = 1150)
message("Figures written to output/.")
