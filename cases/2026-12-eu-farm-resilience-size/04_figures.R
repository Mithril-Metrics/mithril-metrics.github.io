# 04_figures.R: two figures; titles take their numbers from key_numbers.csv.
# Case: 2026-12-eu-farm-resilience-size
# Output: output/fig1_hero.png/.svg (low-scoring third by size band), output/fig2_ratio_size.png/.svg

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
d_kn <- kn_read(kn_file)
has <- function(key) key %in% d_kn$key
# Intervals: full re-estimation bootstrap if extra_full_bootstrap.R has run, else the pre-set fallback.
full <- has("share_low_stay_full_lo")
ci_txt <- function(lo, hi, lo_full, hi_full) {
  if (full) paste0(k(lo_full), " to ", k(hi_full)) else paste0(k(lo), " to ", k(hi))
}
boot_note <- if (full) "90% intervals: member-state cluster bootstrap with re-estimated scores." else
  "90% intervals: member-state cluster bootstrap, scores held fixed."

# ---- Fig 1: farms in the low-scoring third, by size band ----
f1 <- cells |>
  group_by(band) |>
  summarise(`EU-wide comparison` = sum(farms[ter_u == "low"]) / 1000,
            `Compared with similar-sized groups` = sum(farms[ter_c == "low"]) / 1000,
            .groups = "drop") |>
  tidyr::pivot_longer(-band, names_to = "version", values_to = "farms") |>
  mutate(version = factor(version, levels = c("EU-wide comparison", "Compared with similar-sized groups")),
         band = factor(paste0(band, "k"), levels = paste0(levels(cells$band), "k")))
p1 <- ggplot(f1, aes(x = band, y = farms, fill = version)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = ac_palette(2), name = NULL) +
  scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.05))) +
  labs(
    title = wrap(paste0(k("share_low_stay", unit = TRUE), " of the farms in the low-scoring third stay there ",
                        "when each group is compared only with similar-sized groups"), 62),
    subtitle = wrap(paste0("90% interval ", ci_txt("share_low_stay_lo", "share_low_stay_hi",
                                                   "share_low_stay_full_lo", "share_low_stay_full_hi"),
                           "%; about 33% would stay if the two rankings were unrelated. ",
                           "Farms in the low third of a Commission-style resilience score, by size band."), 88),
    x = "Farm groups by average economic size (EUR '000 standard output per farm)",
    y = "Farms in the low-scoring third (thousand)",
    caption = wrap(source_caption(src, accessed = fsdn_date, note = paste(
      note, "Both comparisons place a third of farms in the low group by design. Against",
      "similar-sized groups the benchmark is stricter where such groups are few,",
      "so part of the rise among the largest groups reflects the method, not lower indicators.",
      boot_note)), 130)
  ) +
  theme_ac(base_size = 12) +
  theme(legend.position = "top")
save_fig(p1, "fig1_hero")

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
    title = wrap(paste0("EU-wide, groups averaging ", res$large, "k score ", k("gap_log"),
                        " log points above groups averaging ", res$small, "k; against similar-sized groups ",
                        "the difference is ", k("within_log"), " log points"), 62),
    subtitle = wrap(paste0("Ratio of the score among similar-sized groups to the EU-wide score. Size-specific ",
                           "benchmark part of the gap: ", k("frontier_log"), " log points (90% interval ",
                           ci_txt("frontier_lo", "frontier_hi", "frontier_full_lo", "frontier_full_hi"),
                           "); within-size part: ", k("within_log"), " (", ci_txt("within_lo", "within_hi",
                           "within_full_lo", "within_full_hi"), "). The two comparisons bound the advantage ",
                           "not due to size; they do not measure it."), 92),
    x = "Average economic size of the group (EUR '000 standard output per farm, log scale)",
    y = "Similar-size score / EU-wide score",
    caption = wrap(source_caption(src, accessed = fsdn_date, note = paste(
      note, "Robust (order-m) scores: ratios below 1 for the largest groups partly reflect",
      "their few, strong similar-sized peers. Line: farm-weighted local-linear fit.", boot_note)), 130)
  ) +
  theme_ac(base_size = 12) +
  theme(legend.position = "right", legend.title = element_text(size = 10))
save_fig(p2, "fig2_ratio_size")
message("Figures written to output/.")
