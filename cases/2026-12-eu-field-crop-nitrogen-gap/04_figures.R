# 04_figures.R: two figures; titles take their numbers from key_numbers.csv.
# Case: 2026-12-eu-field-crop-nitrogen-gap
# Output: output/fig1_hero.png/.svg (cost burden by member state), output/fig2_gap_exposure.png/.svg if the tests pass, else output/fig2_benchmark_check.png/.svg

stopifnot("Run this script from the issue folder (AgEcon/Issue 9)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(ggplot2)
})
kn_file <- "output/key_numbers.csv"
k <- function(key, ...) kn(key, file = kn_file, ...)
kn_value <- function(key) {
  d <- kn_read(kn_file)
  d$value[d$key == key]
}
res <- readRDS("output/cache/results.rds")
raw <- readRDS("output/cache/raw.rds")
accessed <- max(as.Date(access_log()$accessed))
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
fsdn_files <- c(plan$fsdn_file, plan$fsdn_crops_file)
fsdn_date <- max(as.Date(regmatches(fsdn_files, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", fsdn_files))))
fsdn_src <- "FSDN standard results (field crops, 2022-2024)"
src <- c(paste0("FSDN standard results (field crops, 2022-2024, exported ", fsdn_date, ")"), paste("Eurostat", raw$ids[["inq"]]))
country <- function(geo) countrycode::countrycode(geo, "eurostat", "country.name", warn = FALSE)
wrap <- function(x, width) paste(unlist(lapply(strsplit(x, "\n")[[1]], strwrap, width)), collapse = "\n")

# ---- Figure 1: cost burden by member state ----
ms <- res$ms_tab |>
  filter(!is.na(burden)) |>
  mutate(name = country(geo),
         name = reorder(name, burden))
p1 <- ggplot(ms, aes(y = name)) +
  geom_segment(aes(x = burden_min, xend = burden_max, yend = name), colour = "grey70",
               linewidth = 1.2, na.rm = TRUE) +
  geom_point(aes(x = burden), size = 3, colour = ac_palette(1)) +
  geom_vline(xintercept = kn_value("burden_aggregate"), linetype = "dashed", colour = "grey40") +
  labs(
    title = wrap(paste0("Fertiliser prices in the first half of 2026 add about ", k("burden_aggregate", unit = TRUE),
                        " of farm net value added across EU field-crop farms, from ",
                        k("burden_ms_min", unit = TRUE), " to ", k("burden_ms_max", unit = TRUE),
                        " by member state"), 60),
    subtitle = wrap(paste0("First-round cost rise at 2024 quantities, as % of mean 2022-2024 farm net value added. ",
                           "Dot: member state; line: range across its regions; dashed: EU aggregate"), 85),
    x = "Fertiliser cost rise, % of farm net value added",
    y = "Member state",
    caption = wrap(source_caption(src, accessed = accessed,
                                  note = "Group averages of commercial farms, not individual farms. Nominal; all fertilisers."), 130)
  ) +
  theme_ac(base_size = 12, grid = "x")
save_fig(p1, "fig1_hero", height_px = 1200)

# ---- Figure 2 ----
# gate_pass = 1: N gap against fertiliser cost intensity (planned result).
# gate_pass = 0: fallback B fixed on 2026-12-03, the benchmark shown as a diagnostic.
cells <- res$cells
front_note <- if (res$pooled) "One EU frontier for all groups." else "Frontier of groups in the same EEA biogeographical zone."
sample_note <- "Groups where cereals, oilseeds, protein crops and sugar beet are at least 70% of crop output. Group averages, not farms."
if (all(res$gate)) {
  p2 <- ggplot(cells, aes(x = intensity, y = 100 * gap)) +
    geom_vline(xintercept = median(cells$intensity), linetype = "dashed", colour = "grey60") +
    geom_hline(yintercept = 100 * median(cells$gap), linetype = "dashed", colour = "grey60") +
    geom_point(aes(size = farms, colour = frontier), alpha = 0.75) +
    scale_colour_ac(name = "Climate group", guide = if (res$pooled) "none" else "legend",
                    labels = c(ATL = "Atlantic and Boreal", CON = "Continental", MED = "Mediterranean",
                               EU = "EU")) +
    scale_size_area(name = "Farms represented", max_size = 7, labels = scales::label_comma()) +
    labs(
      title = wrap(paste0(k("n_quadrant"), " of ", k("n_cells"), " arable-crop farm groups combine ",
                          "above-median nitrogen gaps with above-median fertiliser cost intensity"), 60),
      subtitle = paste0("Rank correlation net of N per hectare: ", k("rho_partial"),
                        " (95% interval ", k("rho_partial_lo"), " to ", k("rho_partial_hi"), ")"),
      x = "Fertiliser cost, % of crop output (latest year)",
      y = "N use above best comparable groups, % of N",
      caption = wrap(source_caption(src, accessed = accessed,
                                    note = paste(front_note, sample_note)), 130)
    ) +
    theme_ac(base_size = 12)
  save_fig(p2, "fig2_gap_exposure")
} else {
  # Efficiency score, not a gap: the gap is not reported under fallback B.
  p2 <- ggplot(cells, aes(x = n_ha, y = 1 - gap)) +
    geom_point(aes(size = farms), colour = ac_palette(1), alpha = 0.75) +
    scale_size_area(name = "Farms represented", max_size = 7, labels = scales::label_comma()) +
    labs(
      title = "The nitrogen benchmark failed its pre-set checks",
      subtitle = wrap(paste0("Efficiency does not fall with N per hectare (rank correlation ", k("gate_theta_n_ha"),
                             "), and dropping one of ", k("n_cells"), " groups moves the result by up to ",
                             k("gate_loo_pp", unit = TRUE), ". Scores (1 = on the frontier) illustrate the failed ",
                             "check; they are not estimates of excess nitrogen."), 85),
      x = "Mineral N per hectare (kg, 2022-2024 mean)",
      y = "Efficiency score (diagnostic)",
      caption = wrap(source_caption(fsdn_src, accessed = fsdn_date,
                                    note = paste(front_note, sample_note)), 130)
    ) +
    theme_ac(base_size = 12) +
    theme(legend.title = element_text(size = 10))
  save_fig(p2, "fig2_benchmark_check")
}
message("Figures written to output/.")
