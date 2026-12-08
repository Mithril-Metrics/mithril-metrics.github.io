# 04_figures.R: two figures; titles take their numbers from key_numbers.csv and switch to a
# neutral wording when the association is not clear (wording fixed at P4).
# Case: 2026-12-germany-ecoscheme-setaside
# Output: output/fig1_hero.png/.svg (Länder), output/fig2_bavaria.png/.svg (districts)

stopifnot("Run this script from the issue folder (AgEcon/Issue 10)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(ggplot2)
})
kn_file <- "output/key_numbers.csv"
k <- function(key, ...) kn(key, file = kn_file, ...)
kv <- function(key) {
  d <- kn_read(kn_file)
  d$value[d$key == key]
}
res <- readRDS("output/cache/results.rds")
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
wrap <- function(x, width) paste(unlist(lapply(strsplit(x, "\n")[[1]], strwrap, width)), collapse = "\n")
land_name <- c(SH = "Schleswig-Holstein", NI_HB_HH = "Lower Saxony (with Bremen, Hamburg)", NW = "North Rhine-Westphalia",
               HE = "Hesse", RP = "Rhineland-Palatinate", BW = "Baden-Württemberg", BY = "Bavaria",
               SL = "Saarland", BB_BE = "Brandenburg/Berlin", MV = "Mecklenburg-Western Pomerania",
               SN = "Saxony", ST = "Saxony-Anhalt", TH = "Thuringia")

# ---- Figure 1: Länder, share of arable land against the field-crop margin ----
la <- mutate(res$la, name = land_name[land])
hi <- la[which.max(la$share_pct), ]
lo <- la[which.min(la$share_pct), ]
# Level-led title (P7): the gradient runs mainly between eastern and western L\u00e4nder
# One decimal throughout, to match the headline
pct1 <- function(key) paste0(format(round(kv(key), 1), nsmall = 1), "%")
title1 <- sprintf("Set-aside covered %s of German arable land in 2025, from %s in %s to %s in %s, and is higher in the eastern L\u00e4nder, which also have lower margins and larger farms",
                  pct1("de_share"), pct1("share_min"), lo$name, pct1("share_max"), hi$name)
tiers <- tibble(x = plan$premium_tiers,
                lab = c("EUR 1,300: first 1%", "EUR 500: 1-2%", "EUR 300: 2-8%"))
# Push the Brandenburg/Berlin and Mecklenburg labels off the EUR 500 and EUR 1,300 lines
# Push labels off the EUR 500 and EUR 1,300 lines: Brandenburg/Berlin and Mecklenburg to the right,
# Baden-Wuerttemberg and Schleswig-Holstein to the left, Thuringia straight down
nudge <- unname(c(BB_BE = 230, MV = 650, BW = -330, TH = 0, SH = -260)[la$land])
nudge[is.na(nudge)] <- 0
nudge_v <- unname(c(BW = -0.12, TH = -0.3)[la$land])
nudge_v[is.na(nudge_v)] <- 0
p1 <- ggplot(la, aes(margin_ha, share_pct)) +
  geom_vline(data = tiers, aes(xintercept = x), linetype = "dashed", colour = "grey55") +
  geom_text(data = tiers, aes(x = x, y = Inf, label = lab), angle = 90, vjust = -0.5, hjust = 1.05,
            size = 3, colour = "grey35") +
  geom_errorbar(aes(xmin = margin_min, xmax = margin_max), width = 0, orientation = "y", colour = "grey70") +
  geom_point(aes(size = arable_ha / 1e3), colour = ac_palette(1)) +
  ggrepel::geom_text_repel(aes(label = name), size = 3, seed = 10, min.segment.length = 0.3,
                           box.padding = 0.4, max.overlaps = Inf,
                           nudge_x = nudge, nudge_y = nudge_v) +
  scale_size_area(max_size = 7, guide = "none") +
  scale_x_continuous(limits = c(0, 2800), breaks = seq(0, 2500, 500), labels = scales::label_comma()) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(
    title = wrap(title1, 60),
    x = "Field-crop gross margin, EUR per ha of farmland (UAA), 2022-2024 mean; bar = range",
    y = "Set-aside (ÖR 1a), % of arable land",
    caption = wrap(source_caption(c("BT-Drs. 21/910 (preliminary 2025 applications)", paste0("Regionaldatenbank 41141-01-01-4 (", format(kv("census_year")), " census)"),
                                    "FSDN standard results, field-crop farms"),
                                  note = paste(sprintf("Spearman rank correlation with the margin %s, but %s without Brandenburg/Berlin, %s in the western and %s in the eastern L\u00e4nder alone.", k("rho_margin"), k("rho_no_bb"), k("rho_west"), k("rho_east")), sprintf("Rhineland-Palatinate not shown: arable land not published in the %s census.", format(kv("census_year"))), "Point size: arable land. Dashed lines: federal premium per ha by share of a farm's arable land; a Land to the left of a line does not mean set-aside pays there. 2022 prices were unusually high. Group means, not individual farms; the land set aside is usually poorer than average, so margins overstate what it earns.")), 115)
  ) +
  theme_ac()
save_fig(p1, "fig1_hero", height_px = 1200)

# ---- Figure 2: Bavarian districts, within administrative regions ----
# Points are deviations from the Regierungsbezirk mean (what the fixed effects compare); the line
# is the primary estimate (S2 average marginal effect) with its 95% interval, through the origin.
kr <- res$kr
# A fine grid, so the band pinches at zero (the line goes through the origin); two end points would
# draw a trapezoid instead
xr <- range(kr$wheat_dev, na.rm = TRUE)
slope <- tibble(x = sort(unique(c(seq(xr[1], xr[2], length.out = 200), 0)))) |>
  mutate(y = kv("ame_s2") / 10 * x, lo = kv("ame_s2_lo") / 10 * x, hi = kv("ame_s2_hi") / 10 * x)
title2 <- if (kv("ame_s2_hi") < 0) {
  sprintf("Within Bavaria's administrative regions, higher wheat yields go with lower set-aside shares: %s percentage points less per 10 dt/ha",
          k("ame_s2", abs = TRUE))
} else {
  "Within Bavaria's administrative regions, set-aside shares show no clear link with wheat yields"
}
p2 <- ggplot(kr, aes(wheat_dev, share_dev)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_ribbon(data = slope, aes(x = x, ymin = pmin(lo, hi), ymax = pmax(lo, hi)), inherit.aes = FALSE,
              fill = ac_palette(1), alpha = 0.15) +
  geom_point(aes(size = arable_ha / 1e3), colour = ac_palette(2)[2], alpha = 0.8) +
  geom_line(data = slope, aes(x, y), colour = ac_palette(1), linewidth = 1) +
  scale_size_area(max_size = 6, guide = "none") +
  labs(
    title = wrap(title2, 62),
    subtitle = wrap(sprintf("%s district regions. Line and band: primary estimate with region fixed effects and farm-structure controls, %s pp per 10 dt/ha (95%% CI %s to %s)",
                            k("by_n"), k("ame_s2"), k("ame_s2_lo"), k("ame_s2_hi")), 90),
    x = "Wheat yield vs regional mean, dt per ha (2020-2024)",
    y = "Set-aside vs regional mean, pp",
    caption = wrap(source_caption(c("BY-LT Drs. 19/11969 (2025 applications)", paste0("Regionaldatenbank 41241-01-03-4, 41141 (", format(kv("census_year")), " census)")),
                                  note = sprintf("Points: district shares and yields as deviations from their Regierungsbezirk (administrative region) mean, which is the comparison the fixed effects make. Points are not adjusted for the farm-structure controls; without controls the estimate is %s pp per 10 dt/ha (95%% CI %s to %s). The band shows uncertainty in the slope only, from the larger of robust and spatial (Conley 50 km) standard errors with a small-sample correction. Point size: arable land. Cities merged into their surrounding Landkreis. Association across districts, not a farm-level response.", k("ame_s1"), k("ame_s1_lo"), k("ame_s1_hi"))), 112)
  ) +
  theme_ac()
save_fig(p2, "fig2_bavaria", height_px = 1150)
