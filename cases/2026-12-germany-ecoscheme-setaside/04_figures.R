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
land_name <- c(SH = "Schleswig-Holstein", NI_HB_HH = "Lower Saxony (with HB, HH)", NW = "North Rhine-Westphalia",
               HE = "Hesse", RP = "Rhineland-Palatinate", BW = "Baden-Württemberg", BY = "Bavaria",
               SL = "Saarland", BB_BE = "Brandenburg (with BE)", MV = "Mecklenburg-W. Pomerania",
               SN = "Saxony", ST = "Saxony-Anhalt", TH = "Thuringia")

# ---- Figure 1: Länder, share of arable land against the field-crop margin ----
la <- mutate(res$la, name = land_name[land])
hi <- la[which.max(la$share_pct), ]
lo <- la[which.min(la$share_pct), ]
clear_a <- kv("rho_margin") < 0 && kv("p_margin") < 0.10
title1 <- if (clear_a) {
  sprintf("Set-aside covers a larger share of arable land in Länder with lower field-crop margins: %s in %s, %s in %s (2025)",
          k("share_max", unit = TRUE), hi$name, k("share_min", unit = TRUE), lo$name)
} else {
  sprintf("Set-aside ranges from %s of arable land in %s to %s in %s, but not in step with field-crop margins (2025)",
          k("share_max", unit = TRUE), hi$name, k("share_min", unit = TRUE), lo$name)
}
tiers <- tibble(x = plan$premium_tiers,
                lab = c("EUR 1,300: first 1%", "EUR 500: 1-2%", "EUR 300: 2-8%"))
p1 <- ggplot(la, aes(margin_ha, share_pct)) +
  geom_vline(data = tiers, aes(xintercept = x), linetype = "dashed", colour = "grey55") +
  geom_text(data = tiers, aes(x = x, y = Inf, label = lab), angle = 90, vjust = -0.5, hjust = 1.05,
            size = 3, colour = "grey35") +
  geom_errorbarh(aes(xmin = margin_min, xmax = margin_max), height = 0, colour = "grey70") +
  geom_point(aes(size = arable_ha / 1e3), colour = ac_palette(1)) +
  ggrepel::geom_text_repel(aes(label = name), size = 3, seed = 10, min.segment.length = 0.3,
                           box.padding = 0.4, max.overlaps = Inf) +
  scale_size_area(max_size = 7, guide = "none") +
  scale_x_continuous(limits = c(0, 2800), breaks = seq(0, 2500, 500), labels = scales::label_comma()) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(
    title = wrap(title1, 62),
    x = "Field-crop gross margin, EUR per ha (2022-2024 mean; bar = range across years)",
    y = "Set-aside (ÖR 1a), % of arable land",
    caption = wrap(source_caption(c("BT-Drs. 21/910 (preliminary 2025 applications)", paste0("Regionaldatenbank 41141-01-01-4 (", format(kv("census_year")), " census)"),
                                    "FSDN standard results, field-crop farms"),
                                  note = paste(sprintf("Rhineland-Palatinate not shown: arable land not published in the %s census.", format(kv("census_year"))), "Point size: arable land. Dashed lines: federal premium per ha by share of a farm's arable land. Group means, not individual farms; the land set aside is usually poorer than average, so margins overstate what it earns.")), 115)
  ) +
  theme_ac()
save_fig(p1, "fig1_hero", height_px = 1200)

# ---- Figure 2: Bavarian districts, share against wheat yield ----
kr <- res$kr
clear_b <- kv("ame_s2_hi") < 0
title2 <- if (clear_b) {
  sprintf("Across Bavarian districts, higher wheat yields go with lower set-aside shares: %s percentage points less per 10 dt/ha",
          k("ame_s2", abs = TRUE))
} else {
  "Across Bavarian districts, set-aside shares show no clear link with wheat yields once farm structure is held equal"
}
p2 <- ggplot(kr, aes(wheat, 100 * share)) +
  geom_point(aes(size = arable_ha / 1e3), colour = ac_palette(2)[2], alpha = 0.8) +
  geom_line(data = res$curve, aes(wheat, 100 * share), colour = ac_palette(1), linewidth = 1) +
  scale_size_area(max_size = 6, guide = "none") +
  labs(
    title = wrap(title2, 62),
    subtitle = wrap(sprintf("%s district regions. Line: fractional logit with region fixed effects and farm-structure controls; 95%% CI %s to %s pp per 10 dt/ha (Conley 50 km)",
                            k("by_n"), k("ame_s2_lo"), k("ame_s2_hi")), 90),
    x = "Winter wheat yield, dt per ha (2020-2024 mean)",
    y = "Set-aside (ÖR 1a), % of arable land",
    caption = wrap(source_caption(c("BY-LT Drs. 19/11969 (2025 applications)", paste0("Regionaldatenbank 41241-01-03-4, 41141 (", format(kv("census_year")), " census)")),
                                  note = "Point size: arable land. Cities merged into their surrounding Landkreis. Association across districts, not a farm-level response."), 120)
  ) +
  theme_ac()
save_fig(p2, "fig2_bavaria")
