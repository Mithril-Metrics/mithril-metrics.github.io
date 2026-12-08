# 03_analyse.R: Part A (Länder against the federal premium schedule) and Part B (Bavarian
# districts, fractional logit with Conley standard errors).
# Case: 2026-12-germany-ecoscheme-setaside
# Input: output/cache/clean.rds, data_raw/vg2500/ (district boundaries)
# Output: output/key_numbers.csv, output/tab_*.csv, output/cache/results.rds, sessionInfo

stopifnot("Run this script from the issue folder (AgEcon/Issue 10)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
})
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
cl <- readRDS("output/cache/clean.rds")
kn_file <- "output/key_numbers.csv"
kn_reset(kn_file)
src_bt <- "BT-Drs. 21/910 (ÖR 1a 2025, preliminary); Regionaldatenbank 41141-01-01-4 (arable land)"
src_fs <- "FSDN standard results, field crops (TF8 = 1), Germany, 2022-2024"
src_by <- "BY-LT Drs. 19/11969 (ÖR 1a 2025); Regionaldatenbank 41141, 41241-01-03-4"
tiers <- plan$premium_tiers

# ---- Part A: Länder against the federal schedule ----
la <- cl$laender |>
  mutate(gap_1300 = tiers[1] - margin_ha,
         gap_500 = tiers[2] - margin_ha,
         gap_300 = tiers[3] - margin_ha,
         gap_300_rent = tiers[3] - rent_ha,
         above_1 = share_pct > plan$thresholds_pct[1],
         above_2 = share_pct > plan$thresholds_pct[2])
de_share <- 100 * cl$de_oer1a / cl$de_arable          # all of Germany, including excluded L\u00e4nder
sp_margin <- cor.test(la$share_pct, la$margin_ha, method = "spearman", exact = TRUE)
sp_rent <- cor.test(la$share_pct, la$rent_ha, method = "spearman", exact = TRUE)
cat("Germany: ÖR 1a covers", round(de_share, 2), "% of arable land (", cl$census_year, "census )\n")
cat("Spearman share vs margin:", round(sp_margin$estimate, 2), "p =", signif(sp_margin$p.value, 2),
    "| vs rent:", round(sp_rent$estimate, 2), "p =", signif(sp_rent$p.value, 2), "\n")
print(select(la, land, share_pct, margin_ha, margin_min, margin_max, rent_ha, gap_300, pay_share_pct, arable_share_pct))

hi <- la[which.max(la$share_pct), ]
lo <- la[which.min(la$share_pct), ]
add <- function(key, value, unit = "", digits = 1, description = "", source = "") {
  kn_add(key, value = value, unit = unit, digits = digits, description = description,
         source = source, file = kn_file)
}
add("de_ha", cl$de_oer1a, "ha", 0, "ÖR 1a area applied for in 2025, Germany", src_bt)
add("de_share", de_share, "%", 2, "ÖR 1a as share of arable land, Germany", src_bt)
add("share_max", hi$share_pct, "%", 1, paste("Highest Land share:", hi$land), src_bt)
add("share_min", lo$share_pct, "%", 1, paste("Lowest Land share:", lo$land), src_bt)
add("n_above_1", sum(la$above_1), "", 0, "Länder where ÖR 1a exceeds 1% of arable land", src_bt)
add("n_above_2", sum(la$above_2), "", 0, "Länder where ÖR 1a exceeds 2% of arable land (Land average; says nothing about individual farms)", src_bt)
add("n_300_beats_margin", sum(la$gap_300 > 0), "", 0, "Länder where EUR 300/ha exceeds the mean field-crop margin", src_fs)
add("n_500_beats_margin", sum(la$gap_500 > 0), "", 0, "Länder where EUR 500/ha exceeds the mean field-crop margin", src_fs)
add("n_1300_beats_margin", sum(la$gap_1300 > 0), "", 0, "Länder where EUR 1,300/ha exceeds the mean field-crop margin", src_fs)
add("n_300_beats_rent", sum(la$gap_300_rent > 0), "", 0, "Länder where EUR 300/ha exceeds the mean rent per rented ha", src_fs)
add("margin_min", min(la$margin_ha), "EUR/ha", 0, paste("Lowest Land field-crop margin:", la$land[which.min(la$margin_ha)]), src_fs)
add("margin_max", max(la$margin_ha), "EUR/ha", 0, paste("Highest Land field-crop margin:", la$land[which.max(la$margin_ha)]), src_fs)
add("rho_margin", unname(sp_margin$estimate), "", 2, paste0("Spearman, Land share vs margin (n = ", nrow(la), ")"), src_fs)
add("p_margin", sp_margin$p.value, "", 3, "Exact p-value, Spearman share vs margin", src_fs)
add("rho_rent", unname(sp_rent$estimate), "", 2, paste0("Spearman, Land share vs rent (n = ", nrow(la), ")"), src_fs)
add("p_rent", sp_rent$p.value, "", 3, "Exact p-value, Spearman share vs rent", src_fs)
add("census_year", cl$census_year, "", 0, "Year of the agricultural census used for arable land", src_bt)
add("n_laender", nrow(la), "", 0, paste("L\u00e4nder in Part A; excluded (no published arable land):",
                                       if (length(cl$laender_dropped)) paste(cl$laender_dropped, collapse = ", ") else "none"), src_bt)
readr::write_csv(la, "output/tab_laender.csv")

# Robustness of the L\u00e4nder rank correlation (P7): drop one Land at a time; west only
east <- c("BB_BE", "MV", "SN", "ST", "TH")
sp <- function(d) {
  t <- cor.test(d$share_pct, d$margin_ha, method = "spearman", exact = TRUE)
  c(rho = unname(t$estimate), p = t$p.value)
}
loo <- bind_rows(lapply(la$land, function(l) {
  r <- sp(la[la$land != l, ])
  tibble(dropped = l, rho = r[["rho"]], p = r[["p"]])
}))
readr::write_csv(loo, "output/tab_laender_loo.csv")
west <- sp(la[!la$land %in% east, ])
east_only <- sp(la[la$land %in% east, ])
no_bb <- loo[loo$dropped == "BB_BE", ]
add("n_loo_p_above_05", sum(loo$p > 0.05), "", 0, "L\u00e4nder whose removal pushes the Spearman p-value above 0.05", src_fs)
add("rho_no_bb", no_bb$rho, "", 2, "Spearman without Brandenburg/Berlin", src_fs)
add("p_no_bb", no_bb$p, "", 2, "Exact p-value without Brandenburg/Berlin", src_fs)
add("rho_west", west[["rho"]], "", 2, paste0("Spearman, western L\u00e4nder only (n = ", sum(!la$land %in% east), ")"), src_fs)
add("p_west", west[["p"]], "", 2, "Exact p-value, western L\u00e4nder only", src_fs)
add("rho_east", east_only[["rho"]], "", 2, paste0("Spearman, eastern Länder only (n = ", sum(la$land %in% east), ")"), src_fs)
add("p_east", east_only[["p"]], "", 2, "Exact p-value, eastern Länder only", src_fs)
# FSDN sample classes: how many Länder rest on fewer than 100 sample farms (2024)
small <- la$sample_2024 %in% c("15 - <40", "40 - <100")
add("n_fsdn_under_100", sum(small), "", 0, paste("Länder whose 2024 FSDN field-crop mean rests on fewer than 100 sample farms:",
                                                paste(la$land[small], collapse = ", ")), src_fs)
add("n_fsdn_under_40", sum(la$sample_2024 == "15 - <40"), "", 0, paste("Länder with 15-40 FSDN sample farms (2024):",
                                                                    paste(la$land[la$sample_2024 == "15 - <40"], collapse = ", ")), src_fs)
add("p_margin_bonf", min(1, 2 * sp_margin$p.value), "", 2, "Spearman p-value, Bonferroni for two tests (margin, rent)", src_fs)
add("share_east", mean(la$share_pct[la$land %in% east]), "%", 1, "Mean share, eastern L\u00e4nder (unweighted)", src_bt)
add("share_west", mean(la$share_pct[!la$land %in% east]), "%", 1, "Mean share, western L\u00e4nder (unweighted)", src_bt)
add("margin_east", mean(la$margin_ha[la$land %in% east]), "EUR/ha", 0, "Mean field-crop margin, eastern L\u00e4nder", src_fs)
add("margin_west", mean(la$margin_ha[!la$land %in% east]), "EUR/ha", 0, "Mean field-crop margin, western L\u00e4nder", src_fs)
bb <- la[la$land == "BB_BE", ]
# Parsed sum of Anlage 2 (all 13 L\u00e4nder units), asserted equal to this check value in 02_clean.R
add("pay_total_2024", plan$checks$oer1a_eur_de_2024 / 1e6, "EUR m", 0, "\u00d6R 1a payments 2024, Germany (BT-Drs. 21/910, Anlage 2)", src_bt)
add("pay_share_bb", bb$pay_share_pct, "%", 1, "Brandenburg/Berlin share of 2024 \u00d6R 1a payments", src_bt)
add("arable_share_bb", bb$arable_share_pct, "%", 1, "Brandenburg/Berlin share of arable land (L\u00e4nder in Part A)", src_bt)

# ---- Part B: Bavarian districts ----
# Centroids of the merged district regions, in km (UTM32)
krs <- sf::st_read(list.files("data_raw/vg2500", pattern = "KRS\\.shp$", recursive = TRUE, full.names = TRUE),
                   quiet = TRUE)
ags_col <- intersect(c("AGS", "ARS"), names(krs))[1]
merge <- readr::read_csv("city_merge.csv", col_types = "ccccl")
cent <- krs |>
  mutate(ags = substr(.data[[ags_col]], 1, 5)) |>
  filter(startsWith(ags, "09")) |>
  mutate(region = coalesce(merge$ags_target[match(ags, merge$ags_city)], ags)) |>
  group_by(region) |>
  summarise(.groups = "drop") |>
  sf::st_transform(25832) |>
  sf::st_point_on_surface() |>
  suppressWarnings()
xy <- sf::st_coordinates(cent) / 1000
cent <- tibble(region = cent$region, x_km = xy[, 1], y_km = xy[, 2])

kr <- cl$kreis |>
  left_join(cent, by = "region") |>
  mutate(yield10 = wheat / 10,
         yield_index = rowMeans(scale(cbind(wheat, barley, rape)), na.rm = TRUE))
n_all <- nrow(kr)
dropped_regions <- kr$name[is.na(kr$yield10) | is.na(kr$x_km) | is.na(kr$share)]
cat("District regions without wheat yield, share or centroid:", paste(dropped_regions, collapse = "; "), "\n")
readr::write_csv(tibble(region = dropped_regions), "output/tab_bavaria_dropped.csv")
kr <- kr |>
  filter(!is.na(yield10), !is.na(x_km)) |>
  mutate(w = arable_ha / mean(arable_ha))          # weights for R2, on the estimation sample
cat("District regions:", n_all, "| with wheat yield and centroid:", nrow(kr), "\n")
stopifnot("Too few district regions" = nrow(kr) >= 50)

# Fractional logit (quasi-binomial GLM) with a sandwich variance. Scores x_i (y_i - p_i) are
# summed with Bartlett weights 1 - d_ij / cutoff (Conley); cutoff 0 gives the HC0 sandwich.
frac_logit <- function(f, data, weights = NULL) {
  data$w_ <- if (is.null(weights)) 1 else data[[weights]]
  suppressWarnings(glm(f, data = data, family = quasibinomial("logit"), weights = w_))
}
conley_vcov <- function(m, x_km, y_km, cutoff) {
  X <- model.matrix(m)
  p <- fitted(m)
  wt <- weights(m)
  u <- wt * (m$y - p)
  bread <- solve(crossprod(X * sqrt(wt * p * (1 - p))))
  d <- as.matrix(dist(cbind(x_km, y_km)))
  k <- if (cutoff > 0) 1 - d / cutoff else diag(nrow(X))
  k[k < 0] <- 0
  s <- X * u
  bread %*% (t(s) %*% k %*% s) %*% bread
}
# Average marginal effect of `var` on the share, with a delta-method SE
ame <- function(m, var, V) {
  X <- model.matrix(m)
  b <- coef(m)
  p <- fitted(m)
  g <- p * (1 - p)
  est <- mean(g) * b[[var]]
  grad <- colMeans(X * (g * (1 - 2 * p))) * b[[var]]
  grad[var] <- grad[var] + mean(g)
  c(est = est, se = sqrt(drop(t(grad) %*% V %*% grad)))
}

# Controls fixed at P4; one without district data is dropped and reported (rule in 00_meta.yml)
ctrl_vars <- c("lu_ha", "arable_per_farm", "organic_share")
ok <- vapply(ctrl_vars, function(v) sum(is.finite(kr[[v]])) >= 50 && sd(kr[[v]], na.rm = TRUE) > 0, logical(1))
if (!all(ok)) cat("Controls dropped (no district data):", ctrl_vars[!ok], "\n")
ctrl_vars <- ctrl_vars[ok]
ctrl <- paste(ctrl_vars, collapse = " + ")
ctrl_nolu <- paste(c(setdiff(ctrl_vars, "lu_ha"), "factor(rb)"), collapse = " + ")
specs <- list(
  S1 = list(f = "share ~ yield10 + factor(rb)", var = "yield10", w = NULL),
  S2 = list(f = paste("share ~ yield10 +", ctrl, "+ factor(rb)"), var = "yield10", w = NULL),
  S3 = list(f = paste("share ~ yield10 +", ctrl_nolu), var = "yield10", w = NULL),
  R1 = list(f = paste("share ~ yield_index +", ctrl, "+ factor(rb)"), var = "yield_index", w = NULL),
  R2 = list(f = paste("share ~ yield10 +", ctrl, "+ factor(rb)"), var = "yield10", w = "w")
)
fits <- list()
tab <- list()
for (s in names(specs)) {
  sp <- specs[[s]]
  d <- kr[complete.cases(kr[, all.vars(as.formula(sp$f))]), ]
  m <- frac_logit(as.formula(sp$f), d, sp$w)
  fits[[s]] <- m
  res <- lapply(c(hc0 = 0, conley50 = 50, conley100 = 100), function(c) {
    ame(m, sp$var, conley_vcov(m, d$x_km, d$y_km, c))
  })
  tab[[s]] <- tibble(spec = s, regressor = sp$var, n = nrow(d), k = length(coef(m)), weighted = !is.null(sp$w),
                     ame_pp = 100 * res$conley50[["est"]],
                     se_hc0 = 100 * res$hc0[["se"]],
                     se_conley50 = 100 * res$conley50[["se"]],
                     se_conley100 = 100 * res$conley100[["se"]])
}
# Reported interval (P7): the larger of the HC0 and Conley 50 km SEs, scaled by sqrt(n / (n - k)),
# with t critical values on n - k degrees of freedom. Region fixed effects can make neighbouring
# residuals negatively correlated, so the Conley SE alone is not conservative here.
tab <- bind_rows(tab) |>
  mutate(df = n - k,
         se_main = pmax(se_hc0, se_conley50) * sqrt(n / df),
         lo = ame_pp - qt(0.975, df) * se_main,
         hi = ame_pp + qt(0.975, df) * se_main,
         p_main = 2 * pt(-abs(ame_pp / se_main), df),
         p_conley50 = 2 * pnorm(-abs(ame_pp / se_conley50)))
print(tab)
readr::write_csv(tab, "output/tab_models.csv")
coefs <- bind_rows(lapply(names(fits), function(s) {
  tibble(spec = s, term = names(coef(fits[[s]])), coef = unname(coef(fits[[s]])))
}))
readr::write_csv(coefs, "output/tab_coefficients.csv")

prim <- tab[tab$spec == "S2", ]
add("by_n", prim$n, "", 0, "Bavarian district regions in the primary model", src_by)
add("n_controls_dropped", sum(!ok), "", 0,
    paste("Controls dropped for lack of district data:", if (any(!ok)) paste(names(ok)[!ok], collapse = ", ") else "none"), src_by)
# Bavarian district answer vs the federal answer for Bavaria (different data vintages)
add("by_oer1a_districts", cl$by_oer1a_districts, "ha", 0, "Sum of ÖR 1a over Bavarian districts, BY-LT Drs. 19/11969", src_by)
add("by_oer1a_federal", la$oer1a_ha_2025[la$land == "BY"], "ha", 0, "ÖR 1a in Bavaria, BT-Drs. 21/910", src_bt)
add("by_oer1a_diff_pct", 100 * (cl$by_oer1a_districts / la$oer1a_ha_2025[la$land == "BY"] - 1), "%", 1,
    "Bavarian district sum relative to the federal figure for Bavaria", src_by)
add("n_conley_below_hc0", sum(tab$se_conley50 < tab$se_hc0), "", 0, "Specifications where the Conley 50 km SE is below the HC0 SE", src_by)
add("by_n_all", n_all, "", 0, "Bavarian district regions after merging cities", src_by)
add("by_mean_share", 100 * mean(kr$share), "%", 2, "Mean ÖR 1a share of arable land, Bavarian district regions", src_by)
add("by_share_max", 100 * max(kr$share), "%", 1, "Highest district share, Bavaria", src_by)
add("by_wheat_p10", quantile(kr$wheat, 0.1), "dt/ha", 0, "10th percentile of mean wheat yield, districts", src_by)
add("by_wheat_p90", quantile(kr$wheat, 0.9), "dt/ha", 0, "90th percentile of mean wheat yield, districts", src_by)
add("ame_s2", prim$ame_pp, "pp", 2, "S2 (primary): change in share per 10 dt/ha wheat yield", src_by)
add("ame_s2_lo", prim$lo, "pp", 2, "S2 95% CI lower (larger of HC0 and Conley 50 km SE, df-corrected, t)", src_by)
add("ame_s2_hi", prim$hi, "pp", 2, "S2 95% CI upper (larger of HC0 and Conley 50 km SE, df-corrected, t)", src_by)
add("p_s2", prim$p_main, "", 3, "S2 p-value (larger SE, df-corrected, t)", src_by)
add("df_s2", prim$df, "", 0, "S2 residual degrees of freedom (n - k)", src_by)
add("se_s2_c100", prim$se_conley100, "pp", 2, "S2 SE, Conley 100 km", src_by)
for (s in c("S1", "S3", "R1", "R2")) {
  r <- tab[tab$spec == s, ]
  add(paste0("ame_", tolower(s)), r$ame_pp, "pp", 2, paste(s, "average marginal effect"), src_by)
  add(paste0("ame_", tolower(s), "_lo"), r$lo, "pp", 2, paste(s, "95% CI lower"), src_by)
  add(paste0("ame_", tolower(s), "_hi"), r$hi, "pp", 2, paste(s, "95% CI upper"), src_by)
}
# Same estimate in the units of the yield spread: p10 to p90 of district wheat yields
add("ame_s2_p10_p90", prim$ame_pp * (quantile(kr$wheat, 0.9) - quantile(kr$wheat, 0.1)) / 10, "pp", 2,
    "S2 effect scaled to the p10-p90 range of wheat yields", src_by)

# The S2 interval scaled to the p10-p90 yield spread, and against the mean share
spread10 <- (quantile(kr$wheat, 0.9) - quantile(kr$wheat, 0.1)) / 10
add("ame_s2_lo_p10_p90", prim$lo * spread10, "pp", 2, "S2 95% CI lower, scaled to the p10-p90 yield range", src_by)
add("ame_s2_hi_p10_p90", prim$hi * spread10, "pp", 2, "S2 95% CI upper, scaled to the p10-p90 yield range", src_by)
add("ame_s2_lo_rel", 100 * prim$lo * spread10 / (100 * mean(kr$share)), "%", 0,
    "S2 lower bound over the p10-p90 range, as % of the mean district share", src_by)
add("ame_s2_hi_rel", 100 * prim$hi * spread10 / (100 * mean(kr$share)), "%", 0,
    "S2 upper bound over the p10-p90 range, as % of the mean district share", src_by)

# Fitted curve for the figure: average prediction over the sample, yield on a grid (S2)
grid <- seq(min(kr$wheat), max(kr$wheat), length.out = 60)
d2 <- kr[complete.cases(kr[, all.vars(as.formula(specs$S2$f))]), ]
curve <- tibble(wheat = grid, share = vapply(grid, function(g) {
  nd <- d2
  nd$yield10 <- g / 10
  mean(predict(fits$S2, newdata = nd, type = "response"))
}, numeric(1)))

# Leverage check (P7): S2 without the district region farthest from its Regierungsbezirk mean yield
lev <- kr |>
  group_by(rb) |>
  mutate(dev = wheat - mean(wheat)) |>
  ungroup()
lev_name <- lev$name[which.max(abs(lev$dev))]
d_lev <- kr[kr$name != lev_name, ]
d_lev <- d_lev[complete.cases(d_lev[, all.vars(as.formula(specs$S2$f))]), ]
m_lev <- frac_logit(as.formula(specs$S2$f), d_lev)
k_lev <- length(coef(m_lev))
a_lev <- lapply(c(0, 50), function(c) ame(m_lev, "yield10", conley_vcov(m_lev, d_lev$x_km, d_lev$y_km, c)))
se_lev <- 100 * max(a_lev[[1]][["se"]], a_lev[[2]][["se"]]) * sqrt(nrow(d_lev) / (nrow(d_lev) - k_lev))
est_lev <- 100 * a_lev[[1]][["est"]]
q_lev <- qt(0.975, nrow(d_lev) - k_lev)
cat("Leverage check: S2 without", lev_name, sprintf("(%.1f dt/ha from its regional mean): %.3f pp [%.3f, %.3f]\n",
    lev$dev[which.max(abs(lev$dev))], est_lev, est_lev - q_lev * se_lev, est_lev + q_lev * se_lev))
add("ame_s2_nolev", est_lev, "pp", 2, paste("S2 without", lev_name, "(largest yield deviation from its regional mean)"), src_by)
add("ame_s2_nolev_lo", est_lev - q_lev * se_lev, "pp", 2, "S2 without that district, 95% CI lower", src_by)
add("ame_s2_nolev_hi", est_lev + q_lev * se_lev, "pp", 2, "S2 without that district, 95% CI upper", src_by)
add("lev_dev", lev$dev[which.max(abs(lev$dev))], "dt/ha", 0, paste("Wheat yield of", lev_name, "vs its regional mean"), src_by)

# Within-region view for Fig 2: shares and yields as deviations from their Regierungsbezirk mean
kr <- kr |>
  group_by(rb) |>
  mutate(share_dev = 100 * (share - mean(share, na.rm = TRUE)),
         wheat_dev = wheat - mean(wheat, na.rm = TRUE)) |>
  ungroup()

saveRDS(list(la = la, kr = kr, tab = tab, curve = curve, fits = fits, loo = loo), "output/cache/results.rds")
write_session_info("output")
