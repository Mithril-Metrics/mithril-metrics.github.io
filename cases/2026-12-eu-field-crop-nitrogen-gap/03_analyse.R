# 03_analyse.R: N gap to the climate-group frontier, its uncertainty, and the 2026 cost burden.
# Case: 2026-12-eu-field-crop-nitrogen-gap
# Input: output/cache/analysis.rds, output/cache/raw.rds
# Output: output/key_numbers.csv, output/tab_*.csv|html, output/cache/results.rds, sessionInfo

stopifnot("Run this script from the issue folder (AgEcon/Issue 9)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(Benchmarking)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
plan <- meta$plan
inf <- plan$inference
set.seed(plan$seed)
an <- readRDS("output/cache/analysis.rds")
raw <- readRDS("output/cache/raw.rds")
kn_file <- "output/key_numbers.csv"
kn_reset(kn_file)
src_fsdn <- "FSDN standard results, field crops, FADN regions, 2022-2024"
src_idx <- paste0("Eurostat ", raw$ids[["inq"]], " (fertilisers and soil improvers)")

# allc: every field-crop cell (cost burden). cells: arable-commodity cells (frontier).
allc <- an$cells |>
  left_join(select(an$dp_fert, geo, dp), by = "geo") |>
  mutate(n_ha = n_kg / land,
         out_per_n = crop_real / n_kg,            # EUR (2020 prices) of crop output per kg N
         arable_cell = arable_share >= plan$arable$min_share,
         cost_rise = fert_cost * dp,              # EUR per farm, first round
         cost_rise_ha = cost_rise / land_exp,
         basis = if_else(!is.na(fnva_mean) & fnva_mean > 0, "FNVA", "crop output"),
         burden = if_else(basis == "FNVA", 100 * cost_rise / fnva_mean, 100 * cost_rise / crop_nom),
         intensity = 100 * fert_cost / crop_nom)  # fertiliser cost, % of crop output
stopifnot("Missing 2026 fertiliser price change for some cells" = !anyNA(allc$dp))
cells <- filter(allc, arable_cell)
cat("Field-crop cells:", nrow(allc), "| arable-commodity cells (frontier):", nrow(cells), "\n")

# ---- Sub-vector DEA on N ----
# Largest proportional cut in N alone that keeps crop output with no more land, labour or
# other inputs, against the convex VRS hull of the reference cells. gap = 1 - theta.
xmat <- function(d) cbind(d$n_kg, d$land, d$labour, d$other)
gap_dea <- function(d, ref = d) {
  e <- dea.direct(xmat(d), cbind(d$crop_real), DIRECT = cbind(d$n_kg, 0, 0, 0),
                  RTS = plan$rts, ORIENTATION = "in",
                  XREF = xmat(ref), YREF = cbind(ref$crop_real))
  g <- e$objval
  g[!is.finite(g)] <- NA                         # infeasible: unit outside a subsample hull
  g
}
gaps_by <- function(d, frontier) {
  out <- rep(NA_real_, nrow(d))
  for (f in unique(frontier)) {
    i <- which(frontier == f)
    out[i] <- gap_dea(d[i, ])
  }
  out
}
on_frontier <- function(g) g < 1e-6

# ---- Climate groups with the merge rules fixed at P4 ----
cg <- plan$climate_groups
frontier <- cells$group
merges <- character()
repeat {
  sizes <- table(frontier)
  small <- setdiff(names(sizes)[sizes < cg$min_cells], cg$merge_into)
  if (length(small)) {
    merges <- c(merges, paste0(small, " -> ", cg$merge_into, " (fewer than ", cg$min_cells, " cells)"))
    frontier[frontier %in% small] <- cg$merge_into
    next
  }
  g <- gaps_by(cells, frontier)
  share_front <- tapply(on_frontier(g), frontier, mean)
  dense <- setdiff(names(share_front)[share_front > cg$max_share_on_frontier], cg$merge_into)
  if (length(dense)) {
    merges <- c(merges, paste0(dense, " -> ", cg$merge_into, " (over ",
                               100 * cg$max_share_on_frontier, "% of cells on the frontier)"))
    frontier[frontier %in% dense] <- cg$merge_into
    next
  }
  break
}
sizes <- table(frontier)
pooled_headline <- length(sizes) == 1 ||
  any(sizes < cg$min_cells) ||
  mean(on_frontier(gaps_by(cells, frontier))) > cg$max_share_on_frontier
if (pooled_headline) {
  merges <- c(merges, "headline switched to the pooled EU frontier (rule 3)")
  frontier <- rep("EU", nrow(cells))
}
cells$frontier <- frontier
cells$gap <- gaps_by(cells, frontier)
cat("Merges:", if (length(merges)) paste(merges, collapse = "; ") else "none", "\n")
front_tab <- cells |>
  group_by(frontier) |>
  summarise(cells = n(), countries = n_distinct(geo), share_on_frontier = mean(on_frontier(gap)),
            median_gap = median(gap), .groups = "drop")
print(front_tab)
readr::write_csv(front_tab, "output/tab_frontiers.csv")

# ---- Statistics computed on any vector of gaps ----
wmedian <- function(x, w) {
  o <- order(x)
  x <- x[o]
  w <- w[o]
  x[which(cumsum(w) / sum(w) >= 0.5)[1]]
}
wgap <- function(g, d) {
  ok <- !is.na(g)
  sum(g[ok] * d$n_kg[ok] * d$farms[ok]) / sum(d$n_kg[ok] * d$farms[ok])
}
stats_of <- function(g, d = cells) {
  ms <- vapply(split(seq_len(nrow(d)), d$geo), function(i) wgap(g[i], d[i, ]), numeric(1))
  c(med_gap = median(g, na.rm = TRUE), eu_gap = wgap(g, d),
    setNames(ms, paste0("ms_", names(ms))), setNames(g, paste0("cell_", seq_along(g))))
}
est <- stats_of(cells$gap)

# ---- m-out-of-n subsampling ----
# Each group's reference set is subsampled at a common fraction r = m/n; deviations are
# rescaled by r^kappa (VRS DEA rate n^(-2/(p+q+1))), so the intervals correct for the bias
# of the frontier towards the data.
draw_gaps <- function(r) {
  out <- rep(NA_real_, nrow(cells))
  for (f in unique(cells$frontier)) {
    i <- which(cells$frontier == f)
    m <- max(floor(r * length(i)), 10)
    ref <- cells[sample(i, m), ]
    out[i] <- gap_dea(cells[i, ], ref)
  }
  out
}
subsample <- function(r, B) {
  draws <- replicate(B, stats_of(draw_gaps(r)))
  list(r = r, draws = draws, infeasible = mean(is.na(draws[grepl("^cell_", rownames(draws)), ])))
}
interval <- function(ss, stat) {
  if (!stat %in% rownames(ss$draws)) return(c(NA_real_, NA_real_))
  dev <- ss$draws[stat, ] - est[[stat]]
  q <- quantile(dev, c(1 - (1 - inf$level) / 2, (1 - inf$level) / 2), na.rm = TRUE)
  pmin(pmax(unname(est[[stat]] - ss$r^inf$kappa * q), 0), 1)   # gaps lie in [0, 1]
}

# Minimum volatility rule (Politis, Romano and Wolf 1999) on the EU gap interval.
grid <- unlist(inf$fraction_grid)
grid_ci <- t(vapply(grid, function(r) interval(subsample(r, inf$grid_draws), "eu_gap"), numeric(2)))
k <- inf$volatility_window
vol <- vapply(seq_along(grid), function(j) {
  w <- max(1, j - k):min(length(grid), j + k)
  if (length(w) < 2 * k + 1) return(NA_real_)
  sd(grid_ci[w, 1]) + sd(grid_ci[w, 2])
}, numeric(1))
r_star <- grid[which.min(vol)]
cat("Subsample fraction chosen:", r_star, "\n")
readr::write_csv(tibble::tibble(fraction = grid, lower = grid_ci[, 1], upper = grid_ci[, 2],
                                volatility = vol), "output/tab_subsample_grid.csv")

ss <- subsample(r_star, inf$draws)
ss_lo <- subsample(r_star * inf$sensitivity[[1]], inf$draws)
ss_hi <- subsample(min(r_star * inf$sensitivity[[2]], 0.95), inf$draws)
cat("Share of infeasible subsample evaluations:", round(ss$infeasible, 3), "\n")

cell_ci <- t(vapply(paste0("cell_", seq_len(nrow(cells))), function(s) interval(ss, s), numeric(2)))
cells$gap_lo <- pmax(cell_ci[, 1], 0)
cells$gap_hi <- pmin(cell_ci[, 2], 1)

# ---- 2026 cost burden (first round, at the latest FSDN quantities), all field-crop cells ----
allc <- allc |>
  left_join(select(cells, geo, region, frontier, gap, gap_lo, gap_hi), by = c("geo", "region")) |>
  mutate(linked_ha = gap * cost_rise_ha)          # upper bound: P and K scale with N
fn <- filter(allc, basis == "FNVA")
threshold <- wmedian(fn$burden, fn$farms)
allc$above <- allc$basis == "FNVA" & allc$burden > threshold

# Sensitivities (red team, 2026-12-03): nitrogen index, 2024 FNVA, family farm income.
allc <- allc |>
  left_join(select(an$dp_n, geo, dp_n = dp), by = "geo") |>
  mutate(burden_n = burden * dp_n / dp,
         burden_fnva24 = if_else(!is.na(fnva) & fnva > 0, 100 * cost_rise / fnva, NA_real_),
         burden_ffi = if_else(!is.na(ffi_mean) & ffi_mean > 0, 100 * cost_rise / ffi_mean, NA_real_))
fn <- filter(allc, basis == "FNVA")
agg <- function(num, den, keep = rep(TRUE, length(num))) 100 * sum((num * fn$farms)[keep]) / sum((den * fn$farms)[keep])
pl_share <- sum(allc$farms[allc$geo == "PL"]) / sum(allc$farms)

ms_tab <- allc |>
  group_by(geo) |>
  summarise(cells = n(),
            arable_cells = sum(arable_cell),
            n_kg_ha = sum(n_kg * farms) / sum(land * farms),
            out_per_n = sum(crop_real * farms) / sum(n_kg * farms),
            cost_rise_ha = sum(cost_rise * farms) / sum(land_exp * farms),
            linked_ha = sum((linked_ha * land_exp * farms)[arable_cell]) / sum((land_exp * farms)[arable_cell]),
            burden_min = suppressWarnings(min(burden[basis == "FNVA"])),
            burden_max = suppressWarnings(max(burden[basis == "FNVA"])),
            burden = sum(cost_rise[basis == "FNVA"] * farms[basis == "FNVA"]) /
              sum(fnva_mean[basis == "FNVA"] * farms[basis == "FNVA"]) * 100,
            burden_n = sum((cost_rise * dp_n / dp * farms)[basis == "FNVA"]) /
              sum((fnva_mean * farms)[basis == "FNVA"]) * 100,
            burden_ffi = sum((cost_rise * farms)[!is.na(burden_ffi)]) /
              sum((ffi_mean * farms)[!is.na(burden_ffi)]) * 100,
            cells_crop_basis = sum(basis != "FNVA"),
            farms_above = sum(farms[above]),
            dp = first(dp),
            farms = sum(farms),                           # last: earlier lines use cell farms
            .groups = "drop") |>
  mutate(gap = unname(est[paste0("ms_", geo)]),
         gap_lo = pmax(vapply(paste0("ms_", geo), function(s) interval(ss, s)[1], numeric(1)), 0),
         gap_hi = pmin(vapply(paste0("ms_", geo), function(s) interval(ss, s)[2], numeric(1)), 1),
         across(c(burden_min, burden_max, linked_ha), ~ if_else(is.finite(.x), .x, NA_real_))) |>
  left_join(select(an$dropped, geo, share_dropped), by = "geo") |>
  arrange(desc(burden))

# ---- Is the N gap related to exposure? ----
# Gap and cost intensity both rise with N per ha, so the link is read net of N per ha.
partial_spearman <- function(d) {
  rz <- function(v) resid(lm(rank(v) ~ rank(d$n_ha)))
  cor(rz(d$gap), rz(d$intensity))
}
link_stats <- function(d) {
  c(partial = partial_spearman(d),
    raw = cor(d$gap, d$intensity, method = "spearman"),
    price = cor(d$gap, d$dp, method = "spearman"))
}
link_est <- link_stats(cells)
geos <- unique(cells$geo)
link_draws <- replicate(inf$cluster_draws, {
  pick <- sample(geos, length(geos), replace = TRUE)
  link_stats(bind_rows(lapply(pick, function(g) filter(cells, geo == g))))
})
link_ci <- apply(link_draws, 1, quantile, c((1 - inf$level) / 2, 1 - (1 - inf$level) / 2),
                 na.rm = TRUE)
print(rbind(estimate = link_est, link_ci))
quad <- with(cells, mean(gap > median(gap) & intensity > median(intensity)))
n_quad <- with(cells, sum(gap > median(gap) & intensity > median(intensity)))

# ---- Theory checks ----
theta <- 1 - cells$gap
checks <- tibble::tibble(
  check = c("theta vs N per ha (expect negative)", "theta vs land (expect near zero)",
            "theta vs crop output per kg N (expect positive)"),
  spearman = c(cor(theta, cells$n_ha, method = "spearman"),
               cor(theta, cells$land, method = "spearman"),
               cor(theta, cells$out_per_n, method = "spearman")))
print(checks)
gates <- plan$gates

# ---- R1: the other frontier definition ----
if (pooled_headline) {
  r1_front <- cells$group
  r1_label <- "climate-group frontiers"
} else {
  r1_front <- rep("EU", nrow(cells))
  r1_label <- "pooled EU frontier"
}
cells$gap_r1 <- gaps_by(cells, r1_front)
tgr <- (1 - pmax(cells$gap_r1, cells$gap)) / (1 - pmin(cells$gap_r1, cells$gap))   # <= 1

# ---- R2: leave one frontier cell out ----
loo <- lapply(which(on_frontier(cells$gap)), function(j) {
  d <- cells[-j, ]
  d$gap <- gaps_by(d, d$frontier)
  tibble::tibble(dropped = paste(cells$geo[j], cells$region[j]),
                 eu_gap = wgap(d$gap, d), med_gap = median(d$gap), partial = partial_spearman(d))
}) |>
  bind_rows()
readr::write_csv(loo, "output/tab_loo.csv")
loo_change <- 100 * max(abs(loo$eu_gap - est[["eu_gap"]]))
gate <- c(n_ha = checks$spearman[1] <= gates$theta_vs_n_ha_max,
          land = abs(checks$spearman[2]) < gates$theta_vs_land_abs_max,
          loo = loo_change < gates$loo_eu_gap_max_pp)
cat("Pass/fail tests (fixed in 00_meta.yml):", paste(names(gate), gate, collapse = " | "), "\n")

# ---- Tonnes of N, checked against Eurostat mineral N use ----
t_sample <- sum(allc$n_kg * allc$farms) / 1000
t_gap <- sum(cells$gap * cells$n_kg * cells$farms) / 1000
t_eurostat <- NA_real_
if (!is.null(raw$fert_use)) {
  fu <- raw$fert_use
  nut <- unique(fu$nutrient[grepl("^nitrogen", fu$nutrient_label, ignore.case = TRUE)])
  t_eurostat <- fu |>
    filter(nutrient %in% nut, unit == "T", geo %in% unique(allc$geo), time %in% unlist(plan$years)) |>
    group_by(geo) |>
    summarise(t = mean(values, na.rm = TRUE), .groups = "drop") |>
    summarise(t = sum(t, na.rm = TRUE)) |>
    pull(t)
}
ratio_t <- t_sample / t_eurostat
tonnes_ok <- isTRUE(ratio_t >= 0.1 & ratio_t <= 1)
cat("Sample field-crop N:", round(t_sample), "t | Eurostat mineral N, same countries:",
    round(t_eurostat), "t | ratio", round(ratio_t, 2), "| tonnes reported:", tonnes_ok, "\n")

# ---- Price benchmarks (checked in the text against Eurostat and DG AGRI) ----
eu_dp <- filter(an$dp_fert, geo == an$eu_geo)
eu_dp_n <- filter(an$dp_n, geo == an$eu_geo)

# ---- Key numbers ----
# Under fallback B (any test failed) the N-gap estimates and their links are not reported.
gap_keys <- c("eu_gap", "eu_gap_lo", "eu_gap_hi", "med_gap", "med_gap_lo", "med_gap_hi",
              "eu_gap_lo_m08", "eu_gap_hi_m08", "eu_gap_lo_m12", "eu_gap_hi_m12",
              "subsample_fraction", "share_infeasible", "linked_ha", "n_quadrant",
              "rho_partial", "rho_partial_lo", "rho_partial_hi", "rho_raw", "rho_price",
              "rho_price_lo", "rho_price_hi", "r1_eu_gap", "r1_tgr_median",
              "r2_max_change_partial", "t_gap")
add <- function(key, value, unit, digits, description, source = src_fsdn) {
  if (!all(gate) && key %in% gap_keys) return(invisible(NULL))
  kn_add(key, value = value, unit = unit, digits = digits, description = description,
         source = source, file = kn_file)
}
fsdn_idx <- paste(src_fsdn, "and", src_idx)
add("n_cells_all", nrow(allc), "groups", 0, "Field-crop farm groups (FADN region cells), cost burden")
add("n_countries_all", n_distinct(allc$geo), "member states", 0, "Member states covered, cost burden")
add("n_cells", nrow(cells), "groups", 0, "Arable-commodity farm groups in the frontier")
add("n_countries", n_distinct(cells$geo), "member states", 0, "Member states in the frontier")
add("share_farms_arable", 100 * sum(cells$farms) / sum(allc$farms), "%", 0,
    "Field-crop farms represented in arable-commodity groups")
add("gate_theta_n_ha", checks$spearman[1], "", 2, "Test: Spearman theta vs N per ha (pass if <= threshold)")
add("gate_theta_land", checks$spearman[2], "", 2, "Test: Spearman theta vs land (pass if |rho| < threshold)")
add("gate_loo_pp", loo_change, "pp", 1, "Test: largest leave-one-out change in eu_gap (pass if < threshold)")
add("gate_pass", as.numeric(all(gate)), "", 0, "1 if all three tests pass; 0 means fallback B")
add("n_frontiers", n_distinct(cells$frontier), "", 0, "Frontiers used in the headline after merge rules")
add("pooled_headline", as.numeric(pooled_headline), "", 0, "1 if the pooled EU frontier is the headline (rule 3)")
add("farms_represented", sum(allc$farms), "farms", 0, "Field-crop farms represented (SYS02, 2022-2024 mean)")
add("share_farms_dropped", 100 * sum(an$dropped$farms_dropped) / sum(an$dropped$farms_total), "%", 1,
    "Farms represented in field-crop cells dropped for missing variables")
add("median_n_ha", median(cells$n_ha), "kg N/ha", 0, "Median mineral N per ha across cells")
add("share_on_frontier", 100 * mean(on_frontier(cells$gap)), "%", 0, "Cells on their frontier (gap = 0)")
add("eu_gap", 100 * est[["eu_gap"]], "%", 1, "Farm-weighted share of N use above the headline frontier (pooled or climate groups, see pooled_headline)")
add("eu_gap_lo", 100 * interval(ss, "eu_gap")[1], "%", 1, "Lower 95% bound, eu_gap (subsampling)")
add("eu_gap_hi", 100 * interval(ss, "eu_gap")[2], "%", 1, "Upper 95% bound, eu_gap (subsampling)")
add("med_gap", 100 * est[["med_gap"]], "%", 1, "Median cell N gap")
add("med_gap_lo", 100 * interval(ss, "med_gap")[1], "%", 1, "Lower 95% bound, median gap")
add("med_gap_hi", 100 * interval(ss, "med_gap")[2], "%", 1, "Upper 95% bound, median gap")
add("eu_gap_lo_m08", 100 * interval(ss_lo, "eu_gap")[1], "%", 1, "Lower bound, eu_gap, m x 0.8")
add("eu_gap_hi_m08", 100 * interval(ss_lo, "eu_gap")[2], "%", 1, "Upper bound, eu_gap, m x 0.8")
add("eu_gap_lo_m12", 100 * interval(ss_hi, "eu_gap")[1], "%", 1, "Lower bound, eu_gap, m x 1.2")
add("eu_gap_hi_m12", 100 * interval(ss_hi, "eu_gap")[2], "%", 1, "Upper bound, eu_gap, m x 1.2")
add("subsample_fraction", r_star, "", 2, "Subsample fraction m/n (minimum volatility rule)")
add("share_infeasible", 100 * ss$infeasible, "%", 1, "Subsample evaluations with the cell outside the hull")
add("dp_eu", 100 * eu_dp$dp, "%", 1, "EU fertiliser price index, mean Q1-Q2 2026 vs 2024 mean", src_idx)
add("dp_eu_n", 100 * eu_dp_n$dp, "%", 1, "EU nitrogen fertiliser index, same comparison (check)", src_idx)
add("yoy_q4_2025_eu", 100 * eu_dp$yoy_q4_2025, "%", 1, "EU fertiliser index, Q4 2025 vs Q4 2024 (check against Eurostat news)", src_idx)
add("burden_median", wmedian(fn$burden, fn$farms), "%", 1,
    "Farm-weighted median first-round 2026 cost rise, % of FNVA", fsdn_idx)
add("burden_aggregate", agg(fn$cost_rise, fn$fnva_mean), "%", 1,
    "Aggregate first-round cost rise, % of FNVA (sums over farms represented)", fsdn_idx)
add("burden_median_unweighted", median(fn$burden), "%", 1,
    "Unweighted median across field-crop groups, % of FNVA", fsdn_idx)
add("burden_median_excl_pl", with(filter(fn, geo != "PL"), wmedian(burden, farms)), "%", 1,
    "Farm-weighted median excluding Poland, % of FNVA", fsdn_idx)
add("pl_farm_share", 100 * pl_share, "%", 0, "Poland's share of field-crop farms represented")
add("burden_aggregate_n", agg(fn$cost_rise * fn$dp_n / fn$dp, fn$fnva_mean), "%", 1,
    "Sensitivity: aggregate cost rise with the nitrogen index, % of FNVA", fsdn_idx)
add("burden_median_n", wmedian(fn$burden_n, fn$farms), "%", 1,
    "Sensitivity: farm-weighted median with the nitrogen index, % of FNVA", fsdn_idx)
f24 <- filter(allc, !is.na(burden_fnva24))
add("burden_median_fnva24", wmedian(f24$burden_fnva24, f24$farms), "%", 1,
    "Sensitivity: farm-weighted median, % of latest-year (2024) FNVA, groups with positive FNVA", fsdn_idx)
add("burden_aggregate_fnva24", 100 * sum(f24$cost_rise * f24$farms) / sum(f24$fnva * f24$farms), "%", 1,
    "Sensitivity: aggregate, % of latest-year (2024) FNVA", fsdn_idx)
ffi <- filter(allc, !is.na(burden_ffi))
add("burden_median_ffi", wmedian(ffi$burden_ffi, ffi$farms), "%", 1,
    "Sensitivity: farm-weighted median, % of mean 2022-2024 family farm income", fsdn_idx)
add("burden_aggregate_ffi", 100 * sum(ffi$cost_rise * ffi$farms) / sum(ffi$ffi_mean * ffi$farms), "%", 1,
    "Sensitivity: aggregate, % of mean 2022-2024 family farm income", fsdn_idx)
q2_change <- function(q, dp) {
  q2 <- q$index[q$geo == an$eu_geo & q$time == 2026.25]
  base <- dp$base[dp$geo == an$eu_geo]
  100 * (q2 / base - 1)
}
add("dp_eu_q2", q2_change(an$fert_q, an$dp_fert), "%", 1,
    "EU fertiliser index, Q2 2026 vs 2024 mean", src_idx)
add("dp_eu_n_q2", q2_change(an$n_q, an$dp_n), "%", 1,
    "EU nitrogen fertiliser index, Q2 2026 vs 2024 mean", src_idx)
covered <- unique(allc$geo)
dr <- an$dropped
add("share_dropped_covered", 100 * sum(dr$farms_dropped[dr$geo %in% covered]) / sum(dr$farms_total[dr$geo %in% covered]),
    "%", 1, "Farms in dropped groups, within the member states covered")
add("ro_share_of_dropped", 100 * sum(dr$farms_dropped[dr$geo == "RO"]) / sum(dr$farms_dropped), "%", 0,
    "Romania's share of all field-crop farms in dropped groups")
add("burden_ms_min", min(ms_tab$burden, na.rm = TRUE), "%", 1, "Lowest member-state cost rise, % of FNVA", fsdn_idx)
add("burden_ms_max", max(ms_tab$burden, na.rm = TRUE), "%", 1, "Highest member-state cost rise, % of FNVA", fsdn_idx)
# Exploratory (added at WRITE): does the burden follow the price rise or the size of the fertiliser bill?
# Bill relative to value added = burden / price change, so only where prices rose.
rise_ms <- filter(ms_tab, !is.na(burden), dp > 0)
rise_cells <- filter(fn, dp > 0)
add("rho_burden_dp_ms", cor(rise_ms$burden, rise_ms$dp, method = "spearman"), "", 2,
    "Exploratory: rank correlation of member-state burden with price change (price rose)", fsdn_idx)
add("rho_burden_bill_ms", cor(rise_ms$burden, rise_ms$burden / rise_ms$dp, method = "spearman"), "", 2,
    "Exploratory: rank correlation of member-state burden with fertiliser bill / FNVA (price rose)", fsdn_idx)
add("n_ms_price_rose", nrow(rise_ms), "member states", 0, "Member states where the fertiliser index rose", fsdn_idx)
add("rho_burden_dp_cells", cor(rise_cells$burden, rise_cells$dp, method = "spearman"), "", 2,
    "Exploratory: rank correlation of group burden with price change (price rose)", fsdn_idx)
add("rho_burden_bill_cells", cor(rise_cells$burden, rise_cells$burden / rise_cells$dp, method = "spearman"), "", 2,
    "Exploratory: rank correlation of group burden with fertiliser bill / FNVA (price rose)", fsdn_idx)
add("cost_rise_ha", sum(allc$cost_rise * allc$farms) / sum(allc$land_exp * allc$farms), "EUR/ha", 0,
    "First-round 2026 fertiliser cost rise per ha (total cost rise / total ha, farms represented)", fsdn_idx)
arc <- filter(allc, arable_cell)
add("linked_ha", sum(arc$linked_ha * arc$land_exp * arc$farms) / sum(arc$land_exp * arc$farms),
    "EUR/ha", 0, "Upper bound of the cost rise linked to the N gap, per ha", fsdn_idx)
add("cells_crop_basis", sum(allc$basis != "FNVA"), "groups", 0, "Cells with burden in % of crop output (FNVA missing or not positive)")
add("farms_above", sum(allc$farms[allc$above]), "farms", 0, "Farms in groups above the median burden", fsdn_idx)
add("n_quadrant", n_quad, "groups", 0, "Groups above the median N gap and above the median cost intensity")
add("rho_partial", link_est[["partial"]], "", 2, "Partial Spearman, N gap vs cost intensity given N per ha", fsdn_idx)
add("rho_partial_lo", link_ci[1, "partial"], "", 2, "Lower 95% bound (country-cluster bootstrap)", fsdn_idx)
add("rho_partial_hi", link_ci[2, "partial"], "", 2, "Upper 95% bound (country-cluster bootstrap)", fsdn_idx)
add("rho_raw", link_est[["raw"]], "", 2, "Spearman, N gap vs cost intensity", fsdn_idx)
add("rho_price", link_est[["price"]], "", 2, "Spearman, N gap vs national fertiliser price change", fsdn_idx)
add("rho_price_lo", link_ci[1, "price"], "", 2, "Lower 95% bound (country-cluster bootstrap)", fsdn_idx)
add("rho_price_hi", link_ci[2, "price"], "", 2, "Upper 95% bound (country-cluster bootstrap)", fsdn_idx)
add("r1_eu_gap", 100 * wgap(cells$gap_r1, cells), "%", 1, paste("R1:", r1_label, "farm-weighted N gap"))
add("r1_tgr_median", median(tgr, na.rm = TRUE), "", 2, "R1: median ratio of the two efficiency scores")
add("r2_max_change_eu_gap", 100 * max(abs(loo$eu_gap - est[["eu_gap"]])), "pp", 1, "R2: largest change in eu_gap, leave one frontier cell out")
add("r2_max_change_partial", max(abs(loo$partial - link_est[["partial"]])), "", 2, "R2: largest change in the partial Spearman")
add("tonnes_reported", as.numeric(tonnes_ok), "", 0, "1 if sample N reconciles with Eurostat (10-100%)")
add("t_gap", if (tonnes_ok) t_gap else NA_real_, "t N", 0, "N above the frontier, farms represented (only if reconciled)")
add("t_ratio", 100 * ratio_t, "%", 0, "Sample field-crop N as % of Eurostat mineral N, same countries",
    "FSDN and Eurostat aei_fm_usefert")

# ---- Tables ----
ms_out <- ms_tab |>
  transmute(member_state = geo, groups = cells, farms = round(farms),
            n_kg_ha = round(n_kg_ha), output_eur2020_per_kg_n = round(out_per_n, 1),
            arable_groups = arable_cells, n_gap_pct = round(100 * gap, 1), n_gap_lo = round(100 * gap_lo, 1), n_gap_hi = round(100 * gap_hi, 1),
            price_change_pct = round(100 * dp, 1), cost_rise_eur_ha = round(cost_rise_ha),
            cost_rise_pct_fnva = round(burden, 1), cost_rise_pct_fnva_n_index = round(burden_n, 1),
            cost_rise_pct_ffi = round(burden_ffi, 1), linked_eur_ha_upper = round(linked_ha),
            farms_above_median_burden = round(farms_above), groups_crop_output_basis = cells_crop_basis,
            share_farms_dropped_pct = round(100 * share_dropped, 1))
gap_cols <- c("n_gap_pct", "n_gap_lo", "n_gap_hi", "linked_eur_ha_upper")
if (!all(gate)) ms_out <- select(ms_out, -all_of(gap_cols))
readr::write_csv(ms_out, "output/tab_member_state.csv")
writeLines(knitr::kable(ms_out, format = "html"), "output/tab_member_state.html")
allc <- left_join(allc, select(cells, geo, region, gap_r1), by = c("geo", "region"))
cells_out <- select(allc, geo, region, group, arable_share, arable_cell, frontier, n_years,
                    exp_year, n_kg, land, labour, other, crop_real, farms, n_ha, out_per_n,
                    gap, gap_lo, gap_hi, gap_r1, dp, dp_n, cost_rise_ha, fnva_mean, fnva_years,
                    basis, burden, burden_n, burden_fnva24, burden_ffi, intensity, linked_ha)
if (!all(gate)) cells_out <- select(cells_out, -gap, -gap_lo, -gap_hi, -gap_r1, -linked_ha)
readr::write_csv(cells_out, "output/tab_cells.csv")
readr::write_csv(checks, "output/tab_checks.csv")
readr::write_csv(tibble::tibble(merge = if (length(merges)) merges else "none"), "output/tab_merges.csv")

saveRDS(list(cells = cells, all = allc, ms_tab = ms_tab, threshold = threshold, pooled = pooled_headline,
             gate = gate),
        "output/cache/results.rds")
print(kn_read(kn_file), n = Inf)
write_session_info("output")
