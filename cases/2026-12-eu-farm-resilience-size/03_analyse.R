# 03_analyse.R: Benefit-of-the-Doubt resilience score, EU-wide and among similar-sized groups.
# Case: 2026-12-eu-farm-resilience-size
# Input: output/cache/cells.rds
# Output: output/key_numbers.csv, output/tab_*.csv, output/cache/results.rds, sessionInfo

stopifnot("Run this script from the issue folder (AgEcon/Issue 11)" = file.exists("00_meta.yml"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages({
  library(acutils)
  library(dplyr)
  library(tidyr)
})
meta <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")
plan <- meta$plan
set.seed(plan$seed)
cells <- readRDS("output/cache/cells.rds")
kn_file <- "output/key_numbers.csv"
kn_reset(kn_file)
src <- "FSDN standard results, FADN region x type of farming, 2021-2023"
add <- function(key, value, unit, digits, description) {
  kn_add(key, value = value, unit = unit, digits = digits, description = description,
         source = src, file = kn_file)
}

ind <- names(plan$indicators)
good <- vapply(plan$indicators, function(x) isTRUE(x$good), logical(1))
lo <- plan$pie_share[[1]]
hi <- plan$pie_share[[2]]
m <- plan$order_m
n <- nrow(cells)
z <- log(cells$size)
cat("Cells:", n, "| indicators:", paste(ind, collapse = ", "), "\n")

# ---- Normalisation ----
# Min-max to [floor, 1] after winsorising; liabilities reversed (less debt per worker scores higher).
# The floor keeps every indicator positive, so no score is capped by the 5% lower share bound.
norm_minmax <- function(d) {
  sapply(ind, function(v) {
    x <- d[[v]]
    q <- quantile(x, unlist(plan$winsor), names = FALSE)
    x <- pmin(pmax(x, q[1]), q[2])
    s <- (x - q[1]) / (q[2] - q[1])
    if (!good[[v]]) s <- 1 - s
    plan$floor + (1 - plan$floor) * s
  })
}
norm_ecdf <- function(d) {
  sapply(ind, function(v) {
    r <- rank(d[[v]], ties.method = "average")
    s <- (r - 1) / (length(r) - 1)
    if (!good[[v]]) s <- 1 - s
    plan$floor + (1 - plan$floor) * s
  })
}

# ---- BoD linear programme ----
# max sum_r w_r y_ir  s.t.  sum_r w_r y_jr <= 1 for the drawn peers j,
# and each indicator's share of the score between 5% and 40% (pie-share restrictions).
pie_rows <- function(yi) {
  k <- length(yi)
  low <- diag(yi) - lo * matrix(yi, k, k, byrow = TRUE)
  up <- diag(yi) - hi * matrix(yi, k, k, byrow = TRUE)
  rbind(low, up)
}
k_ind <- length(ind)
pie_dir <- c(rep(">=", k_ind), rep("<=", k_ind))
bod <- function(yi, peers, pie) {
  sol <- lpSolve::lp("max", yi, rbind(peers, pie), c(rep("<=", nrow(peers)), pie_dir),
                     c(rep(1, nrow(peers)), rep(0, 2 * k_ind)))
  share <- sol$solution * yi / sol$objval
  c(sol$objval, share <= lo + 1e-7)
}

# Robust order-m score: mean over `draws` reference sets of m peers drawn with probabilities
# prob(i) (uniform = EU-wide; kernel in log size = similar-sized groups). Scores can exceed 1.
order_m <- function(Y, prob, draws) {
  res <- t(vapply(seq_len(nrow(Y)), function(i) {
    p <- prob(i)
    pie <- pie_rows(Y[i, ])
    out <- vapply(seq_len(draws), function(b) {
      bod(Y[i, ], Y[sample.int(nrow(Y), m, replace = TRUE, prob = p), , drop = FALSE], pie)
    }, numeric(1 + k_ind))
    c(mean(out[1, ]), sd(out[1, ]) / sqrt(draws), rowMeans(out[-1, , drop = FALSE]))
  }, numeric(2 + k_ind)))
  colnames(res) <- c("score", "mc_se", paste0("lb_", ind))
  as.data.frame(res)
}
epan <- function(u) ifelse(abs(u) < 1, 0.75 * (1 - u^2), 0)
prob_uniform <- function(i) NULL
prob_size <- function(zz, h) function(i) epan((zz - zz[i]) / h)
prob_size_tf <- function(zz, tf, h_tf) {
  function(i) epan((zz - zz[i]) / h_tf[tf[i]]) * (tf == tf[i])
}

# ---- Main scores ----
Y <- norm_minmax(cells)
t0 <- Sys.time()
u <- order_m(Y, prob_uniform, plan$draws)
cat("Unconditional scores done in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")

# Bandwidth on log size, fixed before the conditional scores: LSCV for the conditional CDF of the
# unconditional score given log size (np), with a time cap; normal-reference rule as fallback.
h_ref <- 2.34 * min(sd(z), IQR(z) / 1.349) * n^(-1 / 5)
bw_method <- "normal reference (fallback)"
h <- h_ref
if (requireNamespace("np", quietly = TRUE)) {
  t_bw <- Sys.time()
  setTimeLimit(elapsed = 60 * plan$bandwidth$time_cap_min, transient = TRUE)
  bw <- tryCatch(
    np::npcdistbw(xdat = data.frame(z = z), ydat = data.frame(s = u$score),
                  bwmethod = "cv.ls", cxkertype = "epanechnikov", cykertype = "epanechnikov",
                  nmulti = 1),
    error = function(e) {
      message("np bandwidth failed or hit the time cap: ", conditionMessage(e))
      NULL
    })
  setTimeLimit(elapsed = Inf)
  if (!is.null(bw) && is.finite(bw$xbw) && bw$xbw > 0) {
    # np's Epanechnikov kernel has support |u| < sqrt(5); epan() here uses |u| < 1.
    # Corrected 2026-12-10 after the red-team review (first run used bw$xbw unscaled).
    h <- bw$xbw * sqrt(5)
    bw_method <- "np::npcdistbw cv.ls"
  }
  cat("Bandwidth search:", round(as.numeric(difftime(Sys.time(), t_bw, units = "mins")), 1), "min\n")
}
cat("Bandwidth on log size:", round(h, 3), "(", bw_method, ") | normal reference:", round(h_ref, 3), "\n")
neigh <- vapply(seq_len(n), function(i) sum(abs(z - z[i]) < h), numeric(1))
cat("Cells with fewer neighbours within the bandwidth than m =", m, ":", sum(neigh < m), "\n")

t0 <- Sys.time()
c_main <- order_m(Y, prob_size(z, h), plan$draws)
cat("Conditional scores done in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")

# ---- Summaries ----
# Weighted quantile: linear interpolation of the farm-weighted ECDF at cell midpoints.
wq <- function(x, w, p) {
  o <- order(x)
  cw <- (cumsum(w[o]) - w[o] / 2) / sum(w)
  approx(cw, x[o], xout = p, rule = 2, ties = "ordered")$y
}
tertile <- function(x, w) {
  t <- wq(x, w, c(1 / 3, 2 / 3))
  factor(ifelse(x < t[1], "low", ifelse(x >= t[2], "high", "medium")),
         levels = c("low", "medium", "high"))
}

# Size bands on group averages; a band with fewer than min_cells cells joins its smaller neighbour.
make_bands <- function(size, cuts, min_cells) {
  repeat {
    br <- c(-Inf, cuts, Inf)
    b <- cut(size, br, right = FALSE)
    cnt <- table(b)
    if (all(cnt >= min_cells) || length(cuts) == 0) break
    j <- which.min(cnt)
    drop <- if (j == 1) 1 else if (j == length(cnt)) length(cuts) else
      if (cnt[j - 1] <= cnt[j + 1]) j - 1 else j
    cuts <- cuts[-drop]
  }
  lab <- c(paste0("< ", cuts[1]), if (length(cuts) > 1) paste0(head(cuts, -1), "-", cuts[-1]),
           paste0(">= ", tail(cuts, 1)))
  list(band = factor(cut(size, c(-Inf, cuts, Inf), right = FALSE, labels = lab), levels = lab),
       cuts = cuts)
}
bands <- make_bands(cells$size, unlist(plan$size_cuts), plan$min_cells_band)
cat("Size bands (EUR '000 SO, group averages):", paste(levels(bands$band), collapse = " | "), "\n")
print(table(bands$band))
small_band <- levels(bands$band)[1]
large_band <- tail(levels(bands$band), 1)

# Exact log decomposition: ln CI_u = ln CI_c - ln Q, with Q = CI_c / CI_u.
decomp <- function(su, sc, band, w) {
  wm <- function(x, b) weighted.mean(x[band == b], w[band == b])
  gap <- wm(log(su), large_band) - wm(log(su), small_band)
  within <- wm(log(sc), large_band) - wm(log(sc), small_band)
  c(gap = gap, within = within, frontier = gap - within, share_frontier = (gap - within) / gap)
}
low_farms <- function(su, sc, w) {
  tu <- tertile(su, w)
  tc <- tertile(sc, w)
  c(low_u = sum(w[tu == "low"]), low_c = sum(w[tc == "low"]),
    both = sum(w[tu == "low" & tc == "low"]))
}

cells <- cells |>
  mutate(band = bands$band,
         score_u = u$score,
         score_c = c_main$score,
         q = score_c / score_u,
         ter_u = tertile(score_u, farms),
         ter_c = tertile(score_c, farms),
         mc_se_c = c_main$mc_se,
         neighbours = neigh)
dec <- decomp(cells$score_u, cells$score_c, cells$band, cells$farms)
lf <- low_farms(cells$score_u, cells$score_c, cells$farms)
cat("\nDecomposition of the mean log score gap,", large_band, "vs", small_band, ":\n")
print(round(dec, 3))

# ---- Robustness ----
# R1: percentile-rank normalisation (BoD is not translation invariant).
Y1 <- norm_ecdf(cells)
u1 <- order_m(Y1, prob_uniform, plan$draws)
c1 <- order_m(Y1, prob_size(z, h), plan$draws)
dec_r1 <- decomp(u1$score, c1$score, cells$band, cells$farms)
lf_r1 <- low_farms(u1$score, c1$score, cells$farms)
# R2: similar size within the same type of farming.
n_tf <- table(cells$tf)
h_tf <- setNames(h * (n / as.numeric(n_tf))^(1 / 5), names(n_tf))
c2 <- order_m(Y, prob_size_tf(z, cells$tf, h_tf), plan$draws)
dec_r2 <- decomp(cells$score_u, c2$score, cells$band, cells$farms)
lf_r2 <- low_farms(cells$score_u, c2$score, cells$farms)
# Diagnostic: bandwidth x0.5 and x2 (conditional scores only, fewer draws).
bw_diag <- sapply(c(0.5, 2), function(f) {
  cf <- order_m(Y, prob_size(z, f * h), 50)
  cor(cf$score / cells$score_u, cells$q, method = "spearman")
})
cat("R1 share of the gap due to the frontier:", round(dec_r1[["share_frontier"]], 3),
    "| R2:", round(dec_r2[["share_frontier"]], 3), "\n")

# ---- Cluster bootstrap by member state ----
# Each replicate redraws member states, re-normalises, re-scores (fewer inner draws), and recomputes
# tertiles and the decomposition. The bandwidth stays at its full-sample value.
geos <- unique(cells$geo)
one_rep <- function(fixed_scores) {
  g <- sample(geos, length(geos), replace = TRUE)
  idx <- unlist(lapply(g, function(x) which(cells$geo == x)))
  d <- cells[idx, ]
  if (fixed_scores) {
    su <- d$score_u
    sc <- d$score_c
  } else {
    Yb <- norm_minmax(d)
    zb <- log(d$size)
    su <- order_m(Yb, prob_uniform, plan$bootstrap$inner_draws)$score
    sc <- order_m(Yb, prob_size(zb, h), plan$bootstrap$inner_draws)$score
  }
  bb <- factor(d$band, levels = levels(cells$band))
  if (sum(bb == large_band) == 0 || sum(bb == small_band) == 0) return(rep(NA_real_, 7))
  c(decomp(su, sc, bb, d$farms), low_farms(su, sc, d$farms) / sum(d$farms))
}
reps <- plan$bootstrap$reps
# New scores make any earlier full-bootstrap replicates (extra_full_bootstrap.R) obsolete.
if (file.exists("output/tab_bootstrap_full.csv")) file.remove("output/tab_bootstrap_full.csv")
t0 <- Sys.time()
first <- one_rep(FALSE)
per_rep <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
fixed <- per_rep * reps > plan$bootstrap$max_minutes
boot_mode <- if (fixed) "scores held fixed (projected full run too long)" else "full re-estimation"
cat("Bootstrap: one replicate took", round(per_rep, 2), "min; mode:", boot_mode, "\n")
boot <- rbind(if (!fixed) first, t(replicate(reps - !fixed, one_rep(fixed))))
colnames(boot) <- c("gap", "within", "frontier", "share_frontier", "low_u", "low_c", "both")
boot <- cbind(boot, stay = boot[, "both"] / boot[, "low_u"])
cat("Bootstrap finished in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min;",
    sum(complete.cases(boot)), "usable replicates\n")
alpha <- (1 - plan$bootstrap$level) / 2
ci <- apply(boot, 2, quantile, probs = c(alpha, 1 - alpha), na.rm = TRUE)
readr::write_csv(as.data.frame(boot), "output/tab_bootstrap.csv")

# ---- Tables ----
w_share <- function(x, w) 100 * sum(w[x]) / sum(w)
band_tab <- cells |>
  group_by(band) |>
  summarise(cells = n(), farms_total = sum(farms), awu_total = sum(awu), mean_size = weighted.mean(size, farms),
            low_u = sum(farms[ter_u == "low"]), low_c = sum(farms[ter_c == "low"]),
            share_low_u = w_share(ter_u == "low", farms), share_low_c = w_share(ter_c == "low", farms),
            mean_ln_u = weighted.mean(log(score_u), farms), mean_ln_c = weighted.mean(log(score_c), farms),
            mean_ln_q = weighted.mean(log(q), farms), .groups = "drop")
print(band_tab)
readr::write_csv(band_tab, "output/tab_bands.csv")

overlap <- function(d) {
  d |>
    summarise(cells = n(), farms_total = sum(farms), awu_total = sum(awu),
              low_u = sum(farms[ter_u == "low"]), low_c = sum(farms[ter_c == "low"]),
              low_both = sum(farms[ter_u == "low" & ter_c == "low"]),
              low_only_u = sum(farms[ter_u == "low" & ter_c != "low"]),
              low_only_c = sum(farms[ter_u != "low" & ter_c == "low"]),
              awu_low_u = sum(awu[ter_u == "low"]), awu_low_c = sum(awu[ter_c == "low"]),
              .groups = "drop")
}
tf_tab <- overlap(group_by(cells, tf))
ms_tab <- overlap(group_by(cells, geo))
ms_tf_tab <- overlap(group_by(cells, geo, tf))
readr::write_csv(tf_tab, "output/tab_tf.csv")
readr::write_csv(ms_tab, "output/tab_member_state.csv")
readr::write_csv(ms_tf_tab, "output/tab_ms_tf.csv")

# Which indicators drive a low score: farm-weighted mean of the normalised indicators.
Yd <- as.data.frame(Y)
profile <- bind_rows(
  lapply(c("ter_u", "ter_c"), function(tv) {
    grp <- ifelse(cells[[tv]] == "low", "low third", "rest")
    Yd |>
      mutate(group = grp, farms = cells$farms) |>
      group_by(group) |>
      summarise(across(all_of(ind), ~ weighted.mean(.x, farms)), .groups = "drop") |>
      mutate(version = if (tv == "ter_u") "EU-wide" else "similar size")
  }))
print(profile)
readr::write_csv(profile, "output/tab_profile.csv")

transition <- cells |>
  count(ter_u, ter_c, wt = farms, name = "farms") |>
  pivot_wider(names_from = ter_c, values_from = farms, values_fill = 0, names_prefix = "similar_size_")
readr::write_csv(transition, "output/tab_transition.csv")

readr::write_csv(select(cells, geo, region, tf, band, size, farms, awu, all_of(ind), score_u, score_c,
                        q, ter_u, ter_c, mc_se_c, neighbours),
                 "output/tab_cells.csv")
readr::write_csv(tibble::tibble(bandwidth_factor = c(0.5, 2), spearman_q_vs_main = bw_diag),
                 "output/tab_bandwidth_diag.csv")

# ---- Key numbers ----
tot <- sum(cells$farms)
anchor <- filter(cells, size >= plan$anchor_cut)
add("n_cells", n, "groups", 0, "Farm groups (FADN region x type of farming) with all data, 2021-2023")
add("n_countries", n_distinct(cells$geo), "member states", 0, "Member states covered")
add("farms_total", tot, "farms", 0, "Farms represented (SYS02, 2021-2023 mean)")
add("awu_total", sum(cells$awu), "AWU", 0, "Annual work units represented")
samp <- readr::read_csv("output/tab_sample.csv", show_col_types = FALSE)
add("share_farms_dropped", 100 * sum(samp$farms[samp$status != "kept"]) / sum(samp$farms), "%", 1,
    "Farms in cells dropped (missing year, suppressed variable or no unpaid labour)")
add("bandwidth", h, "log points", 2, paste("Bandwidth on log economic size:", bw_method))
add("bw_fallback", as.numeric(bw_method != "np::npcdistbw cv.ls"), "", 0, "1 if the normal-reference bandwidth was used")
add("cells_few_neighbours", sum(neigh < m), "groups", 0, "Groups with fewer than m neighbours within the bandwidth")
for (v in ind) {
  add(paste0("lb_", v), 100 * mean(c_main[[paste0("lb_", v)]]), "%", 0,
      paste("Share of draws with", v, "at the 5% lower share bound (conditional score)"))
}
add("mc_se_median", median(c_main$mc_se), "", 3, "Median Monte Carlo standard error of the conditional score")
add("rho_size_u", cor(cells$score_u, cells$size, method = "spearman"), "", 2, "Spearman: EU-wide score vs economic size")
add("rho_size_c", cor(cells$score_c, cells$size, method = "spearman"), "", 2, "Spearman: similar-size score vs economic size")
add("mean_q", weighted.mean(cells$q, cells$farms), "", 2, "Farm-weighted mean of Q = similar-size / EU-wide score")
add("gap_log", 100 * dec[["gap"]], "log points", 0, paste("Mean log score gap,", large_band, "vs", small_band))
add("within_log", 100 * dec[["within"]], "log points", 0, "Within-size part of the gap")
add("frontier_log", 100 * dec[["frontier"]], "log points", 0, "Frontier part of the gap")
add("share_frontier", 100 * dec[["share_frontier"]], "%", 0, "Share of the gap due to the size-specific frontier")
add("share_frontier_lo", 100 * ci[1, "share_frontier"], "%", 0, "90% interval, lower (member-state cluster bootstrap)")
add("share_frontier_hi", 100 * ci[2, "share_frontier"], "%", 0, "90% interval, upper")
add("within_lo", 100 * ci[1, "within"], "log points", 0, "Within-size part, 90% interval, lower")
add("within_hi", 100 * ci[2, "within"], "log points", 0, "Within-size part, 90% interval, upper")
add("frontier_lo", 100 * ci[1, "frontier"], "log points", 0, "Benchmark (frontier) part, 90% interval, lower")
add("frontier_hi", 100 * ci[2, "frontier"], "log points", 0, "Benchmark (frontier) part, 90% interval, upper")
add("boot_fixed", as.numeric(fixed), "", 0, "1 if the bootstrap held scores fixed")
add("low_u", lf[["low_u"]], "farms", 0, "Farms in the low-scoring third, EU-wide comparison")
add("low_c", lf[["low_c"]], "farms", 0, "Farms in the low-scoring third, similar-size comparison")
add("low_both", lf[["both"]], "farms", 0, "Farms in the low third in both comparisons")
add("share_low_stay", 100 * lf[["both"]] / lf[["low_u"]], "%", 0, "Share of EU-wide low-third farms that stay low among similar-sized groups")
add("share_low_stay_lo", 100 * ci[1, "stay"], "%", 0, "90% interval, lower")
add("share_low_stay_hi", 100 * ci[2, "stay"], "%", 0, "90% interval, upper")
add("awu_low_u", sum(cells$awu[cells$ter_u == "low"]), "AWU", 0, "Annual work units (full-time equivalents) in the low third, EU-wide")
add("awu_low_c", sum(cells$awu[cells$ter_c == "low"]), "AWU", 0, "Annual work units (full-time equivalents) in the low third, similar size")
add("small_low_share_u", band_tab$share_low_u[1], "%", 0, paste("Share of farms in the low third, groups averaging", small_band, "(EU-wide)"))
add("small_low_share_c", band_tab$share_low_c[1], "%", 0, paste("Same, similar-size comparison"))
add("large_low_share_u", tail(band_tab$share_low_u, 1), "%", 0, paste("Share of farms in the low third, groups averaging", large_band, "(EU-wide)"))
add("large_low_share_c", tail(band_tab$share_low_c, 1), "%", 0, "Same, similar-size comparison")
add("anchor_share_medhigh", if (nrow(anchor)) w_share(anchor$ter_u != "low", anchor$farms) else NA_real_, "%", 0,
    "Farms in groups averaging >= EUR 500k SO scoring medium or high, EU-wide (brief: 87%, farm level)")
add("anchor_cells", nrow(anchor), "groups", 0, "Groups averaging >= EUR 500k SO")
add("r1_share_frontier", 100 * dec_r1[["share_frontier"]], "%", 0, "R1 (percentile ranks): share of the gap due to the frontier")
add("r1_low_stay", 100 * lf_r1[["both"]] / lf_r1[["low_u"]], "%", 0, "R1: share of low-third farms that stay low")
add("r2_share_frontier", 100 * dec_r2[["share_frontier"]], "%", 0, "R2 (within type): share of the gap due to the frontier")
add("r1_within_log", 100 * dec_r1[["within"]], "log points", 0, "R1: within-size part")
add("r2_within_log", 100 * dec_r2[["within"]], "log points", 0, "R2: within-size part")
dense <- neigh >= m
dec_dense <- decomp(cells$score_u[dense], cells$score_c[dense], cells$band[dense], cells$farms[dense])
add("dense_cells", sum(dense), "groups", 0, "Groups with at least m neighbours within the bandwidth")
add("dense_gap_log", 100 * dec_dense[["gap"]], "log points", 0, "Gap, groups with >= m neighbours")
add("dense_within_log", 100 * dec_dense[["within"]], "log points", 0, "Within-size part, groups with >= m neighbours")
add("share_frontier_dense", 100 * dec_dense[["share_frontier"]], "%", 0, "Benchmark share, groups with >= m neighbours")
add("large_low_share_c_dense",
    with(cells[dense & cells$band == large_band, ], w_share(ter_c == "low", farms)), "%", 0,
    "Low-third share (similar size), largest band, groups with >= m neighbours")
add("few_neigh_large", sum(!dense & cells$band == large_band), "groups", 0, "Groups in the largest band with fewer than m neighbours")
plro <- cells$geo %in% c("PL", "RO")
add("plro_share_low_u", w_share(plro & cells$ter_u == "low", cells$farms) / w_share(cells$ter_u == "low", cells$farms) * 100,
    "%", 0, "PL and RO share of farms in the low third, EU-wide")
add("plro_share_low_c", w_share(plro & cells$ter_c == "low", cells$farms) / w_share(cells$ter_c == "low", cells$farms) * 100,
    "%", 0, "PL and RO share of farms in the low third, similar size")
lf_cw <- low_farms(cells$score_u, cells$score_c, rep(1, n))
add("stay_cells", 100 * lf_cw[["both"]] / lf_cw[["low_u"]], "%", 0, "Cell-weighted check: share of low-third groups that stay low")
add("stay_baseline", 100 / 3, "%", 0, "Stay-low share expected if the two rankings were unrelated")
add("r2_low_stay", 100 * lf_r2[["both"]] / lf_r2[["low_u"]], "%", 0, "R2: share of low-third farms that stay low")
add("bw_diag_min", min(bw_diag), "", 2, "Lowest Spearman of Q across bandwidth x0.5 and x2")

saveRDS(list(cells = cells, dec = dec, ci = ci, bands = levels(cells$band), small = small_band,
             large = large_band, h = h, bw_method = bw_method),
        "output/cache/results.rds")
print(kn_read(kn_file), n = Inf)
write_session_info("output")
