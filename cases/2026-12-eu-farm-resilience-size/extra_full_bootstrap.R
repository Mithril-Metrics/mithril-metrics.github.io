# extra_full_bootstrap.R: optional check, run by hand (NOT part of run_all.R).
# Case: 2026-12-eu-farm-resilience-size
# The main run used the pre-set fallback (scores held fixed) because a full bootstrap would take
# over 2 hours. This script runs the full version: each replicate redraws member states,
# re-normalises, re-scores (inner draws as in 00_meta.yml) and recomputes the decomposition and the
# low-third overlap. Bandwidth fixed at its full-sample value, as in 03.
# Runs replicates in parallel on all cores but one and saves after each batch: if it stops,
# run it again and it continues where it left off.
# Usage: setwd("C:/.../AgEcon/Issue 11")
#        source("extra_full_bootstrap.R")
# Input: output/cache/results.rds (from 03_analyse.R)
# Output: output/tab_bootstrap_full.csv, new keys in output/key_numbers.csv (*_full_*), redrawn figures
# Rerun this after every run of run_all.R: 03_analyse.R resets key_numbers.csv.
# (03_analyse.R deletes earlier full-bootstrap replicates, so each run starts clean.)

stopifnot("Run this script from the issue folder (AgEcon/Issue 11)" = file.exists("00_meta.yml"))
stopifnot("Run run_all.R first" = file.exists("output/cache/results.rds"))
options(acutils.data_dir = "data_raw")
suppressPackageStartupMessages(library(acutils))
plan <- yaml::read_yaml("00_meta.yml", fileEncoding = "UTF-8")$plan
res <- readRDS("output/cache/results.rds")
cells <- as.data.frame(res$cells)
out_file <- "output/tab_bootstrap_full.csv"
reps <- plan$bootstrap$reps

# Same scoring code as 03_analyse.R, packed into one environment for the workers.
setup <- function(plan, h, small_band, large_band, band_levels) {
  force(plan)
  force(h)
  force(small_band)
  force(large_band)
  force(band_levels)
  ind <- names(plan$indicators)
  good <- vapply(plan$indicators, function(x) isTRUE(x$good), logical(1))
  lo <- plan$pie_share[[1]]
  hi <- plan$pie_share[[2]]
  m <- plan$order_m
  k_ind <- length(ind)
  pie_dir <- c(rep(">=", k_ind), rep("<=", k_ind))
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
  pie_rows <- function(yi) {
    k <- length(yi)
    rbind(diag(yi) - lo * matrix(yi, k, k, byrow = TRUE), diag(yi) - hi * matrix(yi, k, k, byrow = TRUE))
  }
  order_m <- function(Y, prob, draws) {
    vapply(seq_len(nrow(Y)), function(i) {
      p <- prob(i)
      pie <- pie_rows(Y[i, ])
      mean(vapply(seq_len(draws), function(b) {
        peers <- Y[sample.int(nrow(Y), m, replace = TRUE, prob = p), , drop = FALSE]
        lpSolve::lp("max", Y[i, ], rbind(peers, pie), c(rep("<=", m), pie_dir),
                    c(rep(1, m), rep(0, 2 * k_ind)))$objval
      }, numeric(1)))
    }, numeric(1))
  }
  epan <- function(u) ifelse(abs(u) < 1, 0.75 * (1 - u^2), 0)
  wq <- function(x, w, p) {
    o <- order(x)
    cw <- (cumsum(w[o]) - w[o] / 2) / sum(w)
    approx(cw, x[o], xout = p, rule = 2, ties = "ordered")$y
  }
  is_low <- function(x, w) x < wq(x, w, 1 / 3)
  one_rep <- function(cells, geos) {
    g <- sample(geos, length(geos), replace = TRUE)
    d <- cells[unlist(lapply(g, function(x) which(cells$geo == x))), ]
    Y <- norm_minmax(d)
    z <- log(d$size)
    su <- order_m(Y, function(i) NULL, plan$bootstrap$inner_draws)
    sc <- order_m(Y, function(i) epan((z - z[i]) / h), plan$bootstrap$inner_draws)
    band <- factor(d$band, levels = band_levels)
    w <- d$farms
    if (!any(band == large_band) || !any(band == small_band)) return(rep(NA_real_, 8))
    wm <- function(x, b) weighted.mean(x[band == b], w[band == b])
    gap <- wm(log(su), large_band) - wm(log(su), small_band)
    within <- wm(log(sc), large_band) - wm(log(sc), small_band)
    lu <- is_low(su, w)
    lc <- is_low(sc, w)
    c(gap = gap, within = within, frontier = gap - within, share_frontier = (gap - within) / gap,
      low_u = sum(w[lu]) / sum(w), low_c = sum(w[lc]) / sum(w), both = sum(w[lu & lc]) / sum(w),
      stay = sum(w[lu & lc]) / sum(w[lu]))
  }
  environment()
}
env <- setup(plan, res$h, res$small, res$large, res$bands)

done <- if (file.exists(out_file)) readr::read_csv(out_file, show_col_types = FALSE) else NULL
todo <- reps - if (is.null(done)) 0 else nrow(done)
cat("Replicates done:", reps - todo, "of", reps, "\n")
if (todo > 0) {
  n_cores <- max(1, parallel::detectCores() - 1)
  cat("Running on", n_cores, "cores. Each batch of", n_cores, "replicates takes about 3-4 minutes.\n")
  cl <- parallel::makeCluster(n_cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterSetRNGStream(cl, plan$seed + reps - todo)
  geos <- unique(cells$geo)
  t0 <- Sys.time()
  while (todo > 0) {
    k <- min(n_cores, todo)
    batch <- parallel::parLapply(cl, seq_len(k), function(j, env, cells, geos) env$one_rep(cells, geos),
                                 env = env, cells = cells, geos = geos)
    batch <- as.data.frame(do.call(rbind, batch))
    readr::write_csv(batch, out_file, append = file.exists(out_file))
    todo <- todo - k
    el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    cat(sprintf("%d of %d done | %.0f min elapsed | about %.0f min left\n", reps - todo, reps, el,
                el / (reps - todo - (if (is.null(done)) 0 else nrow(done))) * todo))
  }
}

boot <- readr::read_csv(out_file, show_col_types = FALSE)
alpha <- (1 - plan$bootstrap$level) / 2
ci <- sapply(boot, quantile, probs = c(alpha, 1 - alpha), na.rm = TRUE)
src <- "FSDN standard results, FADN region x type of farming, 2021-2023"
add <- function(key, value, description, unit = "%") {
  kn_add(key, value = value, unit = unit, digits = 0, description = description, source = src,
         file = "output/key_numbers.csv")
}
add("share_frontier_full_lo", 100 * ci[1, "share_frontier"], "Full bootstrap (re-estimated scores): 90% interval, lower")
add("share_frontier_full_hi", 100 * ci[2, "share_frontier"], "Full bootstrap: 90% interval, upper")
add("share_low_stay_full_lo", 100 * ci[1, "stay"], "Full bootstrap: stay-low share, 90% interval, lower")
add("share_low_stay_full_hi", 100 * ci[2, "stay"], "Full bootstrap: stay-low share, 90% interval, upper")
add("within_full_lo", 100 * ci[1, "within"], "Full bootstrap: within-size part, 90% interval, lower", "log points")
add("within_full_hi", 100 * ci[2, "within"], "Full bootstrap: within-size part, 90% interval, upper", "log points")
add("frontier_full_lo", 100 * ci[1, "frontier"], "Full bootstrap: benchmark part, 90% interval, lower", "log points")
add("frontier_full_hi", 100 * ci[2, "frontier"], "Full bootstrap: benchmark part, 90% interval, upper", "log points")
cat("\nFull bootstrap,", sum(complete.cases(boot)), "usable replicates. 90% intervals:\n")
print(round(100 * ci[, c("share_frontier", "stay")], 1))
cat("\nRedrawing the figures with the full-bootstrap intervals...\n")
source("04_figures.R", local = new.env())
cat("Upload the contents of output/ again (not cache/).\n")
