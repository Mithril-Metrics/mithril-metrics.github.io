Issue 11 — How much does farm size shape an EU farm resilience score?
Case id (GitHub): cases/2026-12-eu-farm-resilience-size/

0. Copy the FSDN export of 2026-12-09 (the Issue 9 file) to
     data_raw/fsdn_region_tf8_crops_2026-12-09.xlsx
   (same name; it holds all the variables this case needs).
1. Unzip this archive into AgEcon/Issue 11/ (the files sit directly in that folder).
2. Open R or RStudio and set the working directory to that folder:
     setwd("C:/.../AgEcon/Issue 11")
3. Run:
     source("run_all.R")
   01 installs missing packages (lpSolve, np). The scores take a few minutes; the member-state
   bootstrap (99 replicates) runs about 25-45 minutes. If it would take over 2 hours it switches
   to the pre-set fallback by itself and says so in the log.
4. Upload the contents of output/ to the chat (figures, key_numbers.csv, tab_*, sessionInfo.txt,
   run_log.txt). Do NOT upload data_raw/ or output/cache/.
5. Optional: delete data_raw/ afterwards.

If a script stops with an error, upload output/run_log.txt (the error is at the end).
One-time setup: remotes::install_github("Mithril-Metrics/mithril-metrics.github.io", subdir = "acutils")
