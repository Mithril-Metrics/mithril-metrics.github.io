Issue 8 — How much can coffee revenue per hectare rise or fall over three years, and how much of that is price?
Case id (GitHub): cases/2026-12-coffee-income-swings/

1. Unzip this archive into AgEcon/Issue 8/ (the files sit directly in that folder).
2. Open R or RStudio and set the working directory to that folder:
     setwd("C:/.../AgEcon/Issue 8")
3. Run:
     source("run_all.R")
4. Upload the contents of output/ to the chat (figures, key_numbers.csv, tab_*, sessionInfo.txt, run_log.txt).
   Do NOT upload data_raw/.
5. Optional: delete data_raw/ afterwards. 01_get_data.R downloads it again if needed.

If a script stops with an error, upload output/run_log.txt (or paste the error).
One-time setup: remotes::install_github("Mithril-Metrics/mithril-metrics.github.io", subdir = "acutils")
