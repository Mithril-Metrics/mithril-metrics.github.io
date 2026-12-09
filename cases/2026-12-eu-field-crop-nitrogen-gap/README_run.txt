Issue 9 — How much of the 2026 fertiliser cost rise do EU field-crop farms face, and how much comes with nitrogen use above best practice?
Case id (GitHub): cases/2026-12-eu-field-crop-nitrogen-gap/

0. Two FSDN exports must be in data_raw/: fsdn_region_tf8_crops_2026-12-03.xlsx (DEA variables) and
   fsdn_region_tf8_resilience_2026-12-09.xlsx (crop components; see manual_steps in 00_meta.yml).
1. Unzip this archive into AgEcon/Issue 9/ (the files sit directly in that folder).
2. Open R or RStudio and set the working directory to that folder:
     setwd("C:/.../AgEcon/Issue 9")
3. First run 01 and 02 only:
     source("01_get_data.R")
     source("02_clean.R")
   02 prints the regions assigned by rows of climate_lookup.csv marked check = TRUE. Check them
   on the EEA biogeographical map and change a group in climate_lookup.csv only now, before any
   result exists. Then run everything:
     source("run_all.R")
   01 needs the internet (Eurostat). 03_analyse.R takes about 3-6 minutes (subsampling).
4. Upload the contents of output/ to the chat (figures, key_numbers.csv, tab_*, sessionInfo.txt, run_log.txt).
   Do NOT upload data_raw/.
5. Optional: delete data_raw/ afterwards. 01_get_data.R downloads the Eurostat tables again;
   the FSDN export is manual (keep a copy if you may rerun).

If a script stops with an error, upload output/run_log.txt (or paste the error).
One-time setup: remotes::install_github("Mithril-Metrics/mithril-metrics.github.io", subdir = "acutils")
