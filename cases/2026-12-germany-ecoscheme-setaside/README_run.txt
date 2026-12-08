Issue 10 — Does Germany's set-aside eco-scheme pay most where arable land earns least?
Case id (GitHub): cases/2026-12-germany-ecoscheme-setaside/

0. Put the two manual files in AgEcon/Issue 10/data_raw/ (already there if you saved them as asked):
     fsdn_de_tf8_2022-2024.xlsx
     yields_41241-01-03-4_2020-2024.csv
1. Unzip this archive into AgEcon/Issue 10/ (the files sit directly in that folder).
2. Open R or RStudio and set the working directory to that folder:
     setwd("C:/Users/ge53kiw/Downloads/AgEcon/Issue 10")
3. First run 01 and 02 only:
     source("01_get_data.R")
     source("02_clean.R")
   01 downloads the two parliamentary PDFs, three census tables (regionalstatistik.de) and the
   BKG district boundaries. 02 prints which census columns it picked (arable land, farms,
   livestock units, organic area) and the four city merges marked check = TRUE in
   city_merge.csv (Ingolstadt, Erlangen, Nürnberg, Augsburg). If a merge looks wrong on a map,
   change it in city_merge.csv now, before any result exists. Then run everything:
     source("run_all.R")
4. Upload the contents of output/ to the chat (figures, key_numbers.csv, tab_*, sessionInfo.txt,
   run_log.txt). Do NOT upload data_raw/.
5. Optional: delete data_raw/ afterwards, but keep the two manual files if you may rerun.

If a script stops with an error, upload output/run_log.txt (or paste the error).
If 01 cannot reach daten.gdz.bkg.bund.de, download vg2500_12-31.utm32s.shape.zip by hand from
the BKG open-data page and unzip it into data_raw/vg2500/.
One-time setup: remotes::install_github("Mithril-Metrics/mithril-metrics.github.io", subdir = "acutils")
