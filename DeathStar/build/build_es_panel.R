# ============================================================
# Script: build_es_panel.R
# Purpose: Build the ZCTA x day estimation panel for the ordinance event
#          studies: heat index, hot-day and temperature-bin variables, and
#          treated / control / dropped group assignment per event.
# Inputs:  clean_dir/tx_zcta_daily_panel.parquet
#            (needs in_austin, in_dallas, in_san_antonio; see step 34)
#          raw_dir/ordinances/Anti-deathstar_ordinances.xlsx
# Outputs: intermediate_dir/es_zcta_panel.parquet
#          intermediate_dir/logs/build_es_panel.log
# Author: EK  Date: 2026-10-27
# ============================================================
#
# Group codes (columns grp_adopt_dallas, grp_repeal): 1 = treated, 0 = control,
# 2 = San Antonio city ZCTAs (kept only for the log-only sanity check; never in
# a main sample), NA = dropped (buffer ZCTAs, Austin CZ for the Dallas adoption
# study, the rest of the San Antonio CZ).
#
# Treatment is fixed at a base date per event (the event's effective date):
# a ZCTA is treated if it intersects the city on that date, and stays treated
# for the whole window, so annexation does not move ZCTAs in and out.
#
# Skips if the output exists. To rebuild:  rebuild <- TRUE; source(this file)

source("DeathStar/utils/project_paths.R")
source("DeathStar/utils/heat_index.R")
source("DeathStar/analysis/es_config.R")

library(arrow)
library(dplyr)

if (!exists("rebuild")) rebuild <- FALSE

panel_in <- file.path(paths$clean_dir, "tx_zcta_daily_panel.parquet")
out_file <- file.path(paths$intermediate_dir, "es_zcta_panel.parquet")

if (file.exists(out_file) && !rebuild) {
  cat("Already built, skipping (set rebuild <- TRUE to redo):\n ", out_file, "\n")
} else {
  stop_log <- start_log("build_es_panel")
  t0 <- Sys.time()

  ord <- load_ordinance_dates()
  cat("Ordinance dates read from the sheet:\n")
  print(ord, row.names = FALSE)
  ev <- make_events(ord)

  keep <- c("zcta5", "date", "year", "month", "cz_id", "tmax", "rh_mean",
            "visits_inst_home", "visits_inst_fac", "visits_prof_home", "visits_prof_fac",
            "inst_covered", "prof_covered", "in_austin", "in_dallas", "in_san_antonio")
  d <- open_dataset(panel_in) %>% select(all_of(keep)) %>% collect()
  d$date <- as.Date(d$date, tz = "UTC")   # midnight UTC timestamps
  cat("\nRead", nrow(d), "rows,", n_distinct(d$zcta5), "ZCTAs\n")

  if (anyNA(d[c("in_austin", "in_dallas", "in_san_antonio")])) {
    stop("in_* columns have NAs. Re-run the step-34 city-indicator join; do not rebuild silently.")
  }

  # ── Base-date city membership, one row per ZCTA ────────────────────────────
  at <- function(dt, col) unique(d$zcta5[d$date == dt & d[[col]]])
  dallas_adopt  <- at(ev$adoption_dallas$event_date, "in_dallas")
  dallas_repeal <- at(hb2127_date, "in_dallas")
  austin_repeal <- at(hb2127_date, "in_austin")
  sa_city       <- at(ord$effective[ord$city == "San Antonio"], "in_san_antonio")

  cat("\nTreated ZCTAs at the base dates:\n")
  cat("  Dallas, adoption (", format(ev$adoption_dallas$event_date), "):", length(dallas_adopt), "\n")
  cat("  Dallas, repeal   (", format(hb2127_date), "):", length(dallas_repeal), "\n")
  cat("  Austin, repeal   (", format(hb2127_date), "):", length(austin_repeal), "\n")
  cat("  San Antonio city (sanity check only):", length(sa_city), "\n")
  ever_dallas <- unique(d$zcta5[d$in_dallas])
  cat("  Annexation: Dallas ZCTAs ever in the city =", length(ever_dallas),
      "; fixing the 2016 set leaves out", length(setdiff(ever_dallas, dallas_adopt)),
      "(", paste(setdiff(ever_dallas, dallas_adopt), collapse = ", "), ")\n")

  zc <- d %>% group_by(zcta5) %>% summarise(cz_id = first(cz_id), .groups = "drop")
  zc <- zc %>% mutate(
    grp_adopt_dallas = case_when(
      zcta5 %in% sa_city ~ 2L,
      cz_id == sa_cz ~ NA_integer_,                   # rest of the SA CZ
      cz_id == austin_cz ~ NA_integer_,               # Austin already treated (2010)
      zcta5 %in% dallas_adopt ~ 1L,
      cz_id == dallas_cz ~ NA_integer_,               # buffer
      TRUE ~ 0L),
    grp_repeal = case_when(
      zcta5 %in% sa_city ~ 2L,
      cz_id == sa_cz ~ NA_integer_,
      zcta5 %in% c(dallas_repeal, austin_repeal) ~ 1L,
      cz_id %in% c(dallas_cz, austin_cz) ~ NA_integer_,   # buffer
      TRUE ~ 0L))
  cat("\nGroup sizes (ZCTAs):\n")
  print(table(adoption_dallas = zc$grp_adopt_dallas, useNA = "ifany"))
  print(table(repeal = zc$grp_repeal, useNA = "ifany"))

  # Controls must be the same ZCTAs as treated, in the same CZs, across the window
  stopifnot(!any(zc$grp_adopt_dallas %in% 1L & zc$cz_id != dallas_cz))

  d <- d %>% select(-cz_id) %>% inner_join(zc, by = "zcta5") %>%
    filter(!(is.na(grp_adopt_dallas) & is.na(grp_repeal)))

  # ── Heat ───────────────────────────────────────────────────────────────────
  d$tmax_f   <- d$tmax * 9 / 5 + 32
  d$hi_tmax  <- heat_index_f(d$tmax_f, d$rh_mean)
  d$hot      <- as.integer(d$hi_tmax >= hi_cutoff)
  d$tbin     <- as.integer(cut(d$tmax_f, tbin_breaks, labels = FALSE, right = FALSE))
  cat("\nRows with missing heat index (dropped from heat specs):", sum(is.na(d$hot)), "\n")
  cat("Share of ZCTA-days with hi_tmax >= ", hi_cutoff, ":", round(mean(d$hot, na.rm = TRUE), 3), "\n")
  d <- d %>% select(-tmax, -rh_mean)

  write_parquet(d, out_file)
  cat("\nWrote", out_file, ":", nrow(d), "rows,", n_distinct(d$zcta5), "ZCTAs,",
      round(file.size(out_file) / 1e6), "MB\n")
  cat("Elapsed:", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  stop_log()
}
