# ============================================================
# Script: add_heat_index_cz.R
# Purpose: Add Fahrenheit temperatures, NWS heat index and day of week to the
#          CZ daily panel. R port of the co-authors' "0a.Add heat index to cz
#          data.do".
# Inputs:  clean_dir/tx_cz_daily_panel.parquet
# Outputs: intermediate_dir/tx_cz_daily_panel_hi.parquet
#          intermediate_dir/tx_cz_daily_panel_hi.dta  (variable labels kept,
#            for co-authors who work in Stata)
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Skips if both outputs already exist. To rebuild after changing this script:
#   rebuild <- TRUE; source("DeathStar/build/add_heat_index_cz.R")

source("DeathStar/utils/project_paths.R")
source("DeathStar/utils/heat_index.R")

library(arrow)
library(dplyr)
library(haven)

if (!exists("rebuild")) rebuild <- FALSE

panel_in    <- file.path(paths$clean_dir, "tx_cz_daily_panel.parquet")
parquet_out <- file.path(paths$intermediate_dir, "tx_cz_daily_panel_hi.parquet")
dta_out     <- file.path(paths$intermediate_dir, "tx_cz_daily_panel_hi.dta")

if (file.exists(parquet_out) && file.exists(dta_out) && !rebuild) {
  cat("Already built, skipping (set rebuild <- TRUE to redo):\n ", parquet_out, "\n ", dta_out, "\n")
} else {
  panel <- read_parquet(panel_in)

  panel <- panel %>%
    rename(date_time = date) %>%
    mutate(
      # The parquet stores midnight UTC timestamps; read the calendar day in UTC.
      date     = as.Date(date_time, tz = "UTC"),
      tmean_f  = tmean * 9 / 5 + 32,
      tmax_f   = tmax * 9 / 5 + 32,
      hi_tmax  = heat_index_f(tmax_f, rh_mean),
      hi_tmean = heat_index_f(tmean_f, rh_mean),
      dow      = as.integer(format(date, "%w"))   # 0 = Sunday ... 6 = Saturday
    ) %>%
    relocate(date, .after = cz_name) %>%
    relocate(dow, .after = doy)

  stopifnot(all(panel$dow %in% 0:6),
            !anyNA(panel$date))

  write_parquet(panel, parquet_out)
  cat("Wrote", parquet_out, "\n")

  # ── Stata copy, with the variable labels from 0a ────────────────────────────
  labels <- c(
    cz_id = "Commuting zone ID (CZ2020 definitions), string",
    cz_name = "Commuting zone name",
    date = "Calendar date (YYYY-MM-DD)",
    year = "Calendar year", month = "Month", day = "Day of month (1-31)",
    doy = "Day of year", dow = "Day of week",
    week = "ISO week number of year (1-53)", quarter = "Calendar quarter (1-4)",
    ppt = "Total daily precip, mm (PRISM), CZ area-wtd mean",
    tmax = "Daily max temp, deg C (PRISM), CZ area-wtd mean",
    tmin = "Daily min temp, deg C (PRISM), CZ area-wtd mean",
    tmean = "Daily mean temp, deg C (PRISM), CZ area-wtd mean",
    tdmean = "Daily mean dew point, deg C (PRISM), CZ area-wtd mean",
    rh_mean = "Daily mean rel humidity, % (0-100), from tmean/tdmean",
    vpd_mean = "Daily mean vapor pressure deficit, kPa, from tmean/tdmean",
    n_counties = "Number of TX counties comprising this CZ",
    area_km2 = "CZ polygon land area, sq km",
    centroid_lon = "CZ polygon centroid longitude, dec degrees (WGS84)",
    centroid_lat = "CZ polygon centroid latitude, dec degrees (WGS84)",
    geo_vintage = "Census county-boundary vintage for county-to-CZ crosswalk",
    prism_stability = "PRISM release maturity: stable/provisional/early",
    visits_inst_home = "Institutional (SV2) bills, CZ-day, by worker home ZIP",
    visits_inst_fac = "Institutional (SV2) bills, CZ-day, by treatment facility ZIP",
    visits_prof_home = "Professional (SV1) bills, CZ-day, by worker home ZIP",
    visits_prof_fac = "Professional (SV1) bills, CZ-day, by treatment facility ZIP",
    inst_covered = "1 if date is within institutional billing coverage window",
    prof_covered = "1 if date is within professional billing coverage window",
    in_austin = "1 if City of Austin overlaps this CZ (time-varying boundary)",
    in_dallas = "1 if City of Dallas overlaps this CZ (time-varying boundary)",
    in_san_antonio = "1 if City of San Antonio overlaps this CZ (time-varying bound.)",
    tmean_f = "Daily mean temp, deg F (PRISM), CZ area-wtd mean",
    tmax_f = "Daily max temp, deg F (PRISM), CZ area-wtd mean",
    hi_tmean = "Daily heat index based on tmean and rh_mean, deg F",
    hi_tmax = "Daily heat index based on tmax and rh_mean, deg F"
  )

  stata_df <- as.data.frame(panel)
  for (v in intersect(names(labels), names(stata_df))) attr(stata_df[[v]], "label") <- labels[[v]]
  stata_df$month <- labelled(as.integer(stata_df$month),
                             labels = setNames(1:12, month.abb), label = labels[["month"]])
  stata_df$dow <- labelled(as.integer(stata_df$dow),
                           labels = setNames(0:6, c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")),
                           label = labels[["dow"]])
  write_dta(stata_df, dta_out)
  cat("Wrote", dta_out, "\n")

  print(summary(panel[, c("tmean_f", "tmax_f", "hi_tmean", "hi_tmax")]))
}
