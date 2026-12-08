# ============================================================
# Script: build_did_panel.R
# Purpose: Build the ZCTA x day panel for the Dallas-ordinance and HB 2127
#          repeal difference-in-differences / event studies: treated and
#          control group codes (with and without suburbs), a fixed CZ per
#          design, temperature bins. Institutional bills only.
# Inputs:  clean_dir/tx_zcta_daily_panel.parquet
#            (needs in_austin, in_dallas, in_san_antonio; see step 34)
#          raw_dir/ordinances/Anti-deathstar_ordinances.xlsx
# Outputs: intermediate_dir/did_zcta_panel.parquet
#          intermediate_dir/logs/build_did_panel.log
# Author: EK  Date: 2026-12-08
# ============================================================
#
# Plan: DeathStar/analysis/PLAN_did_ordinances.md (section 3 and 7.1).
#
# Group columns (1 = treated, 0 = control, NA = excluded):
#   grp_did_dallas      treated: in Dallas on the Dallas effective date
#   grp_did_repeal      treated: in Dallas or Austin on 2023-08-31
#   grp_did_repeal_sa   treated: in San Antonio on 2023-08-31 (falsification)
#   *_nosub             the same, with non-city ZCTAs in the Dallas, Austin and
#                       San Antonio CZs also dropped from the controls
# ZIP 75054 (inside Dallas from the 2020 ZCTA vintage, not treated in 2016) is
# excluded from every design. Other cities' ZCTAs are excluded from a design.
#
# Skips if the output exists. To rebuild:  rebuild <- TRUE; source(this file)

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/es_config.R")

library(arrow)
library(dplyr)

if (!exists("rebuild")) rebuild <- FALSE

panel_in <- file.path(paths$clean_dir, "tx_zcta_daily_panel.parquet")
out_file <- file.path(paths$intermediate_dir, "did_zcta_panel.parquet")
zip_dropped <- "75054"

if (file.exists(out_file) && !rebuild) {
  cat("Already built, skipping (set rebuild <- TRUE to redo):\n ", out_file, "\n")
} else {
  stop_log <- start_log("build_did_panel")
  t0 <- Sys.time()

  ord <- load_ordinance_dates()
  cat("Ordinance dates read from the sheet:\n"); print(ord, row.names = FALSE)
  dallas_date <- ord$effective[ord$city == "Dallas"]
  ref_date    <- hb2127_date - 1          # 2023-08-31: city membership for the repeal designs
  stopifnot(length(dallas_date) == 1)

  keep <- c("zcta5", "date", "cz_id", "tmax", "visits_inst_home", "visits_inst_fac",
            "inst_covered", "in_austin", "in_dallas", "in_san_antonio")
  d <- open_dataset(panel_in) %>% select(all_of(keep)) %>% collect()
  d$date <- as.Date(d$date, tz = "UTC")   # midnight UTC timestamps
  cat("\nRead", nrow(d), "rows,", n_distinct(d$zcta5), "ZCTAs\n")
  if (anyNA(d[c("in_austin", "in_dallas", "in_san_antonio")])) {
    stop("in_* columns have NAs. Re-run the step-34 city-indicator join; do not rebuild silently.")
  }

  # ── City membership at the reference dates ─────────────────────────────────
  at <- function(dt, col) unique(d$zcta5[d$date == dt & d[[col]]])
  dal_start <- at(dallas_date, "in_dallas")
  dal_ref   <- at(ref_date, "in_dallas")
  aus_ref   <- at(ref_date, "in_austin")
  sa_ref    <- at(ref_date, "in_san_antonio")
  cat("\nCity ZCTAs: Dallas on", format(dallas_date), "=", length(dal_start),
      "; Dallas on", format(ref_date), "=", length(dal_ref),
      "; Austin =", length(aus_ref), "; San Antonio =", length(sa_ref), "\n")
  cat("Dallas ZCTAs on", format(ref_date), "but not on", format(dallas_date), ":",
      paste(setdiff(dal_ref, dal_start), collapse = ", "), "\n")
  cat("Dallas ZCTAs on", format(dallas_date), "but not on", format(ref_date), ":",
      paste(setdiff(dal_start, dal_ref), collapse = ", "), "\n")
  stopifnot(zip_dropped %in% dal_ref, !(zip_dropped %in% dal_start),
            setequal(setdiff(dal_ref, dal_start), zip_dropped),
            length(intersect(dal_ref, aus_ref)) == 0, length(intersect(dal_ref, sa_ref)) == 0,
            length(intersect(aus_ref, sa_ref)) == 0)

  # ── One row per ZCTA: fixed CZ per design, and CZs ever seen ───────────────
  # Fixed cz_id = the CZ on the design's event date; ZCTAs not yet in the panel
  # on that date (2020-vintage codes in the Dallas design) use their first one.
  first_cz <- d %>% arrange(zcta5, date) %>% group_by(zcta5) %>%
    summarise(first_cz = first(cz_id), .groups = "drop")
  cz_on <- function(dt) d %>% filter(date == dt) %>% select(zcta5, cz = cz_id)
  zc <- first_cz %>%
    left_join(cz_on(dallas_date), by = "zcta5") %>% rename(cz_dallas_date = cz) %>%
    left_join(cz_on(hb2127_date), by = "zcta5") %>% rename(cz_repeal_date = cz) %>%
    mutate(cz_id_dallas = as.integer(coalesce(cz_dallas_date, first_cz)),
           cz_id_repeal = as.integer(coalesce(cz_repeal_date, first_cz)))
  city_czs <- c(dallas_cz, austin_cz, sa_cz)
  in_city_cz <- unique(d$zcta5[d$cz_id %in% city_czs])      # any cz_id ever a city CZ
  cat("ZCTAs with more than one cz_id over time:",
      sum(table(unique(d[c("zcta5", "cz_id")])$zcta5) > 1), "\n")

  # ── Group codes ────────────────────────────────────────────────────────────
  city_zctas <- unique(c(dal_start, dal_ref, aus_ref, sa_ref))
  suburb <- setdiff(in_city_cz, city_zctas)
  suburb <- setdiff(suburb, zip_dropped)
  cat("Suburb ZCTAs (non-city, ever in a city CZ):", length(suburb), "\n")
  mk <- function(treated, excluded) {
    g <- rep(0L, nrow(zc)); names(g) <- zc$zcta5
    g[zc$zcta5 %in% treated] <- 1L
    g[zc$zcta5 %in% excluded] <- NA_integer_
    g
  }
  excl_dallas <- c(aus_ref, sa_ref, zip_dropped)
  excl_repeal <- c(sa_ref, zip_dropped)
  excl_sa     <- c(dal_ref, aus_ref, zip_dropped)
  treated_rep <- setdiff(union(dal_ref, aus_ref), zip_dropped)
  zc$grp_did_dallas    <- mk(dal_start, excl_dallas)
  zc$grp_did_repeal    <- mk(treated_rep, excl_repeal)
  zc$grp_did_repeal_sa <- mk(sa_ref, excl_sa)
  for (g in c("grp_did_dallas", "grp_did_repeal", "grp_did_repeal_sa")) {
    zc[[paste0(g, "_nosub")]] <- ifelse(zc$zcta5 %in% suburb, NA_integer_, zc[[g]])
  }
  gcols <- grep("^grp_did_", names(zc), value = TRUE)

  # ── Count checks (plan 7.1): stop unless exact ─────────────────────────────
  cat("\nGroup sizes (distinct ZCTAs, whole panel, before any date window):\n")
  cnt <- do.call(rbind, lapply(gcols, function(g)
    data.frame(group = g, treated = sum(zc[[g]] %in% 1L), control = sum(zc[[g]] %in% 0L),
               excluded = sum(is.na(zc[[g]])))))
  print(cnt, row.names = FALSE)
  expect <- data.frame(
    group = gcols,
    treated = c(88, 142, 69, 88, 142, 69),
    control = c(1787, 1787, 1787, 1506, 1506, 1506))
  expect <- expect[match(cnt$group, expect$group), ]
  if (!all(cnt$treated == expect$treated & cnt$control == expect$control)) {
    print(cbind(cnt, expect_treated = expect$treated, expect_control = expect$control))
    stop("Group counts differ from the plan (section 7.1). Stop and report; do not adjust the definitions.")
  }
  if (any(!is.na(zc[zc$zcta5 == zip_dropped, gcols]))) stop("75054 has a non-NA group code.")
  for (g in gcols) if (any(zc$zcta5 %in% city_zctas & zc[[g]] %in% 0L)) stop("A city ZCTA is a control in ", g)
  cat("All count checks passed.\n")

  # ── Panel rows and variables ───────────────────────────────────────────────
  d <- d %>% select(-cz_id) %>% inner_join(zc[c("zcta5", "cz_id_dallas", "cz_id_repeal", gcols)], by = "zcta5")
  n0 <- nrow(d)
  d <- d %>% filter(inst_covered)
  cat("Dropped", n0 - nrow(d), "rows outside institutional coverage;",
      "coverage window in the panel:", format(min(d$date)), "to", format(max(d$date)), "\n")
  d$tmax_f <- d$tmax * 9 / 5 + 32
  d$tbin <- factor(tbin_labels[as.integer(cut(d$tmax_f, tbin_breaks, labels = FALSE, right = FALSE))],
                   levels = tbin_labels)
  cat("Rows with missing tmax_f:", sum(is.na(d$tmax_f)), "\n")
  print(table(d$tbin, useNA = "ifany"))
  d <- d %>% select(zcta5, date, cz_id_dallas, cz_id_repeal, visits_inst_home, visits_inst_fac,
                    inst_covered, tmax_f, tbin, all_of(gcols))

  write_parquet(d, out_file)
  cat("\nWrote", out_file, ":", nrow(d), "rows,", n_distinct(d$zcta5), "ZCTAs,",
      round(file.size(out_file) / 1e6), "MB\n")
  cat("Elapsed:", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  stop_log()
}
