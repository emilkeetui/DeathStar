# ============================================================
# Script: rd_config.R
# Purpose: Shared constants, labels, plot theme and helpers for the San
#          Antonio RD / diff-in-disc analysis scripts (sourced, not run).
# Inputs:  intermediate_dir/tx_cz_daily_panel_hi.parquet (via load_sa_panel())
# Outputs: none (objects and functions only)
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Usage, after source("DeathStar/utils/project_paths.R"):
#   source("DeathStar/analysis/rd_config.R")

library(ggplot2)

# ── Constants ────────────────────────────────────────────────────────────────
sa_cz_id         <- "480"                         # San Antonio commuting zone
hi_cutoff        <- 95                            # ordinance heat-index trigger (F)
# SA ordinance effective date; HB 2127 pre-empted it the next day, so the period
# from this date on is the HB 2127 (post-repeal) period, not an ordinance period.
ordinance_date   <- as.Date("2023-08-31")
# HB 2127 took effect 2023-09-01. Judge Gamble declared it unconstitutional on
# 2023-08-30, but the State's appeal stayed that judgment, so no injunction delayed
# it. Sources: AG statement and Littler / Community Impact / Houston Press coverage,
# Aug-Sep 2023 (checked 2026-10-27). Texas Legislature Online bill history not consulted.
hb2127_date      <- as.Date("2023-09-01")
period_label     <- "after 2023-08-31 (HB 2127 period)"
pre_window_start <- as.Date("2021-01-01")         # start of the "pre-window" RD
alt_pre_start    <- as.Date("2018-01-01")         # alternative pre-period: date > 2017-12-31
outcomes         <- c("visits_inst_home", "visits_inst_fac",
                      "visits_prof_home", "visits_prof_fac")
did_bandwidths   <- c(5, 10, 15, 20)
did_main_bw      <- 15

# One lookup for axis labels in every script (from the panel's variable labels).
outcome_labels <- c(
  visits_inst_home = "Institutional bills, by worker home ZIP",
  visits_inst_fac  = "Institutional bills, by facility ZIP",
  visits_prof_home = "Professional bills, by worker home ZIP",
  visits_prof_fac  = "Professional bills, by facility ZIP"
)

# ── Figure style ─────────────────────────────────────────────────────────────
fig_width  <- 7
fig_height <- 5
fig_dpi    <- 300

theme_rd <- function() {
  theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 12),
          panel.grid.minor = element_blank(),
          legend.position = "bottom")
}

cutoff_vline <- function(x) {
  geom_vline(xintercept = x, colour = "red", linetype = "dashed")
}

# Save a ggplot at the shared size, into output/figures/.
save_fig <- function(plot, name) {
  out <- file.path(paths$output_dir, "figures", name)
  ggsave(out, plot, width = fig_width, height = fig_height, dpi = fig_dpi, bg = "white")
  invisible(out)
}

# Write to a log under intermediate_dir/logs/ (replaces the Stata .log).
# Returns the sink connection closer; call it at the end of the script.
start_log <- function(script_name) {
  log_dir <- file.path(paths$intermediate_dir, "logs")
  dir.create(log_dir, showWarnings = FALSE, recursive = TRUE)
  con <- file(file.path(log_dir, paste0(script_name, ".log")), open = "wt")
  sink(con, split = TRUE)
  function() { sink(); close(con) }
}

# ── Data ─────────────────────────────────────────────────────────────────────
# The San Antonio CZ daily panel with heat index (built by
# build/add_heat_index_cz.R). `date` is a Date.
load_sa_panel <- function() {
  f <- file.path(paths$intermediate_dir, "tx_cz_daily_panel_hi.parquet")
  if (!file.exists(f)) {
    stop("Missing ", f, ". Run DeathStar/build/add_heat_index_cz.R first.")
  }
  d <- arrow::read_parquet(f)
  d <- d[d$cz_id == sa_cz_id, ]
  d[order(d$date), ]
}

# ── Plot helpers ─────────────────────────────────────────────────────────────
# Binned RD plot built from rdrobust::rdplot() output (Stata `rdplot`).
# `x` is the running variable, `cut` the cutoff on the same scale as `x`.
rd_plot_gg <- function(y, x, cut, p = 4, title, xlab, ylab) {
  ok <- !is.na(y) & !is.na(x)
  rp <- rdrobust::rdplot(y[ok], x[ok], c = cut, p = p, hide = TRUE)
  bins <- rp$vars_bins
  poly <- rp$vars_poly
  # left and right fits each run left to right; x resets where the right side starts
  poly$side <- cumsum(c(0, diff(poly$rdplot_x) <= 0))
  ggplot() +
    geom_point(data = bins, aes(rdplot_mean_x, rdplot_mean_y), colour = "grey30", size = 1.2) +
    geom_line(data = poly, aes(rdplot_x, rdplot_y, group = side), colour = "#1b6ca8", linewidth = 0.8) +
    cutoff_vline(cut) +
    labs(title = title, x = xlab, y = ylab) +
    theme_rd()
}

# Raw scatter of outcome against the running variable.
rd_raw_gg <- function(y, x, cut, title, xlab, ylab) {
  ggplot(data.frame(x = x, y = y)[!is.na(x) & !is.na(y), ], aes(x, y)) +
    geom_point(size = 0.6, alpha = 0.25) +
    cutoff_vline(cut) +
    labs(title = title, x = xlab, y = ylab) +
    theme_rd()
}

# Pull the scalars the Stata code reads from e() out of an rdrobust fit:
#   tau_cl -> coef[1], se_tau_rb -> se[3], pv_rb -> pv[3], h_l -> bws[1, 1]
rd_row <- function(fit, spec) {
  data.frame(spec = spec,
             tau   = unname(fit$coef[1]),
             se_rb = unname(fit$se[3]),
             pv_rb = unname(fit$pv[3]),
             h     = unname(fit$bws[1, 1]),
             n     = sum(fit$N_h))
}
