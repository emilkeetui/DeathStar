# ============================================================
# Script: rd_san_antonio.R
# Purpose: Sharp RD at heat index 95 for the San Antonio CZ (480): plots,
#          density tests, main estimate and robustness checks, for each of the
#          four visit outcomes. R port of the co-authors' rd.do.
# Inputs:  intermediate_dir/tx_cz_daily_panel_hi.parquet
#            (build/add_heat_index_cz.R)
# Outputs: output/figures/rd_raw_{o}[_post].png, rd_plot_{o}[_post].png,
#            rddensity_test[_post].png
#          output/tables/rd_summary_{o}.{csv,tex}
#          intermediate_dir/logs/rd_san_antonio.log
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Differences from the co-authors' rd.do (see analysis/README.md):
#  - defect 3: the date filter is a daily Date comparison (the Stata one was in
#    milliseconds and selected nothing);
#  - defect 4: the half/double bandwidth checks and the "Main" row use the
#    POST-period fit (rd.do read them from the pre-window fit); the pre-window
#    fit is its own row;
#  - the placebo at cutoff 100 uses the side of the data above 95 (rd.do used
#    hi_tmax < 95 for both placebos, which leaves nothing around 100).

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/rd_config.R")

library(rdrobust)
library(rddensity)

stop_log <- start_log("rd_san_antonio")

d <- load_sa_panel()
d$x_centered <- d$hi_tmax - hi_cutoff
cat("Rows (San Antonio CZ):", nrow(d), "\n")
cat("rdrobust", as.character(packageVersion("rdrobust")),
    " rddensity", as.character(packageVersion("rddensity")), "\n")

samples <- list(post = d$date >= ordinance_date,
                full = rep(TRUE, nrow(d)))
suffix  <- c(post = "_post", full = "")

# RD fit that drops rows with a missing outcome or running variable
# (Stata drops them row by row; missing sorts above every number there).
fit_rd <- function(y, x, keep, cut = hi_cutoff, ...) {
  ok <- keep & !is.na(y) & !is.na(x)
  rdrobust(y[ok], x[ok], c = cut, kernel = "triangular", ...)
}

# ── Density tests (outcome-independent): once per sample ────────────────────
for (s in names(samples)) {
  x <- d$hi_tmax[samples[[s]] & !is.na(d$hi_tmax)]
  dens <- rddensity(x, c = hi_cutoff)
  cat("\n===== rddensity,", s, "sample =====\n")
  print(summary(dens))
  p <- rdplotdensity(dens, x)$Estplot +
    cutoff_vline(hi_cutoff) +
    labs(title = "Density of the heat index around the cutoff",
         x = "Heat index", y = "Density") +
    theme_rd() + theme(legend.position = "none")
  save_fig(p, paste0("rddensity_test", suffix[[s]], ".png"))
}

# ── Covariate balance (outcome-independent): precipitation, post sample ─────
cat("\n----- Balance check: ppt (post sample) -----\n")
bal <- fit_rd(d$ppt, d$hi_tmax, samples$post, p = 1, bwselect = "mserd")
print(summary(bal))

# ── Per-outcome plots and estimates ─────────────────────────────────────────
spec_labels <- c(
  main     = "Main (after 2023-08-31, HB 2127 period)",
  pre      = "Pre-window (2021-01-01 to 2023-08-30), p=1, MSE-opt h",
  quad     = "Quadratic (p=2)",
  half     = "Half bandwidth",
  double   = "Double bandwidth",
  donut    = "Donut hole (+/-0.5)",
  placebo90  = "Placebo cutoff = 90",
  placebo100 = "Placebo cutoff = 100"
)

write_summary_tex <- function(tab, path) {
  lines <- c("\\begin{tabular}{lrrrrr}", "\\toprule",
             "Specification & $\\tau$ & Robust SE & Robust p & $h$ & N \\\\", "\\midrule",
             sprintf("%s & %.3f & %.3f & %.3f & %.3f & %d \\\\",
                     tab$spec, tab$tau, tab$se_rb, tab$pv_rb, tab$h, tab$n),
             "\\bottomrule", "\\end{tabular}")
  writeLines(lines, path)
}

for (o in outcomes) {
  cat("\n", strrep("=", 60), "\nOutcome: ", o, "\n", strrep("=", 60), "\n", sep = "")
  y <- d[[o]]

  for (s in names(samples)) {
    keep <- samples[[s]]
    ys <- y[keep]; xs <- d$hi_tmax[keep]
    save_fig(rd_raw_gg(ys, xs, hi_cutoff,
                       paste0("Raw data: ", o, " vs. heat index",
                              if (s == "post") paste0(", ", period_label) else ", full sample"),
                       "Heat index", outcome_labels[[o]]),
             paste0("rd_raw_", o, suffix[[s]], ".png"))
    save_fig(rd_plot_gg(ys, xs, hi_cutoff, p = 4,
                        title = paste0("RD plot: ", o, " vs. heat index",
                                       if (s == "post") paste0(", ", period_label) else ", full sample"),
                        xlab = "Heat index", ylab = outcome_labels[[o]]),
             paste0("rd_plot_", o, suffix[[s]], ".png"))
  }

  post <- samples$post

  # Each fit keeps its own object; nothing reads "the last result".
  rd_main <- fit_rd(y, d$hi_tmax, post, p = 1, bwselect = "mserd")
  rd_pre  <- fit_rd(y, d$hi_tmax,
                    d$date >= pre_window_start & d$date < ordinance_date,
                    p = 1, bwselect = "mserd")
  h_main   <- unname(rd_main$bws[1, 1])
  tau_main <- unname(rd_main$coef[1])
  pv_main  <- unname(rd_main$pv[3])
  cat("\n--- Main (post):\n");       print(summary(rd_main))
  cat("\n--- Pre-window:\n");        print(summary(rd_pre))

  cat("\n--- rdbwselect (post), all selectors:\n")
  ok <- post & !is.na(y) & !is.na(d$hi_tmax)
  print(summary(rdbwselect(y[ok], d$hi_tmax[ok], c = hi_cutoff, p = 1,
                           kernel = "triangular", bwselect = "mserd", all = TRUE)))

  rd_quad   <- fit_rd(y, d$hi_tmax, post, p = 2, bwselect = "mserd")
  rd_half   <- fit_rd(y, d$hi_tmax, post, p = 1, h = h_main / 2)
  rd_double <- fit_rd(y, d$hi_tmax, post, p = 1, h = h_main * 2)
  rd_donut  <- fit_rd(y, d$hi_tmax, post & !is.na(d$x_centered) & abs(d$x_centered) > 0.5,
                      p = 1, bwselect = "mserd")
  # Placebo cutoffs use one side of the true cutoff each.
  rd_p90  <- fit_rd(y, d$hi_tmax, post & !is.na(d$hi_tmax) & d$hi_tmax < hi_cutoff,
                    cut = 90, p = 1, bwselect = "mserd")
  rd_p100 <- fit_rd(y, d$hi_tmax, post & !is.na(d$hi_tmax) & d$hi_tmax >= hi_cutoff,
                    cut = 100, p = 1, bwselect = "mserd")
  for (pc in list(c(90, "rd_p90"), c(100, "rd_p100"))) {
    f <- get(pc[2])
    cat(sprintf("Placebo cutoff = %s: tau = %6.3f  robust p-value = %6.3f\n",
                pc[1], f$coef[1], f$pv[3]))
  }

  tab <- rbind(
    rd_row(rd_main,   spec_labels[["main"]]),
    rd_row(rd_pre,    spec_labels[["pre"]]),
    rd_row(rd_quad,   spec_labels[["quad"]]),
    rd_row(rd_half,   spec_labels[["half"]]),
    rd_row(rd_double, spec_labels[["double"]]),
    rd_row(rd_donut,  spec_labels[["donut"]]),
    rd_row(rd_p90,    spec_labels[["placebo90"]]),
    rd_row(rd_p100,   spec_labels[["placebo100"]])
  )
  rownames(tab) <- NULL
  cat("\nSummary of RD estimates:", o, "at heat index =", hi_cutoff, "\n")
  print(tab, digits = 4)
  cat("Main-spec bandwidth (h):", sprintf("%.3f", h_main), "\n")

  tab_out <- cbind(outcome = o, tab)
  write.csv(tab_out, file.path(paths$output_dir, "tables", paste0("rd_summary_", o, ".csv")),
            row.names = FALSE)
  write_summary_tex(tab, file.path(paths$output_dir, "tables", paste0("rd_summary_", o, ".tex")))
}

stop_log()
cat("Done: rd_san_antonio.R\n")
