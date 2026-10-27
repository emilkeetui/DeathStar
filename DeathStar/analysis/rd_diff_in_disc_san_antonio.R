# ============================================================
# Script: rd_diff_in_disc_san_antonio.R
# Purpose: Difference-in-discontinuities at heat index 95 for the San Antonio
#          CZ, before vs. after 2023-08-31 (the period after is the HB 2127 period). R port of the
#          co-authors' rd_diff_in_disc.do.
# Inputs:  intermediate_dir/tx_cz_daily_panel_hi.parquet
#            (build/add_heat_index_cz.R)
# Outputs: output/figures/rddid_plot_{o}_{pre,post}.png
#          output/tables/rd_diff_in_disc_table_{o}.tex
#          output/tables/diff_in_disc_only_{o}.tex
#          output/tables/rd_diff_in_disc_summary_{o}.{tex,xlsx}
#          intermediate_dir/logs/rd_diff_in_disc_san_antonio.log
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Differences from the Stata original: file names include the outcome (the
# original wrote rd_plot__pre.png etc. because `outcome` was a variable, not a
# local); the rdplot y-axis says what the outcome is; every outcome in
# rd_config.R is run, not only visits_inst_fac.

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/rd_config.R")

library(rdrobust)
library(rddensity)
library(fixest)
library(openxlsx)

stop_log <- start_log("rd_diff_in_disc_san_antonio")

d <- load_sa_panel()
cat("Rows (San Antonio CZ):", nrow(d), "\n")

d$running <- d$hi_tmax - hi_cutoff
d$post    <- as.numeric(d$date >= ordinance_date)

# ── Helpers ──────────────────────────────────────────────────────────────────
# Regression data for the pooled diff-in-disc model. `run` is the running
# variable (centered at the cutoff being tested), `post` the period indicator,
# `bw` the bandwidth. Rows with a missing running variable are dropped, as in
# Stata (where a missing value never satisfies abs(running) <= bw).
did_data <- function(b, run, post, bw, quad = FALSE, row_keep = rep(TRUE, nrow(b))) {
  treat <- as.numeric(run >= 0)
  k <- row_keep & !is.na(run) & abs(run) <= bw
  x <- b[k, c("y", "month", "dow", "date")]
  r <- run[k]; t <- treat[k]; p <- post[k]
  x$treat <- t; x$post <- p; x$running <- r
  x$running_treat <- r * t
  x$running_post <- r * p
  x$treat_post <- t * p
  x$running_treat_post <- r * t * p
  if (quad) {
    x$running2 <- r^2
    x$running2_treat <- x$running2 * t
    x$running2_post <- x$running2 * p
    x$running2_treat_post <- x$running2 * t * p
  }
  x
}

did_fml <- function(quad = FALSE, fe = FALSE) {
  rhs <- c("treat", "post", "running", "running_treat", "running_post",
           "treat_post", "running_treat_post")
  if (quad) rhs <- c(rhs, "running2", "running2_treat", "running2_post", "running2_treat_post")
  if (fe) rhs <- c(rhs, "factor(month)", "factor(dow)")
  as.formula(paste("y ~", paste(rhs, collapse = " + ")))
}

# OLS with heteroskedasticity-robust (HC1) SEs = Stata `reg ..., robust`.
did_fit <- function(x, quad = FALSE, fe = FALSE) {
  feols(did_fml(quad, fe), data = x, vcov = "hetero")
}

show <- function(label, fit) {
  cat("\n", label, "\n", sep = "")
  print(summary(fit))
}

coef_labels_full <- c(treat = "Discontinuity, before 2023-08-31 (baseline)",
                      post = "Level diff., after vs before 2023-08-31",
                      treat_post = "Change in discontinuity, after vs before 2023-08-31")
model_titles <- c("Main (bw=15)", "bw=5", "bw=10", "bw=20", "Quadratic (bw=15)",
                  "+ Month/DOW FE", "Alt pre-period")
table_notes <- c("Robust standard errors in parentheses. * p<0.10, ** p<0.05, *** p<0.01.",
                 "Running variable: heat index minus 95. post: before vs after Aug 31, 2023.",
                 "HB 2127 pre-empted the San Antonio ordinance on Sept 1, 2023, so the after period is a post-repeal period. The estimate compares periods; it is not an ordinance effect.")

write_etable <- function(models, keep, dict, path) {
  tex <- etable(models, tex = TRUE, keep = keep, dict = dict,
                digits = "r3", headers = model_titles,
                signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
                fitstat = ~ n, style.tex = style.tex("base"),
                title = "Difference-in-Discontinuities: Main Results",
                notes = table_notes, depvar = FALSE)
  # etable adds its own SE/signif legend lines; the notes above replace them.
  tex <- tex[!grepl("Heteroskedasticity-robust|Signif[.] Codes|Standard-Errors", tex)]
  # No thousands separator in the observation counts (as in the esttab tables).
  obs <- grepl("Observations", tex)
  tex[obs] <- gsub("(?<=[0-9]),(?=[0-9]{3})", "", tex[obs], perl = TRUE)
  writeLines(tex, path)
}

bw <- did_main_bw

for (o in outcomes) {
  cat("\n", strrep("=", 70), "\nOutcome: ", o, "\n", strrep("=", 70), "\n", sep = "")
  b <- data.frame(y = d[[o]], month = d$month, dow = d$dow, date = d$date)
  run <- d$running
  post <- d$post
  pre_idx  <- post == 0
  post_idx <- post == 1

  # ── 1. Graphical diagnostics ───────────────────────────────────────────────
  save_fig(rd_plot_gg(b$y[pre_idx], run[pre_idx], 0, p = 1,
                      title = "RD Plot — Before 2023-08-31",
                      xlab = "Heat index - 95", ylab = outcome_labels[[o]]),
           paste0("rddid_plot_", o, "_pre.png"))
  save_fig(rd_plot_gg(b$y[post_idx], run[post_idx], 0, p = 1,
                      title = paste("RD Plot —", period_label),
                      xlab = "Heat index - 95", ylab = outcome_labels[[o]]),
           paste0("rddid_plot_", o, "_post.png"))

  # Density checks by period (console only, as in the original)
  for (pp in c(0, 1)) {
    x <- run[post == pp & !is.na(run)]
    cat("\n===== rddensity, post =", pp, "=====\n")
    print(summary(rddensity(x, c = 0)))
  }

  # ── 2. Separate RD estimates by period ─────────────────────────────────────
  rd_fit <- function(pp) {
    ok <- post == pp & !is.na(b$y) & !is.na(run)
    rdrobust(b$y[ok], run[ok], c = 0, p = 1, kernel = "triangular", bwselect = "mserd")
  }
  cat("\n===== RDD estimate, post 0 =====\n"); rd0 <- rd_fit(0); print(summary(rd0))
  cat("\n===== RDD estimate, post 1 =====\n"); rd1 <- rd_fit(1); print(summary(rd1))
  tau0 <- unname(rd0$coef[1]); se0 <- unname(rd0$se[3])
  tau1 <- unname(rd1$coef[1]); se1 <- unname(rd1$se[3])
  cat("Naive diff-in-disc estimate:", tau1 - tau0, "\n")
  cat("(Use the pooled model for a valid joint significance test)\n")

  # ── 3. Pooled local linear diff-in-disc regression ─────────────────────────
  m_main <- did_fit(did_data(b, run, post, bw))
  show(paste0("Pooled diff-in-disc, bw = ", bw, " (treat_post is the estimate)"), m_main)

  m_controls <- did_fit(did_data(b, run, post, bw), fe = TRUE)
  show("Diff-in-disc WITH month + day-of-week FE", m_controls)

  # ── 4. Bandwidth and polynomial sensitivity ────────────────────────────────
  m_bw <- list()
  for (h in did_bandwidths) {
    m_bw[[as.character(h)]] <- did_fit(did_data(b, run, post, h))
    show(paste0("===== Bandwidth = ", h, " ====="), m_bw[[as.character(h)]])
  }
  m_quad <- did_fit(did_data(b, run, post, bw, quad = TRUE), quad = TRUE)
  show("Quadratic diff-in-disc (bw 15)", m_quad)

  # ── 5. Placebo / falsification tests ───────────────────────────────────────
  for (pc in c(80, 100)) {
    m <- did_fit(did_data(b, d$hi_tmax - pc, post, bw))
    show(paste0("===== PLACEBO cutoff at ", pc, " — should be insignificant ====="), m)
  }
  # Placebo post split inside the pre-period only
  fake_post <- as.numeric(d$date >= pre_window_start)
  m_fake <- did_fit(did_data(b, run, fake_post, bw, row_keep = pre_idx))
  show("===== PLACEBO split at Jan 1, 2021 (pre-period only) — should be insignificant =====", m_fake)

  # ── 6a. Regression tables ──────────────────────────────────────────────────
  m_alt <- did_fit(did_data(b, run, post, bw, row_keep = d$date > as.Date("2017-12-31")))
  models <- list(m_main, m_bw[["5"]], m_bw[["10"]], m_bw[["20"]], m_quad, m_controls, m_alt)

  cat("\nDifference-in-Discontinuities: Main Results\n")
  m_print <- models; names(m_print) <- model_titles
  print(etable(m_print, keep = c("treat", "post", "treat_post"), digits = "r3",
               signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
               fitstat = ~ n, depvar = FALSE))

  tbl <- function(stem) file.path(paths$output_dir, "tables", paste0(stem, "_", o))
  write_etable(models, keep = "%^(treat|post|treat_post)$", dict = coef_labels_full,
               path = paste0(tbl("rd_diff_in_disc_table"), ".tex"))
  write_etable(models, keep = "%^treat_post$", dict = c(treat_post = "Diff-in-Disc"),
               path = paste0(tbl("diff_in_disc_only"), ".tex"))

  # ── 6b. Post-specific RDD summary (rdrobust) ───────────────────────────────
  diff    <- tau1 - tau0
  se_diff <- sqrt(se0^2 + se1^2)   # valid only if the periods are independent
  ci_lo   <- diff - 1.96 * se_diff
  ci_hi   <- diff + 1.96 * se_diff

  cat("\n================ RDD Estimates by post (rdrobust) ================\n")
  cat(sprintf("Group 0 (baseline):   tau = %9.3f   se = %9.3f\n", tau0, se0))
  cat(sprintf("Group 1 (comparison): tau = %9.3f   se = %9.3f\n", tau1, se1))
  cat(sprintf("Diff-in-Disc (naive): %9.3f   se = %9.3f   95%% CI = [%9.3f, %9.3f]\n",
              diff, se_diff, ci_lo, ci_hi))
  cat("NOTE: this naive SE assumes independence across periods. Prefer the\n",
      "pooled regression treat_post coefficient and SE for a valid joint test.\n", sep = "")

  wb <- createWorkbook()
  addWorksheet(wb, "Sheet1")
  writeData(wb, "Sheet1", t(c("period", "RD Estimate (tau)", "SE", "95% CI Low", "95% CI High")),
            startRow = 1, colNames = FALSE)
  writeData(wb, "Sheet1", t(c("Before 2023-08-31 (baseline)", tau0, se0)), startRow = 2, colNames = FALSE)
  writeData(wb, "Sheet1", t(c("After 2023-08-31, HB 2127 period (comparison)", tau1, se1)), startRow = 3, colNames = FALSE)
  writeData(wb, "Sheet1", data.frame("Change in discontinuity (naive)", diff, se_diff, ci_lo, ci_hi),
            startRow = 4, colNames = FALSE)
  writeData(wb, "Sheet1", "See Section 3 pooled regression for the statistically preferred", startCol = 1, startRow = 6)
  writeData(wb, "Sheet1", "diff-in-disc estimate and standard error (treat_post coefficient).", startCol = 1, startRow = 7)
  saveWorkbook(wb, paste0(tbl("rd_diff_in_disc_summary"), ".xlsx"), overwrite = TRUE)

  f3 <- function(v) sprintf("%.3f", v)
  writeLines(c(
    "\\begin{tabular}{lccc}",
    "\\toprule",
    "Period & RD Estimate ($\\tau$) & SE & 95\\% CI \\\\",
    "\\midrule",
    paste0("Before 2023-08-31 (baseline) & ", f3(tau0), " & ", f3(se0), " & -- \\\\"),
    paste0("After 2023-08-31, HB 2127 period & ", f3(tau1), " & ", f3(se1), " & -- \\\\"),
    paste0("Change in discontinuity (naive) & ", f3(diff), " & ", f3(se_diff),
           " & [", f3(ci_lo), ", ", f3(ci_hi), "] \\\\"),
    "\\bottomrule",
    "\\multicolumn{4}{p{0.9\\textwidth}}{\\footnotesize Compares periods; HB 2127 pre-empted the ordinance on 2023-09-01, so this is not an ordinance effect.} \\\\",
    "\\end{tabular}"
  ), paste0(tbl("rd_diff_in_disc_summary"), ".tex"))
}

stop_log()
cat("Done: rd_diff_in_disc_san_antonio.R\n")
