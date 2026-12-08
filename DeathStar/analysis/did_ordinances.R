# ============================================================
# Script: did_ordinances.R
# Purpose: Difference-in-differences and monthly / quarterly event studies of
#          the Dallas heat ordinance (2016-01-01) and its repeal by HB 2127
#          (2023-09-01; Dallas and Austin treated), ZCTA x day, institutional
#          bills only. Level and heat (temperature-bin) versions, with and
#          without suburbs in the controls, randomization inference over the
#          control CZs, and a San Antonio falsification group for the repeal.
# Inputs:  intermediate_dir/did_zcta_panel.parquet  (build/build_did_panel.R)
#          raw_dir/ordinances/Anti-deathstar_ordinances.xlsx
# Outputs: output/figures/did_es_{d}_{v}_{o}_{month,quarter}[_nosub].png
#          output/tables/did_es_{d}_{v}_{o}_{month,quarter}[_nosub]_coefs.csv
#          output/figures/did_es_{d}_heat_{o}_year[_nosub]_trim36.png   (run 2: annual heat ES)
#          output/tables/did_{dallas,repeal}_{level,heat}.tex
#          intermediate_dir/logs/did_ordinances.log
#          With did_trim_months set, every output name gets _trim<N> before the extension (plan section 12)
# Author: EK  Date: 2026-12-08
# ============================================================
#
# Plan: DeathStar/analysis/PLAN_did_ordinances.md
#   {d} = dallas | repeal | repeal_sa      {v} = level | heat
#
# PRE-SPECIFIED EXPECTED SIGNS (plan 7.2, written before any estimate was run)
#   Dallas adoption:        level negative; hot bins (95-100, 100+) negative
#   Repeal, Dallas/Austin:  level positive; hot bins positive
#   Repeal, San Antonio:    about zero (falsification check)
# The specification is not changed after seeing results.
#
# Model-run switches (set before sourcing):
#   did_mode          "run" (default) or "bench" (time fits on a ZCTA subsample,
#                     writes nothing)
#   did_ri            TRUE (default) / FALSE: randomization inference
#   did_designs_run   subset of c("dallas", "repeal", "repeal_sa")
#   did_samples_run   subset of c("main", "nosub")
#   did_outcomes_run  subset of did_outcomes
#   did_versions_run  subset of c("level", "heat")
#   did_models_run    subset of c("es_month", "es_quarter", "es_year", "did")
#                     (es_year is heat-only; es_month / es_quarter are level-only unless did_heat_es)
#   did_trim_months   NULL (default, run 1) or e.g. 36: keep days within that many months of
#                     the event date; nothing is pooled; names get _trim<N> (plan section 12)
#   did_heat_es       FALSE (default): heat version runs the DiD only. The heat
#                     event study is not identified when the reference month has
#                     no treated days in a bin (plan section 11.1)
#   did_sample_frac   fraction of control ZCTAs to keep (smoke tests only)
#   did_output_dir    write figures/tables here instead of output/
#   did_log_name      log file name (default "did_ordinances")
#   did_overwrite     TRUE: overwrite existing figures/tables

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/es_config.R")

suppressMessages({library(arrow); library(dplyr); library(fixest); library(ggplot2)})
setFixest_nthreads(0)
setFixest_notes(FALSE)

if (exists("did_output_dir")) paths$output_dir <- did_output_dir
if (!exists("did_mode"))         did_mode <- "run"
if (!exists("did_ri"))           did_ri <- TRUE
if (!exists("did_trim_months"))  did_trim_months <- NULL      # run 1 = no trim (plan section 12)
trim_sfx <- if (is.null(did_trim_months)) "" else paste0("_trim", did_trim_months)
if (!exists("did_log_name"))     did_log_name <- paste0("did_ordinances", trim_sfx)
if (!exists("did_heat_es"))      did_heat_es <- FALSE   # heat event studies deferred (plan section 11)
if (!exists("did_bench_frac"))   did_bench_frac <- 0.01
did_seed <- 20261208

# ── Constants ────────────────────────────────────────────────────────────────
did_outcomes <- c("visits_inst_home", "visits_inst_fac")   # institutional only
did_versions <- c("level", "heat")
did_models   <- c("es_month", "es_quarter", "es_year", "did")
did_windows  <- list(month = c(-36, 36), quarter = c(-12, 12), year = c(-3, 3))   # pooled ends (nothing is pooled when trimmed)
did_city_czs <- c(dallas_cz, austin_cz, sa_cz)
bin_labels_pretty <- c(tbin_low_80 = "Below 80 F", tbin_80_90 = "80-90 F",
                       tbin_90_95 = "90-95 F", tbin_95_100 = "95-100 F", tbin_100_high = "100 F and above")
hot_bins <- c("tbin_95_100", "tbin_100_high")

if (!exists("did_designs_run"))  did_designs_run  <- c("dallas", "repeal", "repeal_sa")
if (!exists("did_samples_run"))  did_samples_run  <- c("main", "nosub")
if (!exists("did_outcomes_run")) did_outcomes_run <- did_outcomes
if (!exists("did_versions_run")) did_versions_run <- did_versions
if (!exists("did_models_run"))   did_models_run   <- did_models
# es_year is the annual heat event study; es_month / es_quarter are the level event studies
# The annual heat ES is a run 2 (trimmed) model: untrimmed, years would pool at
# -3 / +3 and the captions (years -3 to 2) would be wrong, so run 1 skips it
run_es_year <- !is.null(did_trim_months) && "es_year" %in% did_models_run
model_ok <- function(v, m) {
  if (m == "did") return(TRUE)
  if (m == "es_year") return(v == "heat" && run_es_year)
  if (v == "level") return(TRUE)
  did_heat_es
}

fig_dir <- file.path(paths$output_dir, "figures")
tbl_dir <- file.path(paths$output_dir, "tables")

# ── Designs (dates from the ordinance sheet) ─────────────────────────────────
make_did_designs <- function(ord) {
  dallas_eff <- ord$effective[ord$city == "Dallas"]
  austin_eff <- ord$effective[ord$city == "Austin"]
  rep_start  <- max(dallas_eff, austin_eff)       # both ordinances in force
  stopifnot(length(dallas_eff) == 1, length(austin_eff) == 1, rep_start == as.Date("2016-01-01"))
  common_rep <- list(event_date = hb2127_date, start_date = rep_start, end_date = as.Date("2026-02-20"))
  list(
    dallas = list(name = "dallas", group = "grp_did_dallas", cz = "cz_id_dallas",
                  label = "Dallas ordinance", event_date = dallas_eff,
                  start_date = as.Date("2010-01-01"), end_date = hb2127_date - 1),
    repeal = c(list(name = "repeal", group = "grp_did_repeal", cz = "cz_id_repeal",
                    label = "HB 2127 repeal (Dallas and Austin)"), common_rep),
    repeal_sa = c(list(name = "repeal_sa", group = "grp_did_repeal_sa", cz = "cz_id_repeal",
                       label = "HB 2127 repeal, San Antonio (falsification)"), common_rep))
}

# Estimation window of a design: the design window, intersected with +-did_trim_months
# of the event date when trimming (start inclusive, end = event + N months - 1 day)
did_window <- function(des) {
  if (is.null(did_trim_months)) return(c(start = des$start_date, end = des$end_date))
  lo <- seq(des$event_date, by = paste0("-", did_trim_months, " months"), length.out = 2)[2]
  hi <- seq(des$event_date, by = paste0(did_trim_months, " months"), length.out = 2)[2] - 1
  c(start = max(des$start_date, lo), end = min(des$end_date, hi))
}

# ── Data ─────────────────────────────────────────────────────────────────────
load_did_panel <- function(frac = NULL) {
  f <- file.path(paths$intermediate_dir, "did_zcta_panel.parquet")
  if (!file.exists(f)) stop("Missing ", f, ". Run DeathStar/build/build_did_panel.R first.")
  p <- as.data.frame(read_parquet(f))
  stopifnot(inherits(p$date, "Date"), is.factor(p$tbin))
  if (!is.null(frac)) {          # smoke tests / benchmark: every treated ZCTA, a fraction of the rest
    set.seed(did_seed)
    gcols <- grep("^grp_did_", names(p), value = TRUE)
    is_treated <- Reduce(`|`, lapply(gcols, function(g) p[[g]] %in% 1L))
    tz <- unique(p$zcta5[is_treated])
    others <- setdiff(unique(p$zcta5), tz)
    p <- p[p$zcta5 %in% c(tz, sample(others, ceiling(frac * length(others)))), ]
  }
  p
}

# Estimation sample for one design and sample (main / nosub): daily rows in the
# design window, with treatment, event time (monthly and quarterly, pooled ends)
# and the date index. Outcome columns are kept; `y` is set per outcome later.
prep_did <- function(panel, des, sample) {
  g <- panel[[paste0(des$group, if (sample == "nosub") "_nosub" else "")]]
  w <- did_window(des)
  keep <- !is.na(g) & panel$date >= w[["start"]] & panel$date <= w[["end"]]
  d <- panel[keep, c("zcta5", "date", des$cz, did_outcomes, "tbin")]
  names(d)[names(d) == des$cz] <- "cz"
  d$treated <- as.numeric(g[keep])
  # Dates are few: compute event time and month index on the unique dates, then map
  ud <- sort(unique(d$date)); ix <- match(d$date, ud)
  lt <- as.POSIXlt(ud)
  d$ym  <- (as.integer(lt$year) * 12L + as.integer(lt$mon))[ix]
  d$event_time_m <- event_time(ud, des$event_date, "month",   did_windows$month)[ix]
  d$event_time_q <- event_time(ud, des$event_date, "quarter", did_windows$quarter)[ix]
  d$event_time_y <- event_time(ud, des$event_date, "year",    did_windows$year)[ix]
  d$post <- as.numeric(d$date >= des$event_date)
  d$tfe  <- as.integer(d$date)
  d$treat_post <- d$treated * d$post
  d
}

add_heat_cols <- function(d) {
  for (b in tbin_labels[2:5]) d[[paste0("treated_", b)]] <- d$treated * (d$tbin == b)
  d
}

# Month-grain cells (for randomization inference): bills summed by ZCTA x month
# (x bin); NA if any day in the cell is NA. Month index replaces the date.
collapse_cells <- function(d, heat) {
  keys <- c("zcta5", "cz", "ym", "event_time_m", "event_time_q", "event_time_y", "treated", "post", if (heat) "tbin")
  out <- d %>% group_by(across(all_of(keys))) %>%
    summarise(n_days = n(), y = if (anyNA(y)) NA_real_ else sum(y), .groups = "drop")
  out <- out[!is.na(out$y), ]
  out$tfe <- out$ym
  out$treat_post <- out$treated * out$post
  as.data.frame(out)
}

# ── Fits (all return fixest objects) ─────────────────────────────────────────
es_rhs_level <- "i(event_time, treated, ref = -1)"
es_rhs_heat  <- paste(es_rhs_level, "+",
                      paste0("i(event_time, treated_", tbin_labels[2:5], ", ref = -1)", collapse = " + "))
did_rhs_heat <- paste0("treat_post + i(tbin, treat_post, ref = \"", tbin_labels[1], "\")")

fit_did_model <- function(d, version, model) {
  rhs <- if (model == "did") {
    if (version == "level") "treat_post" else did_rhs_heat
  } else if (version == "level") es_rhs_level else es_rhs_heat
  fe <- if (version == "level") "zcta5 + tfe" else "zcta5^tbin + tfe^tbin"
  off <- if ("n_days" %in% names(d)) ~log(n_days) else NULL
  fepois(as.formula(paste0("y ~ ", rhs, " | ", fe)), d, cluster = ~cz, offset = off)
}

# Series of an event-study fit: one per bin (heat) or one overall (level)
es_series <- function(version) {
  if (version == "level") return(list(list(key = "all", var = "treated", bin = NULL, label = "All days")))
  lapply(seq_along(tbin_labels), function(k)
    list(key = tbin_labels[k], var = if (k == 1) "treated" else paste0("treated_", tbin_labels[k]),
         bin = tbin_labels[k], label = bin_labels_pretty[[tbin_labels[k]]]))
}

# Treated observations (days; for cells, the days they contain) by event time,
# restricted to the bin for a heat series
weights_by_k <- function(d, bin) {
  x <- d[d$treated == 1 & !is.na(d$y), ]
  if (!is.null(bin)) x <- x[x$tbin == bin, ]
  w <- if ("n_days" %in% names(x)) x$n_days else rep(1, nrow(x))
  tapply(w, x$event_time, sum)
}

# Weighted average of the post-period (event_time >= 0) coefficients; weights
# are treated ZCTA-days (in the bin for a heat series). Coefficients fixest
# dropped as unidentified get weight 0.
wpost_avg <- function(fit, var, w, se = TRUE) {
  b <- coef(fit)
  pat <- paste0("^event_time::(-?[0-9]+):", var, "$")
  nm <- names(b)[grepl(pat, names(b))]
  k <- as.integer(sub(pat, "\\1", nm))
  post <- nm[k >= 0]; kk <- k[k >= 0]
  wk <- unname(w[as.character(kk)]); wk[is.na(wk)] <- 0
  if (length(post) == 0 || sum(wk) == 0) return(c(est = NA_real_, se = NA_real_))
  wk <- wk / sum(wk)
  est <- sum(wk * b[post])
  if (!se) return(c(est = unname(est), se = NA_real_))
  V <- vcov(fit)[post, post, drop = FALSE]
  c(est = unname(est), se = sqrt(max(drop(t(wk) %*% V %*% wk), 0)))
}

# Statistics of one fit. Names: did_<key>, post_<key>, pre_<key> (key = "all" or a bin)
# Returns stat, se, coefs (event-study coefficient table by series) and, for
# event studies, the ZCTA-clustered pre-trend Wald p by series.
extract_stats <- function(fit, d, version, model, unit, se = TRUE) {
  if (model == "did") {
    b <- coef(fit)
    if (version == "level") {
      stat <- c(did_all = unname(b["treat_post"]))
      s <- if (se) sqrt(diag(vcov(fit)))["treat_post"] else NA_real_
      return(list(stat = stat, se = c(did_all = unname(s)), coefs = NULL, pre_p = NULL))
    }
    nm <- c("treat_post", paste0("tbin::", tbin_labels[2:5], ":treat_post"))
    bb <- b[nm]; names(bb) <- paste0("did_", tbin_labels)
    sv <- if (se) sqrt(diag(vcov(fit)))[nm] else rep(NA_real_, 5)
    names(sv) <- paste0("did_", tbin_labels)
    return(list(stat = bb, se = sv, coefs = NULL, pre_p = NULL))
  }
  win <- did_windows[[sub("es_", "", model)]]
  min_k <- if (is.null(did_trim_months)) win[1] else -Inf   # trimmed: no pooled period to exclude
  stat <- c(); sev <- c(); coefs <- list(); pre_p <- c()
  for (s in es_series(version)) {
    pa <- wpost_avg(fit, s$var, weights_by_k(d, s$bin), se = se)
    stat[paste0("post_", s$key)] <- pa[["est"]]; sev[paste0("post_", s$key)] <- pa[["se"]]
    stat[paste0("pre_", s$key)] <- es_pretrend_stat(fit, s$var, min_k = min_k)
    sev[paste0("pre_", s$key)] <- NA_real_
    co <- es_coefs(fit, s$var); co$series <- s$key; co$series_label <- s$label
    coefs[[s$key]] <- co
    pre_p[s$key] <- if (se) es_pretrend_p(fit, s$var, min_k = min_k) else NA_real_
  }
  list(stat = stat, se = sev, coefs = do.call(rbind, coefs), pre_p = pre_p)
}

# ── Randomization inference ──────────────────────────────────────────────────
# Re-assign the treatment to each control CZ in turn (the real treated and the
# excluded ZCTAs are not in the data; suburbs stay as controls), re-estimate at
# the month grain, and compare. The actual estimate is refitted at the same grain.
# `cells` carries event_time_m / event_time_q; model is es_month / es_quarter / did.
run_ri <- function(cells, version, model) {
  unit <- switch(model, es_quarter = "q", es_year = "y", "m")
  cells$event_time <- cells[[paste0("event_time_", unit)]]
  if (version == "heat") cells <- add_heat_cols(cells)
  actual <- extract_stats(fit_did_model(cells, version, model), cells, version, model, model, se = FALSE)
  ctrl <- cells[cells$treated == 0, ]
  pool <- sort(setdiff(unique(ctrl$cz), did_city_czs))
  res <- lapply(pool, function(z) {
    dd <- ctrl
    dd$treated <- as.numeric(dd$cz == z); dd$treat_post <- dd$treated * dd$post
    if (version == "heat") dd <- add_heat_cols(dd)
    f <- tryCatch(fit_did_model(dd, version, model), error = function(e) NULL)
    if (is.null(f)) return(NULL)
    r <- extract_stats(f, dd, version, model, model, se = FALSE)
    r$cz <- z; r
  })
  res <- Filter(Negate(is.null), res)
  nm <- names(actual$stat)
  plc <- do.call(rbind, lapply(res, function(r) r$stat[nm]))
  p <- vapply(nm, function(n) {
    x <- plc[, n]; a <- actual$stat[[n]]
    if (is.na(a)) return(NA_real_)
    x <- x[!is.na(x)]
    if (startsWith(n, "pre_")) (1 + sum(x >= a)) / (1 + length(x)) else (1 + sum(abs(x) >= abs(a))) / (1 + length(x))
  }, numeric(1))
  band <- NULL
  if (!is.null(actual$coefs)) {
    allc <- do.call(rbind, lapply(res, function(r) cbind(cz = r$cz, r$coefs[, c("event_time", "est", "series")])))
    band <- allc %>% group_by(series, event_time) %>%
      summarise(band_lo = quantile(est, 0.05, na.rm = TRUE), band_hi = quantile(est, 0.95, na.rm = TRUE), .groups = "drop")
  }
  list(p = p, actual = actual$stat, n_placebo = length(res), band = band)
}

# ── Formatting and output helpers ────────────────────────────────────────────
fmt_p <- function(p) ifelse(is.na(p), "NA", sprintf("%.3f", p))
fmt_est <- function(est, se) if (is.na(est)) "--" else if (is.na(se)) sprintf("%.3f", est) else sprintf("%.3f (%.3f)", est, se)
fmt_pct <- function(b) if (is.na(b)) "--" else sprintf("%.1f\\%%", 100 * (exp(b) - 1))
get1 <- function(x, nm) if (is.null(x) || !(nm %in% names(x))) NA_real_ else unname(x[[nm]])

did_plot <- function(co, des, unit_full, o, title, subtitle, facet = FALSE) {
  win <- did_windows[[unit_full]]
  lo_end <- win[1]; hi_end <- win[2]
  step <- switch(unit_full, month = 12, quarter = 4, year = 1)
  pooled <- is.null(did_trim_months)
  brk <- seq(lo_end, hi_end, by = step)
  p <- ggplot(co, aes(event_time, est))
  if (any(!is.na(co$band_lo))) {
    p <- p + geom_ribbon(aes(ymin = band_lo, ymax = band_hi), fill = "grey80", alpha = 0.8)
  }
  lab <- function(x) if (!pooled) as.character(x) else
    ifelse(x == lo_end, paste0("≤", x), ifelse(x == hi_end, paste0("≥", x), as.character(x)))
  p <- p + geom_hline(yintercept = 0, colour = "grey40") + cutoff_vline(es_ref + 0.5) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, colour = "#1b6ca8") +
    geom_point(colour = "#1b6ca8", size = if (facet) 1.1 else 1.5) +
    scale_x_continuous(breaks = brk, labels = lab) +
    labs(title = title, subtitle = subtitle,
         x = paste0(event_xlab(list(unit = unit_full, label = des$label, event_date = des$event_date)),
                    if (pooled) "; ends pooled" else ""),
         y = paste(outcome_labels[[o]], "(Poisson coef., ≈ % change)")) +
    theme_rd() + theme(plot.subtitle = element_text(size = 8))
  if (facet) p <- p + facet_wrap(~strip, ncol = 2, scales = "free_y") + theme(strip.text = element_text(size = 8))
  p
}

# A table: rows = list(label, cells), columns have labels; optional group header
write_did_tex <- function(path, col_labels, rows, caption, groups = NULL) {
  nc <- length(col_labels) + 1
  lines <- c(paste0("\\begin{tabular}{l", strrep("c", length(col_labels)), "}"), "\\toprule")
  if (!is.null(groups)) {
    lines <- c(lines, paste0(" & ", paste0("\\multicolumn{", groups$n, "}{c}{", groups$label, "}", collapse = " & "), " \\\\"))
  }
  lines <- c(lines, paste0(paste(c("", col_labels), collapse = " & "), " \\\\"), "\\midrule")
  for (r in rows) {
    if (is.null(r$cells)) { lines <- c(lines, paste0("\\multicolumn{", nc, "}{l}{\\emph{", r$label, "}} \\\\")); next }
    lines <- c(lines, paste0(paste(c(r$label, r$cells), collapse = " & "), " \\\\"))
  }
  lines <- c(lines, "\\bottomrule",
             paste0("\\multicolumn{", nc, "}{p{0.95\\textwidth}}{\\footnotesize ", caption, "} \\\\"),
             "\\end{tabular}")
  writeLines(lines, path)
}

safe_write <- function(path, writer) {
  if (file.exists(path) && !exists("did_overwrite")) cat("Exists, not overwriting:", basename(path), "\n") else writer(path)
}

# ══════════════════════════════ BENCHMARK ═════════════════════════════════════
if (did_mode == "bench") {
  ord <- load_ordinance_dates(); designs <- make_did_designs(ord)
  full <- as.data.frame(read_parquet(file.path(paths$intermediate_dir, "did_zcta_panel.parquet"),
                                     col_select = c("date", "grp_did_dallas", "grp_did_repeal")))
  wd <- did_window(designs$dallas); wr <- did_window(designs$repeal)
  full_rows <- c(dallas = sum(!is.na(full$grp_did_dallas) & full$date >= wd[["start"]] & full$date <= wd[["end"]]),
                 repeal = sum(!is.na(full$grp_did_repeal) & full$date >= wr[["start"]] & full$date <= wr[["end"]]))
  rm(full)
  panel <- load_did_panel(did_bench_frac)
  cat("Benchmark panel:", nrow(panel), "rows,", n_distinct(panel$zcta5), "ZCTAs\n")
  tm <- function(expr) { t0 <- Sys.time(); force(expr); as.numeric(difftime(Sys.time(), t0, units = "secs")) }
  out <- list(); o <- "visits_inst_home"
  for (e in c("dallas", "repeal")) {
    des <- designs[[e]]
    d <- prep_did(panel, des, "main"); d$y <- d[[o]]; d <- d[!is.na(d$y), ]
    d <- add_heat_cols(d)
    scale <- full_rows[[e]] / nrow(d)
    cat("\n", e, ": daily sample", nrow(d), "rows (full:", full_rows[[e]], "; scale", round(scale, 1), ")\n")
    cells <- list(level = NULL, heat = NULL)
    for (v in did_versions) {
      out[[paste(e, v, "collapse")]] <- c(sec = tm(cells[[v]] <- collapse_cells(d, v == "heat")), scale = scale)
      if (v == "heat") cells[[v]] <- add_heat_cols(cells[[v]])
      cat("  cell rows,", v, ":", nrow(cells[[v]]), "\n")
      for (m in if (v == "level") c("es_month", "did") else c("es_year", "did")) {
        et <- switch(m, es_year = "event_time_y", "event_time_m")
        d$event_time <- d[[et]]; cells[[v]]$event_time <- cells[[v]][[et]]
        out[[paste(e, v, m, "daily")]] <- c(sec = tm(ft <- fit_did_model(d, v, m)), scale = scale)
        out[[paste(e, v, m, "cell")]]  <- c(sec = tm(fc <- fit_did_model(cells[[v]], v, m)), scale = scale)
        if (m == "es_year") {
          cat("  annual heat ES, daily fit; theta and pi estimates (|est| > 2 or NA flagged):\n")
          cf <- coef(ft); cf <- cf[grepl("^event_time::", names(cf))]
          print(round(cf, 3)); cat("  flagged:", paste(names(cf)[is.na(cf) | abs(cf) > 2], collapse = ", "), "\n")
        }
      }
    }
  }
  b <- do.call(rbind, out); b <- data.frame(fit = rownames(b), b, row.names = NULL)
  b$full_sec <- round(b$sec * b$scale, 1); b$sec <- round(b$sec, 1)
  print(b, row.names = FALSE)
  # Extrapolation: per design x sample x outcome (4 per design; the SA group
  # reuses the repeal timings), the daily fits + RI refits for both ES units
  # (quarter assumed = month) and the DiD, over the 46 placebo CZs.
  per <- function(e) {
    g <- function(v, m, k) b$full_sec[b$fit == paste(e, v, m, k)]
    sum(vapply(did_versions, function(v) {
      es <- if (v == "level") "es_month" else "es_year"
      k <- if (v == "level") 2 else 1          # level: month + quarter (quarter assumed = month)
      k * g(v, es, "daily") + g(v, "did", "daily") + 46 * (k * g(v, es, "cell") + g(v, "did", "cell"))
    }, numeric(1)))
  }
  total <- 4 * per("dallas") + 8 * per("repeal")
  cat(sprintf("\nExtrapolated full run (60 daily fits + 60 x 46 refits): %.0f min (%.1f h)\n", total / 60, total / 3600))
  cat("Peak R memory (Mb, gc):", round(sum(gc()[, 6])), "\n")
  quit(save = "no")
}

# ══════════════════════════════════ RUN ═══════════════════════════════════════
stop_log <- start_log(did_log_name)
cat("fixest", as.character(packageVersion("fixest")), "| arrow", as.character(packageVersion("arrow")),
    "| dplyr", as.character(packageVersion("dplyr")), "| R", R.version.string, "\n")
cat("RI:", did_ri, "| designs:", did_designs_run, "| samples:", did_samples_run,
    "| outcomes:", did_outcomes_run, "| versions:", did_versions_run, "| models:", did_models_run, "\n")
ord <- load_ordinance_dates()
cat("Ordinance dates from the sheet:\n"); print(ord, row.names = FALSE)
designs <- make_did_designs(ord)
stopifnot(all(vapply(designs, function(x) as.POSIXlt(x$event_date)$mday == 1, logical(1))))  # month cells

panel <- load_did_panel(if (exists("did_sample_frac")) did_sample_frac else NULL)
cat("\nPanel:", nrow(panel), "rows,", n_distinct(panel$zcta5), "ZCTAs\n")
dir.create(fig_dir, FALSE, TRUE); dir.create(tbl_dir, FALSE, TRUE)
res <- list()          # res[[paste(des, sample, o, version, model)]]
t_start <- Sys.time()

for (e in did_designs_run) {
  des <- designs[[e]]
  for (smp in did_samples_run) {
    cat("\n", strrep("=", 70), "\nDESIGN: ", e, " | sample: ", smp, " | event ", format(des$event_date),
        " | window ", format(did_window(des)[["start"]]), " to ", format(did_window(des)[["end"]]), "\n", strrep("=", 70), "\n", sep = "")
    d_all <- prep_did(panel, des, smp)
    nu <- c(treated = n_distinct(d_all$zcta5[d_all$treated == 1]), control = n_distinct(d_all$zcta5[d_all$treated == 0]))
    nz <- c(treated = n_distinct(d_all$cz[d_all$treated == 1]), control = n_distinct(d_all$cz[d_all$treated == 0]))
    cat("Daily rows:", nrow(d_all), "| treated / control ZCTAs with data in the window:", nu[["treated"]], "/", nu[["control"]],
        "| CZs:", nz[["treated"]], "/", nz[["control"]], "\n")
    cat("Treated ZCTA-days by temperature bin and period (pre / post):\n")
    print(table(bin = d_all$tbin[d_all$treated == 1], post = d_all$post[d_all$treated == 1]))
    cat("Treated ZCTA-days in the reference month (event time -1), by bin:\n")
    print(table(d_all$tbin[d_all$treated == 1 & d_all$event_time_m == -1]))
    cat("Treated ZCTA-days in the reference quarter (-1), by bin:\n")
    print(table(d_all$tbin[d_all$treated == 1 & d_all$event_time_q == -1]))
    cat("Treated ZCTA-days in the reference year (-1), by bin:\n")
    print(table(d_all$tbin[d_all$treated == 1 & d_all$event_time_y == -1]))

    for (o in did_outcomes_run) {
      d <- d_all; d$y <- d[[o]]; d <- d[!is.na(d$y), ]
      cat("\n", strrep("-", 60), "\nOutcome: ", o, " | ", nrow(d), " non-missing ZCTA-days\n", sep = "")
      for (v in did_versions_run) {
        dv <- if (v == "heat") add_heat_cols(d) else d
        cells <- NULL
        if (did_ri && length(did_models_run) > 0) {
          t0 <- Sys.time(); cells <- collapse_cells(dv, v == "heat"); cat("Cells:", nrow(cells), "(", round(difftime(Sys.time(), t0, units = "secs")), "s )\n")
        }
        for (m in did_models_run) {
          # Heat event studies are deferred (plan section 11): the reference period has no
          # treated days in some temperature bins, so those coefficients are not identified
          if (!model_ok(v, m)) next
          key <- paste(e, smp, o, v, m)
          t0 <- Sys.time()
          dv$event_time <- dv[[switch(m, es_quarter = "event_time_q", es_year = "event_time_y", "event_time_m")]]
          fit <- fit_did_model(dv, v, m)
          unit_full <- switch(m, es_quarter = "quarter", es_year = "year", "month")
          st <- extract_stats(fit, dv, v, m, m)
          ri <- if (did_ri) run_ri(cells, v, m) else NULL
          res[[key]] <- list(des = e, smp = smp, o = o, v = v, m = m, stat = st$stat, se = st$se, pre_p = st$pre_p,
                             ri_p = if (is.null(ri)) NULL else ri$p, ri_actual = if (is.null(ri)) NULL else ri$actual,
                             n = nobs(fit), nu = nu, nz = nz, coefs = st$coefs)
          cat(sprintf("%-9s %-9s %-4s done in %.1f min (daily fit + %s)\n", v, m, if (did_ri) "RI" else "",
                      as.numeric(difftime(Sys.time(), t0, units = "mins")), if (did_ri) paste(ri$n_placebo, "placebo refits") else "no RI"))
          ps <- names(st$stat)
          for (n in ps) cat(sprintf("   %-26s %9.4f  (se %s)  RI p %s\n", n, st$stat[[n]],
                                    ifelse(is.na(st$se[[n]]), "NA", sprintf("%.4f", st$se[[n]])), fmt_p(get1(ri$p, n))))
          if (m != "did") {
            cat("   pre-trend Wald p (ZCTA-clustered):", paste(names(st$pre_p), fmt_p(st$pre_p), collapse = "; "), "\n")
            # Empty reference month: the bin's coefficients are then normalised to an arbitrary dropped period
            if (v == "heat") {
              ref_n <- table(factor(dv$tbin[dv$treated == 1 & dv$event_time == es_ref & !is.na(dv$y)], levels = tbin_labels))
              if (any(ref_n == 0)) cat("   WARNING: no treated observations in reference period", es_ref, "for bin(s):",
                                       paste(names(ref_n)[ref_n == 0], collapse = ", "), "\n")
            }
            # Figures and coefficient CSV
            co <- st$coefs
            band <- if (is.null(ri)) NULL else ri$band
            co <- if (is.null(band)) transform(co, band_lo = NA_real_, band_hi = NA_real_) else
              merge(co, band, by = c("series", "event_time"), all.x = TRUE)
            co <- co[order(match(co$series, vapply(es_series(v), `[[`, "", "key")), co$event_time), ]
            sfx <- paste0("did_es_", e, "_", v, "_", o, "_", unit_full, if (smp == "nosub") "_nosub" else "", trim_sfx)
            if (v == "heat") {   # annual heat ES: theta (below 80) and pi (extra effect vs below 80)
              co$series_label <- ifelse(co$series == "tbin_low_80", "Below 80 F",
                                        paste0(bin_labels_pretty[co$series], " minus below 80 F"))
            }
            if (v == "heat" && e != "dallas") yr_note <- "\nYear 2 is Sep 2025-Feb 2026 (no summer)." else yr_note <- ""
            safe_write(file.path(tbl_dir, paste0(sfx, "_coefs.csv")), function(p) write.csv(co, p, row.names = FALSE))
            keys <- vapply(es_series(v), `[[`, "", "key")
            co$strip <- vapply(seq_len(nrow(co)), function(i) {
              k <- co$series[i]
              sprintf("%s:\npost avg %.3f, RI p %s, pre-trend p %s", co$series_label[i], get1(st$stat, paste0("post_", k)),
                      fmt_p(get1(ri$p, paste0("post_", k))), fmt_p(get1(st$pre_p, k)))
            }, "")
            co$strip <- factor(co$strip, levels = unique(co$strip))      # panels in bin order
            sub <- sprintf("%s sample | %d treated / %d control ZCTAs\nGrey band = placebo 5th-95th percentile (randomization inference)%s",
                           smp, nu[["treated"]], nu[["control"]], yr_note)
            ttl <- paste0(des$label, ":", if (v == "level") " effect on " else "\neffect by temperature bin on ", o)
            if (v == "level") {
              sub <- sprintf("%s sample | %d treated / %d control ZCTAs\npost avg %.3f (se %.3f), RI p %s | pre-trend p %s (Wald), %s (RI)",
                             smp, nu[["treated"]], nu[["control"]], st$stat[["post_all"]], st$se[["post_all"]],
                             fmt_p(get1(ri$p, "post_all")), fmt_p(st$pre_p[["all"]]), fmt_p(get1(ri$p, "pre_all")))
            }
            pl <- did_plot(co, des, unit_full, o, ttl, sub, facet = (v == "heat"))
            safe_write(file.path(fig_dir, paste0(sfx, ".png")), function(p) save_fig(pl, basename(p)))
          }
        }
        rm(cells, dv); gc()
      }
    }
    rm(d_all); gc()
  }
}
cat("\nAll fits done in", round(difftime(Sys.time(), t_start, units = "mins"), 1), "min\n")

# ── Tables ───────────────────────────────────────────────────────────────────
get_res <- function(e, smp, o, v, m) res[[paste(e, smp, o, v, m)]]
short_o <- c(visits_inst_home = "Home ZIP", visits_inst_fac = "Facility ZIP")
short_s <- c(main = "all controls", nosub = "no suburbs")
families <- list(dallas = c("dallas"), repeal = c("repeal", "repeal_sa"))
group_label <- c(dallas = "Dallas ordinance", repeal = "Dallas and Austin (repeal)", repeal_sa = "San Antonio (falsification)")

for (fam in names(families)) for (v in did_versions_run) {
  des_f <- intersect(families[[fam]], did_designs_run)
  cols <- expand.grid(smp = did_samples_run, o = did_outcomes_run, e = des_f, stringsAsFactors = FALSE)
  cols <- cols[order(match(cols$e, des_f), match(cols$o, did_outcomes_run), match(cols$smp, did_samples_run)), ]
  if (nrow(cols) == 0) next
  col_labels <- paste0(short_o[cols$o], ", ", short_s[cols$smp])
  groups <- if (length(des_f) > 1) data.frame(label = group_label[des_f], n = as.integer(table(factor(cols$e, des_f)))) else NULL
  cell_for <- function(fun) vapply(seq_len(nrow(cols)), function(i) fun(cols$e[i], cols$smp[i], cols$o[i]), "")
  rows <- list()
  blocks <- if (v == "level") list(list(key = "all", name = "All days")) else
    lapply(c("tbin_low_80", hot_bins), function(k) list(key = k, name = bin_labels_pretty[[k]]))
  for (bk in blocks) {
    if (v == "heat") rows[[length(rows) + 1]] <- list(label = bk$name)   # section header row
    mk <- function(m, stat, what) cell_for(function(e, s, o) {
      r <- get_res(e, s, o, v, m); if (is.null(r)) return("")
      switch(what,
             est = fmt_est(get1(r$stat, stat), get1(r$se, stat)),
             pct = fmt_pct(get1(r$stat, stat)),
             ri  = fmt_p(get1(r$ri_p, stat)),
             wald = fmt_p(get1(r$pre_p, sub("^pre_", "", stat))))
    })
    rows[[length(rows) + 1]] <- list(label = "DiD coefficient (treated x post)", cells = mk("did", paste0("did_", bk$key), "est"))
    rows[[length(rows) + 1]] <- list(label = "  percent change", cells = mk("did", paste0("did_", bk$key), "pct"))
    rows[[length(rows) + 1]] <- list(label = "  randomization-inference p", cells = mk("did", paste0("did_", bk$key), "ri"))
    if (v == "heat" && run_es_year) {   # annual heat event study (plan section 12.3)
      rows[[length(rows) + 1]] <- list(label = "Event study, annual: post average", cells = mk("es_year", paste0("post_", bk$key), "est"))
      rows[[length(rows) + 1]] <- list(label = "  randomization-inference p", cells = mk("es_year", paste0("post_", bk$key), "ri"))
      rows[[length(rows) + 1]] <- list(label = "  pre-trend Wald p (ZCTA-clustered)", cells = mk("es_year", paste0("pre_", bk$key), "wald"))
      rows[[length(rows) + 1]] <- list(label = "  pre-trend randomization-inference p", cells = mk("es_year", paste0("pre_", bk$key), "ri"))
    }
    if (v == "level" || did_heat_es) {     # heat monthly/quarterly event studies are deferred (plan section 11)
      rows[[length(rows) + 1]] <- list(label = "Event study, monthly: post average", cells = mk("es_month", paste0("post_", bk$key), "est"))
      rows[[length(rows) + 1]] <- list(label = "  randomization-inference p", cells = mk("es_month", paste0("post_", bk$key), "ri"))
      rows[[length(rows) + 1]] <- list(label = "  pre-trend Wald p (ZCTA-clustered)", cells = mk("es_month", paste0("pre_", bk$key), "wald"))
      rows[[length(rows) + 1]] <- list(label = "  pre-trend randomization-inference p", cells = mk("es_month", paste0("pre_", bk$key), "ri"))
      rows[[length(rows) + 1]] <- list(label = "Event study, quarterly: post average", cells = mk("es_quarter", paste0("post_", bk$key), "est"))
      rows[[length(rows) + 1]] <- list(label = "  randomization-inference p", cells = mk("es_quarter", paste0("post_", bk$key), "ri"))
    }
  }
  # Sample sizes come from the DiD result: it exists for both versions, with the same sample
  nfun <- function(fun) cell_for(function(e, s, o) { r <- get_res(e, s, o, v, "did"); if (is.null(r)) "" else fun(r) })
  rows[[length(rows) + 1]] <- list(label = "Observations (ZCTA-days)", cells = nfun(function(r) format(r$n, big.mark = "")))
  rows[[length(rows) + 1]] <- list(label = "Treated ZCTAs / CZs", cells = nfun(function(r) paste0(r$nu[["treated"]], " / ", r$nz[["treated"]])))
  rows[[length(rows) + 1]] <- list(label = "Control ZCTAs / CZs", cells = nfun(function(r) paste0(r$nu[["control"]], " / ", r$nz[["control"]])))
  win_f <- did_window(designs[[families[[fam]][1]]])
  cap <- paste0(
    if (fam == "dallas") paste0("Dallas ordinance (effective 2016-01-01), window ", format(win_f[["start"]]), " to ", format(win_f[["end"]]), ". ") else
      paste0("HB 2127 repeal (2023-09-01), window ", format(win_f[["start"]]), " to ", format(win_f[["end"]]), "; the San Antonio columns are a falsification check, expected to be about zero. "),
    "Poisson fixed-effects regressions of institutional bill counts, ZCTA and date fixed effects", if (v == "heat") " by temperature bin (ZCTA x bin, date x bin)" else "", ". ",
    "Estimates are on a log scale; SE clustered by commuting zone in parentheses. ",
    if (v == "level" || did_heat_es) { paste0("Event-study post averages weight the post-period coefficients by treated ZCTA-days; ", if (is.null(did_trim_months)) "event-time ends are pooled at 36 months (12 quarters). " else paste0("sample trimmed to ", did_trim_months, " months either side of the event. ")) } else "",
    if (v == "heat") "Hot-day rows are the extra effect on days in that bin relative to days below 80 F. " else "",
    if (v == "heat" && run_es_year) "The heat event study uses annual event time (years -3 to 2, reference year -1) because the reference month or quarter has no treated days in some temperature bins; hot-bin rows are the extra effect relative to days below 80 F; with two pre-years the pre-trend tests are weak. " else if (v == "heat" && !did_heat_es) "The heat event study is deferred: the reference month has no treated days in some temperature bins (PLAN_did_ordinances.md, section 11.1). " else "",
    "Few treated clusters: the randomization-inference p (placebo treatment assigned to each of the 46 control CZs, month grain) is the reliable one; its smallest attainable value is 1/47 = 0.021. ",
    "Expected signs: ", if (fam == "dallas") "negative." else "positive for Dallas and Austin, about zero for San Antonio.")
  safe_write(file.path(tbl_dir, paste0("did_", fam, "_", v, trim_sfx, ".tex")), function(p) write_did_tex(p, col_labels, rows, cap, groups))
}

# Compact summary of every estimate to the log
cat("\n", strrep("=", 70), "\nSUMMARY (daily-grain estimate; randomization-inference p in brackets)\n", strrep("=", 70), "\n", sep = "")
for (r in res) if (r$m != "es_quarter") {
  keys <- if (r$m == "did") grep("^did_", names(r$stat), value = TRUE) else grep("^post_", names(r$stat), value = TRUE)
  cat(sprintf("%-9s %-5s %-16s %-6s %-9s %s\n", r$des, r$smp, r$o, r$v, r$m,
              paste0(sub("^(did|post)_", "", keys), "=", sprintf("%.3f", r$stat[keys]), "[", fmt_p(r$ri_p[keys]), "]", collapse = "  ")))
}
stop_log()
