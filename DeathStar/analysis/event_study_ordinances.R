# ============================================================
# Script: event_study_ordinances.R
# Purpose: Event studies of the municipal heat ordinances on workers' comp
#          medical-bill counts: adoption (Dallas) and repeal (HB 2127; Austin
#          and Dallas), ZCTA x day, with CZ-grain robustness, pre-trend Wald
#          tests and randomization inference over control CZs.
# Inputs:  intermediate_dir/es_zcta_panel.parquet   (build/build_es_panel.R)
#          intermediate_dir/tx_cz_daily_panel_hi.parquet (CZ-grain robustness)
#          raw_dir/ordinances/Anti-deathstar_ordinances.xlsx
# Outputs: output/figures/es_{e}_{s}_{o}.png, es_{e}_{s}_{o}_cz.png
#          output/tables/es_{e}_{o}.tex, es_{e}_{o}_coefs.csv
#          intermediate_dir/logs/event_study_ordinances.log
# Author: EK  Date: 2026-10-27
# ============================================================
#
# {e} = adoption_dallas | repeal      {s} = level | heat | tbins
#
# PRE-SPECIFIED EXPECTED SIGNS (written before any estimate was run)
#   ES-1 (level): effect of the law on total bills. No sign is imposed.
#   ES-2 (heat), coefficients on treated x hot x event_time:
#     adoption: NEGATIVE after the event (protection lowers hot-day bills);
#     repeal:   POSITIVE after the event (hot-day bills rise once protection
#               is removed).
#   Pre-event coefficients should be zero (joint Wald test reported).
#   Austin's adoption (2010-07-29) is not studied: the data start 2010-01-01,
#   so it has no full pre-year.
#
# Model-run switches (set before sourcing):
#   es_mode      "run" (default) or "bench" (time fits on a ZCTA subsample,
#                writes nothing)
#   es_ri        TRUE (default) / FALSE: randomization inference
#   es_ri_grain  "month" (default) or "day": grain of the RI refits. Actual and
#                placebo statistics use the same grain.
#   es_events    subset of c("adoption_dallas", "repeal")
#   es_outcomes_run  subset of es_outcomes

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/es_config.R")

suppressMessages({library(arrow); library(dplyr); library(fixest)})
setFixest_nthreads(0)
setFixest_notes(FALSE)

if (exists("es_output_dir")) paths$output_dir <- es_output_dir   # smoke tests write elsewhere
if (!exists("es_mode"))         es_mode <- "run"
if (!exists("es_ri"))           es_ri <- TRUE
if (!exists("es_ri_grain"))     es_ri_grain <- "month"
if (!exists("es_outcomes_run")) es_outcomes_run <- es_outcomes
if (!exists("es_bench_frac"))   es_bench_frac <- 0.02

fig_dir <- file.path(paths$output_dir, "figures")
tbl_dir <- file.path(paths$output_dir, "tables")

# ── Data prep ────────────────────────────────────────────────────────────────
load_es_panel <- function(frac = NULL) {
  f <- file.path(paths$intermediate_dir, "es_zcta_panel.parquet")
  if (!file.exists(f)) stop("Missing ", f, ". Run DeathStar/build/build_es_panel.R first.")
  p <- read_parquet(f)
  if (!is.null(frac)) {
    set.seed(ri_seed)
    z <- unique(p$zcta5)
    p <- p[p$zcta5 %in% sample(z, ceiling(frac * length(z))), ]
  }
  p
}

# Estimation sample for one event: treated + control ZCTAs in the event's date
# window, with event time (binned at the window ends).
prep_event <- function(panel, ev, group_col = ev$group_col, treated_code = 1L,
                       event_date = ev$event_date, window = ev$window,
                       start_date = ev$start_date, end_date = ev$end_date) {
  g <- panel[[group_col]]
  keep <- !is.na(g) & g %in% c(0L, treated_code) &
    panel$date >= start_date & panel$date <= end_date
  d <- panel[keep, ]
  d$treated     <- as.numeric(d[[group_col]] == treated_code)
  d$event_time  <- event_time(d$date, event_date, ev$unit, window)
  d$treated_hot <- d$treated * d$hot
  for (k in 2:5) d[[paste0("tt", k)]] <- d$treated * (d$tbin == k)
  d
}

# Month-grain version, for RI: sums bills (NA if any day in the cell is NA, so
# partly covered months drop out) by ZCTA x month x hot status.
collapse_month <- function(d, outcomes, by_hot) {
  d$ym <- as.integer(format(d$date, "%Y")) * 12L + as.integer(format(d$date, "%m"))
  keys <- c("zcta5", "cz_id", "ym", "event_time", "treated", if (by_hot) "hot")
  d %>% group_by(across(all_of(keys))) %>%
    summarise(n_days = n(), across(all_of(outcomes), ~ if (anyNA(.x)) NA_real_ else sum(.x)), .groups = "drop") %>%
    mutate(date = ym, treated_hot = treated * if (by_hot) hot else 0)
}

# ── Fits (all return fixest objects; never "the last result") ────────────────
fml <- function(y, rhs, fe) as.formula(paste0(y, " ~ ", rhs, " | ", fe))
rhs_level <- "i(event_time, treated, ref = -1)"
rhs_heat  <- paste(rhs_level, "+ i(event_time, treated_hot, ref = -1)")
rhs_tbins <- paste(rhs_level, "+", paste0("i(event_time, tt", 2:5, ", ref = -1)", collapse = " + "))

# Month-grain cells sum a varying number of days, so they carry an exposure offset.
off_for <- function(d) if ("n_days" %in% names(d)) ~log(n_days) else NULL
fit_level <- function(d, o, cl = ~cz_id) fepois(fml(o, rhs_level, "zcta5 + date"), d, cluster = cl, offset = off_for(d))
fit_heat  <- function(d, o, cl = ~cz_id) fepois(fml(o, rhs_heat, "zcta5^hot + date^hot"), d, cluster = cl, offset = off_for(d))
fit_tbins <- function(d, o, cl = ~cz_id) fepois(fml(o, rhs_tbins, "zcta5^tbin + date^tbin"), d, cluster = cl)
fit_log1p <- function(d, o, cl = ~cz_id) {
  d$.y <- log1p(d[[o]])
  feols(fml(".y", rhs_level, "zcta5 + date"), d, cluster = cl)
}

# ── Plot ─────────────────────────────────────────────────────────────────────
es_plot <- function(co, ev, o, subtitle, title, band = NULL, ylab_suffix = "(Poisson coef., ≈ % change)") {
  p <- ggplot(co, aes(event_time, est))
  if (!is.null(band)) {
    p <- p + geom_ribbon(data = band, aes(event_time, ymin = lo, ymax = hi),
                         inherit.aes = FALSE, fill = "grey80", alpha = 0.8)
  }
  p +
    geom_hline(yintercept = 0, colour = "grey40") +
    cutoff_vline(es_ref + 0.5) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, colour = "#1b6ca8") +
    geom_point(colour = "#1b6ca8", size = 1.8) +
    scale_x_continuous(breaks = function(x) seq(ceiling(x[1]), floor(x[2]), by = 1)) +
    labs(title = title, subtitle = subtitle, x = event_xlab(ev),
         y = paste(outcome_labels[[o]], ylab_suffix)) +
    theme_rd() + theme(plot.subtitle = element_text(size = 8))
}

fmt_p <- function(p) ifelse(is.na(p), "NA", sprintf("%.3f", p))

# ── Randomization inference ──────────────────────────────────────────────────
# Re-assign the event to each eligible control CZ in turn (its ZCTAs
# placebo-treated, real treated and buffer ZCTAs excluded), re-estimate, and
# compare the average post-period coefficient with the actual one.
run_ri <- function(d, o, spec) {
  by_hot <- spec == "heat"
  grain  <- es_ri_grain
  base <- if (grain == "month") collapse_month(d, o, by_hot) else d
  base <- base[!is.na(base[[o]]), ]
  fitter <- if (spec == "level") fit_level else fit_heat
  var    <- if (spec == "level") "treated" else "treated_hot"
  actual <- fitter(base, o)
  a <- es_post_avg(actual, var)
  a_pre <- es_pretrend_stat(actual, var)
  ctrl <- base[base$treated == 0, ]
  czs <- sort(unique(ctrl$cz_id))
  if (!is.null(ri_n_draws)) { set.seed(ri_seed); czs <- sample(czs, min(ri_n_draws, length(czs))) }
  res <- lapply(czs, function(z) {
    dd <- ctrl
    dd$treated <- as.numeric(dd$cz_id == z)
    dd$treated_hot <- dd$treated * if (by_hot) dd$hot else 0
    f <- tryCatch(fitter(dd, o), error = function(e) NULL)
    if (is.null(f)) return(NULL)
    co <- es_coefs(f, var)
    list(cz = z, post = es_post_avg(f, var)[["est"]], pre = es_pretrend_stat(f, var), coefs = co)
  })
  res <- Filter(Negate(is.null), res)
  post <- vapply(res, `[[`, numeric(1), "post")
  pre  <- vapply(res, `[[`, numeric(1), "pre")
  allc <- do.call(rbind, lapply(res, function(r) cbind(cz = r$cz, r$coefs)))
  band <- allc %>% group_by(event_time) %>%
    summarise(lo = quantile(est, 0.05), hi = quantile(est, 0.95), .groups = "drop")
  list(p = (1 + sum(abs(post) >= abs(a[["est"]]))) / (1 + length(post)),
       pre_p = (1 + sum(pre >= a_pre)) / (1 + length(pre)),
       n_placebo = length(post), actual_post = a, grain = grain, band = band, placebo_post = post)
}

# ── Table writer ─────────────────────────────────────────────────────────────
write_es_tex <- function(cols, path, caption) {
  hdr <- paste(c("", vapply(cols, `[[`, "", "label")), collapse = " & ")
  cell <- function(est, se) if (is.na(est)) "--" else sprintf("%.3f (%.3f)", est, se)
  rows <- c(
    paste(c("Post-period average", vapply(cols, function(c) cell(c$post[["est"]], c$post[["se"]]), "")), collapse = " & "),
    paste(c("Pre-trend Wald p (ZCTA-clustered)", vapply(cols, function(c) fmt_p(c$pre_p), "")), collapse = " & "),
    paste(c("Pre-trend randomization-inference p", vapply(cols, function(c) fmt_p(c$ri_pre_p), "")), collapse = " & "),
    paste(c("Randomization-inference p", vapply(cols, function(c) fmt_p(c$ri_p), "")), collapse = " & "),
    paste(c("Observations", vapply(cols, function(c) format(c$n, big.mark = ""), "")), collapse = " & "),
    paste(c("Treated ZCTAs / CZs", vapply(cols, function(c) as.character(c$n_treat), "")), collapse = " & "),
    paste(c("Control ZCTAs / CZs", vapply(cols, function(c) as.character(c$n_ctrl), "")), collapse = " & "))
  nc <- length(cols) + 1
  writeLines(c(
    paste0("\\begin{tabular}{l", strrep("c", length(cols)), "}"), "\\toprule",
    paste0(hdr, " \\\\"), "\\midrule",
    paste0(rows, " \\\\"), "\\bottomrule",
    paste0("\\multicolumn{", nc, "}{p{0.95\\textwidth}}{\\footnotesize ", caption, "} \\\\"),
    "\\end{tabular}"), path)
}

n_units <- function(d, col = "zcta5") c(treated = n_distinct(d[[col]][d$treated == 1]),
                                         control = n_distinct(d[[col]][d$treated == 0]))

# ── CZ-grain data ────────────────────────────────────────────────────────────
load_cz_panel <- function() {
  f <- file.path(paths$intermediate_dir, "tx_cz_daily_panel_hi.parquet")
  if (!file.exists(f)) stop("Missing ", f, ". Run DeathStar/build/add_heat_index_cz.R first.")
  p <- as.data.frame(read_parquet(f))
  p$cz_id <- as.integer(p$cz_id)
  p$zcta5 <- p$cz_id          # the unit id; keeps the fit functions unchanged
  p$hot <- as.integer(p$hi_tmax >= hi_cutoff)
  p
}
prep_event_cz <- function(p, ev) {
  p <- p[p$date >= ev$start_date & p$date <= ev$end_date & p$cz_id != sa_cz, ]
  if (ev$name == "adoption_dallas") p <- p[p$cz_id != austin_cz, ]
  p$treated <- as.numeric(p$cz_id %in% ev$cz_treated)
  p$event_time <- event_time(p$date, ev$event_date, ev$unit, ev$window)
  p$treated_hot <- p$treated * p$hot
  p
}

# ══════════════════════════════ BENCHMARK ═════════════════════════════════════
if (es_mode == "bench") {
  ord <- load_ordinance_dates(); events <- make_events(ord)
  panel <- load_es_panel(es_bench_frac)
  cat("Benchmark panel:", nrow(panel), "rows,", n_distinct(panel$zcta5), "ZCTAs\n")
  tm <- function(expr) { t0 <- Sys.time(); force(expr); as.numeric(difftime(Sys.time(), t0, units = "secs")) }
  out <- list()
  for (e in names(events)) {
    ev <- events[[e]]
    d <- prep_event(panel, ev); o <- "visits_inst_home"; d <- d[!is.na(d[[o]]), ]
    cat("\n", e, ": daily sample", nrow(d), "rows;", paste(n_units(d), collapse = " treated / "), "control ZCTAs\n")
    out[[paste(e, "level_daily")]] <- tm(fit_level(d, o))
    out[[paste(e, "heat_daily")]]  <- tm(fit_heat(d, o))
    out[[paste(e, "tbins_daily")]] <- tm(fit_tbins(d, o))
    out[[paste(e, "log1p_daily")]] <- tm(fit_log1p(d, o))
    for (sp in c("level", "heat")) {
      m <- collapse_month(d, o, sp == "heat"); m <- m[!is.na(m[[o]]), ]
      out[[paste(e, sp, "month")]] <- tm((if (sp == "level") fit_level else fit_heat)(m, o))
      cat("  month-grain", sp, "rows:", nrow(m), "\n")
    }
  }
  print(data.frame(fit = names(out), seconds = round(unlist(out), 1)), row.names = FALSE)
  cat("\nPeak R memory (Mb, gc):", round(sum(gc()[, 6])), "\n")
  quit(save = "no")
}

# ══════════════════════════════════ RUN ═══════════════════════════════════════
stop_log <- start_log("event_study_ordinances")
cat("fixest", as.character(packageVersion("fixest")), " ri:", es_ri, " ri grain:", es_ri_grain, "\n")
ord <- load_ordinance_dates()
cat("Ordinance dates from the sheet (cells in the last two columns):\n"); print(ord, row.names = FALSE)
events <- make_events(ord)
events <- events[names(events) %in% (if (exists("es_events")) es_events else names(events))]
# Month-grain RI needs events that start on the first of a month
stopifnot(all(vapply(events, function(x) as.POSIXlt(x$event_date)$mday == 1, logical(1))))

panel <- load_es_panel(if (exists("es_sample_frac")) es_sample_frac else NULL)
cz_panel <- load_cz_panel()
fits <- list(); ri_res <- list(); coef_tabs <- list()
dir.create(fig_dir, FALSE, TRUE); dir.create(tbl_dir, FALSE, TRUE)

for (e in names(events)) {
  ev <- events[[e]]
  cat("\n", strrep("=", 70), "\nEVENT: ", e, " (", format(ev$event_date), ")\n", strrep("=", 70), "\n", sep = "")
  d_all <- prep_event(panel, ev)
  dcz_all <- prep_event_cz(cz_panel, ev)
  fits[[e]] <- list(level = list(), heat = list(), tbins = list(), log1p = list(), cz_level = list(), cz_heat = list())

  # ── Checks: composition and coverage (printed before any estimate) ─────────
  cat("\nComposition: distinct ZCTAs by event time (treated / control), all outcomes pooled\n")
  comp <- d_all %>% group_by(event_time) %>%
    summarise(n_treated = n_distinct(zcta5[treated == 1]), n_control = n_distinct(zcta5[treated == 0]), .groups = "drop")
  print(as.data.frame(comp), row.names = FALSE)
  if (length(unique(comp$n_treated)) > 1) {
    cat("NOTE: treated-ZCTA count varies over event time (ZCTA vintage change in 2020: some codes exist in one vintage only).\n")
  }

  for (o in es_outcomes_run) {
    cat("\n", strrep("-", 60), "\nOutcome: ", o, "\n", strrep("-", 60), "\n", sep = "")
    d <- d_all[!is.na(d_all[[o]]), ]
    dcz <- dcz_all[!is.na(dcz_all[[o]]), ]
    nu <- n_units(d); nz <- n_units(dcz, "cz_id")
    cat("Estimation sample:", nrow(d), "ZCTA-days;", nu[["treated"]], "treated /", nu[["control"]], "control ZCTAs\n")
    cat("Non-missing observations by event time (treated | control):\n")
    cov <- d %>% group_by(event_time) %>% summarise(n_treated = sum(treated == 1), n_control = sum(treated == 0), .groups = "drop")
    print(as.data.frame(cov), row.names = FALSE)
    if (any(cov$n_treated == 0 | cov$n_control == 0)) cat("WARNING: an event-time bin has no treated or no control observations.\n")

    primary <- o %in% es_primary_outcomes

    fits[[e]]$level[[o]] <- fit_level(d, o)
    fits[[e]]$heat[[o]]  <- fit_heat(d, o)
    fits[[e]]$log1p[[o]] <- fit_log1p(d, o)
    if (primary) fits[[e]]$tbins[[o]] <- fit_tbins(d, o)
    fits[[e]]$cz_level[[o]] <- fit_level(dcz, o)
    fits[[e]]$cz_heat[[o]]  <- fit_heat(dcz, o)

    ri <- list(level = NULL, heat = NULL)
    if (es_ri) for (sp in c("level", "heat")) {
      cat("\nRandomization inference:", sp, "(grain:", es_ri_grain, ") ...\n"); t0 <- Sys.time()
      ri[[sp]] <- run_ri(d, o, sp)
      cat("  daily-grain post avg =", round(es_post_avg(if (sp == "level") fits[[e]]$level[[o]] else fits[[e]]$heat[[o]],
                                                          if (sp == "level") "treated" else "treated_hot")[["est"]], 4), "
")
      cat("  RI-grain actual post avg =", round(ri[[sp]]$actual_post[["est"]], 4), "; placebo CZs =", ri[[sp]]$n_placebo,
          "; RI p =", fmt_p(ri[[sp]]$p), "; ", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
    }
    ri_res[[paste(e, o)]] <- ri

    # ── Figures and numbers ────────────────────────────────────────────────
    specs <- list(
      list(s = "level", f = fits[[e]]$level[[o]], var = "treated", ri = ri$level, cz = FALSE,
           title = paste0(ev$label, ": effect on ", o, " (level)")),
      list(s = "heat", f = fits[[e]]$heat[[o]], var = "treated_hot", ri = ri$heat, cz = FALSE,
           title = paste0(ev$label, ": change in hot-day ", o)),
      list(s = "level", f = fits[[e]]$cz_level[[o]], var = "treated", ri = NULL, cz = TRUE,
           title = paste0(ev$label, ": effect on ", o, " (CZ grain)")),
      list(s = "heat", f = fits[[e]]$cz_heat[[o]], var = "treated_hot", ri = NULL, cz = TRUE,
           title = paste0(ev$label, ": change in hot-day ", o, " (CZ grain)")))
    summ <- list()
    for (sp in specs) {
      co <- es_coefs(sp$f, sp$var)
      pa <- es_post_avg(sp$f, sp$var)
      pp <- if (sp$cz) NA_real_ else es_pretrend_p(sp$f, sp$var)   # one treated unit per CZ: Wald not defined
      n_t <- if (sp$cz) nz[["treated"]] else nu[["treated"]]; n_c <- if (sp$cz) nz[["control"]] else nu[["control"]]
      sub <- sprintf("%d treated / %d control %s | pre-trend p = %s (Wald), %s (RI) | RI p = %s | post avg = %.3f (se %.3f)",
                     n_t, n_c, if (sp$cz) "CZs" else "ZCTAs", fmt_p(pp), fmt_p(if (is.null(sp$ri)) NA else sp$ri$pre_p),
                     fmt_p(if (is.null(sp$ri)) NA else sp$ri$p), pa[["est"]], pa[["se"]])
      p <- es_plot(co, ev, o, sub, sp$title, band = if (is.null(sp$ri)) NULL else sp$ri$band)
      nm <- paste0("es_", e, "_", sp$s, "_", o, if (sp$cz) "_cz" else "", ".png")
      if (file.exists(file.path(fig_dir, nm)) && !exists("es_overwrite")) {
        cat("Exists, not overwriting (set es_overwrite <- TRUE):", nm, "\n")
      } else save_fig(p, nm)
      cat(sprintf("%-8s%s post avg %8.4f (se %.4f)  pre-trend p %s\n", sp$s, if (sp$cz) " [CZ]" else "     ", pa[["est"]], pa[["se"]], fmt_p(pp)))
      summ[[paste0(sp$s, if (sp$cz) "_cz" else "")]] <- list(post = pa, pre_p = pp, co = co, n = nobs(sp$f), n_t = n_t, n_c = n_c)
      coef_tabs[[length(coef_tabs) + 1]] <- cbind(event = e, outcome = o, spec = paste0(sp$s, if (sp$cz) "_cz" else ""), co)
    }

    # log1p (table only)
    f1 <- fits[[e]]$log1p[[o]]
    summ$log1p <- list(post = es_post_avg(f1, "treated"), pre_p = es_pretrend_p(f1, "treated"), n = nobs(f1))
    coef_tabs[[length(coef_tabs) + 1]] <- cbind(event = e, outcome = o, spec = "log1p", es_coefs(f1, "treated"))

    # tbins: one panel per bin, primary outcomes only
    if (primary) {
      ft <- fits[[e]]$tbins[[o]]
      bl <- tbin_labels[2:5]
      tco <- do.call(rbind, lapply(2:5, function(k) cbind(bin = bl[k - 1], es_coefs(ft, paste0("tt", k)))))
      pk <- vapply(2:5, function(k) es_pretrend_p(ft, paste0("tt", k)), numeric(1))
      cat("tbins pre-trend p by bin:", paste(bl, fmt_p(pk), collapse = "; "), "\n")
      tco$bin <- factor(tco$bin, bl, paste0(bl, " (pre p=", fmt_p(pk), ")"))
      pt <- ggplot(tco, aes(event_time, est)) + geom_hline(yintercept = 0, colour = "grey40") +
        cutoff_vline(es_ref + 0.5) +
        geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, colour = "#1b6ca8") +
        geom_point(colour = "#1b6ca8", size = 1.4) + facet_wrap(~bin, ncol = 2) +
        labs(title = paste0(ev$label, ": ", o, ", by tmax bin (ref: below 80 F)"),
             subtitle = sprintf("%d treated / %d control ZCTAs; treated x bin x event time", nu[["treated"]], nu[["control"]]),
             x = event_xlab(ev), y = paste(outcome_labels[[o]], "(Poisson coef., ≈ % change)")) +
        theme_rd() + theme(plot.subtitle = element_text(size = 8))
      nm <- paste0("es_", e, "_tbins_", o, ".png")
      if (file.exists(file.path(fig_dir, nm)) && !exists("es_overwrite")) cat("Exists, not overwriting:", nm, "\n") else save_fig(pt, nm)
      tco$bin <- as.character(tco$bin)
      coef_tabs[[length(coef_tabs) + 1]] <- cbind(event = e, outcome = o, spec = "tbins", tco)
    }

    # table and coefficients csv
    cols <- list(
      list(label = "Level (Poisson)", post = summ$level$post, pre_p = summ$level$pre_p, ri_p = if (is.null(ri$level)) NA else ri$level$p, ri_pre_p = if (is.null(ri$level)) NA else ri$level$pre_p,
           n = summ$level$n, n_treat = summ$level$n_t, n_ctrl = summ$level$n_c),
      list(label = "Hot-day change (Poisson)", post = summ$heat$post, pre_p = summ$heat$pre_p, ri_p = if (is.null(ri$heat)) NA else ri$heat$p, ri_pre_p = if (is.null(ri$heat)) NA else ri$heat$pre_p,
           n = summ$heat$n, n_treat = summ$heat$n_t, n_ctrl = summ$heat$n_c),
      list(label = "Level, log(1+y) OLS", post = summ$log1p$post, pre_p = summ$log1p$pre_p, ri_p = NA, ri_pre_p = NA,
           n = summ$log1p$n, n_treat = summ$level$n_t, n_ctrl = summ$level$n_c),
      list(label = "Level, CZ grain", post = summ$level_cz$post, pre_p = summ$level_cz$pre_p, ri_p = NA, ri_pre_p = NA,
           n = summ$level_cz$n, n_treat = summ$level_cz$n_t, n_ctrl = summ$level_cz$n_c))
    cap <- paste0("Event study: ", ev$label, " (", format(ev$event_date), "), ", outcome_labels[[o]], ". ",
                  "Post-period average of event-time coefficients (cluster-robust SE by commuting zone in parentheses); ",
                  "the hot-day column is the treated x hot-day coefficients. Reference period ", es_ref, ". ",
                  "Few treated clusters: the randomization-inference p (placebo event assigned to each control CZ, ",
                  ifelse(es_ri, paste0(es_ri_grain, " grain"), "not run"), ") is the reliable one; its smallest attainable value is about 1/(1 + number of control CZs).")
    tex <- file.path(tbl_dir, paste0("es_", e, "_", o, ".tex"))
    if (file.exists(tex) && !exists("es_overwrite")) cat("Exists, not overwriting:", basename(tex), "\n") else write_es_tex(cols, tex, cap)
    # ── Log-only checks (plan 9.8) ───────────────────────────────────────────
    if (primary && e == "adoption_dallas") {
      fake <- seq(ev$event_date, by = paste0("-", placebo_shift_years, " years"), length.out = 2)[2]
      dp <- prep_event(panel, ev, event_date = fake, window = c(-placebo_shift_years, 2),
                       end_date = ev$event_date - 1)
      dp <- dp[!is.na(dp[[o]]), ]
      cat("
PLACEBO DATE: fake Dallas adoption on", format(fake), "(pre-period data only; coefficients should be about 0)
")
      for (nm in c("level", "heat")) {
        f <- (if (nm == "level") fit_level else fit_heat)(dp, o)
        v <- if (nm == "level") "treated" else "treated_hot"
        pa <- es_post_avg(f, v)
        cat(sprintf("  %-5s post avg %8.4f (se %.4f), t = %.2f
", nm, pa[["est"]], pa[["se"]], pa[["est"]] / pa[["se"]]))
      }
    }
    if (primary && e == "repeal") {
      ds <- prep_event(panel, ev, treated_code = 2L)
      ds <- ds[!is.na(ds[[o]]), ]
      f <- fit_level(ds, o)
      pa <- es_post_avg(f, "treated")
      cat(sprintf("
SANITY (descriptive only): repeal window with San Antonio as 'treated': post avg %.4f (se %.4f); %d SA ZCTAs
",
                  pa[["est"]], pa[["se"]], n_distinct(ds$zcta5[ds$treated == 1])))
    }

    csv <- file.path(tbl_dir, paste0("es_", e, "_", o, "_coefs.csv"))
    if (file.exists(csv) && !exists("es_overwrite")) cat("Exists, not overwriting:", basename(csv), "\n") else
      write.csv(dplyr::bind_rows(coef_tabs), csv, row.names = FALSE)
    coef_tabs <- list()
    gc()
  }
}
stop_log()
