# ============================================================
# Script: es_config.R
# Purpose: Shared constants and helpers for the ordinance event studies
#          (sourced, not run): event dates (read from the ordinance sheet),
#          windows, outcomes, event-time construction, coefficient helpers.
# Inputs:  raw_dir/ordinances/Anti-deathstar_ordinances.xlsx (via
#            load_ordinance_dates())
# Outputs: none (objects and functions only)
# Author: EK  Date: 2026-10-27
# ============================================================
#
# Usage, after source("DeathStar/utils/project_paths.R"):
#   source("DeathStar/analysis/es_config.R")

source("DeathStar/analysis/rd_config.R")   # outcome_labels, theme_rd(), save_fig(),
                                           # start_log(), hb2127_date, hi_cutoff

# ── Geography ────────────────────────────────────────────────────────────────
dallas_cz <- 423L
austin_cz <- 482L
sa_cz     <- 480L

# ── Outcomes ─────────────────────────────────────────────────────────────────
# Home-ZIP series are primary (0-2% unmatched, never missing); facility-ZIP
# series are appendix only (54% of facility postal codes are missing for the
# institutional series; CAVEATS_zcta_health_visits.md section 4).
es_primary_outcomes  <- c("visits_inst_home", "visits_prof_home")
es_appendix_outcomes <- c("visits_inst_fac", "visits_prof_fac")
es_outcomes          <- c(es_primary_outcomes, es_appendix_outcomes)

# ── Temperature bins (on tmax_f), reference = first bin ──────────────────────
tbin_breaks <- c(-Inf, 80, 90, 95, 100, Inf)
tbin_labels <- c("tbin_low_80", "tbin_80_90", "tbin_90_95", "tbin_95_100", "tbin_100_high")

# ── Design constants ─────────────────────────────────────────────────────────
es_ref          <- -1
adoption_window <- c(-5, 6)     # event-years
repeal_window   <- c(-12, 9)    # event-quarters
repeal_start    <- as.Date("2020-09-01")  # 12 quarters before the HB 2127 date
placebo_shift_years <- 3        # fake Dallas adoption this many years early

# NULL = use every eligible control CZ in randomization inference
ri_n_draws <- NULL
ri_seed    <- 20261027

# ── Ordinance dates, read from the sheet (never hardcoded) ───────────────────
# Returns a data.frame: city, adopted, effective, cell_adopted, cell_effective.
# The sheet stores dates as Excel serials, except Dallas's effective date,
# which is text ("1-Jan-16").
load_ordinance_dates <- function() {
  f <- file.path(paths$raw_dir, "ordinances", "Anti-deathstar_ordinances.xlsx")
  if (!file.exists(f)) {
    stop("Missing ", f, ". Copy Anti-deathstar_ordinances.xlsx into raw_dir/ordinances/.")
  }
  raw <- suppressMessages(readxl::read_excel(f, sheet = 1, col_names = FALSE, .name_repair = "minimal"))
  raw <- as.data.frame(raw)
  hdr <- which(trimws(as.character(raw[[2]])) == "Municipality")
  col_adopt <- which(grepl("Date Adopted", as.character(unlist(raw[hdr, ]))))
  col_eff   <- which(grepl("Date Effective", as.character(unlist(raw[hdr, ]))))
  stopifnot(length(hdr) == 1, length(col_adopt) == 1, length(col_eff) == 1)

  as_date <- function(x) {
    x <- trimws(as.character(x))
    if (grepl("^[0-9]+$", x)) return(as.Date(as.numeric(x), origin = "1899-12-30"))
    old <- Sys.getlocale("LC_TIME"); on.exit(Sys.setlocale("LC_TIME", old))
    Sys.setlocale("LC_TIME", "C")
    as.Date(x, "%d-%b-%y")
  }
  rows <- (hdr + 1):nrow(raw)
  rows <- rows[!is.na(raw[rows, 2])]
  out <- data.frame(
    city      = trimws(as.character(raw[rows, 2])),
    adopted   = as.Date(vapply(rows, function(r) as_date(raw[r, col_adopt]), numeric(1)), origin = "1970-01-01"),
    effective = as.Date(vapply(rows, function(r) as_date(raw[r, col_eff]), numeric(1)), origin = "1970-01-01"),
    cell_adopted   = paste0(LETTERS[col_adopt], rows),
    cell_effective = paste0(LETTERS[col_eff], rows),
    stringsAsFactors = FALSE
  )
  if (anyNA(out$adopted) || anyNA(out$effective)) stop("Could not parse every ordinance date.")
  out
}

# ── Event time ───────────────────────────────────────────────────────────────
# Whole months from the event date (an event on day-of-month d starts a period
# on day d), then floor to years (12) or quarters (3). Bins the ends at the window.
event_time <- function(date, event_date, unit = c("year", "quarter", "month"), window) {
  unit <- match.arg(unit)
  lt <- as.POSIXlt(date); le <- as.POSIXlt(event_date)
  m <- (lt$year - le$year) * 12 + (lt$mon - le$mon) - (lt$mday < le$mday)
  k <- floor(m / switch(unit, year = 12, quarter = 3, month = 1))
  pmin(pmax(k, window[1]), window[2])
}

# ── Event definitions (built once the dates are loaded) ──────────────────────
# `window_end`: last date used. Adoption must end before HB 2127.
make_events <- function(ord) {
  eff <- function(city) ord$effective[ord$city == city]
  list(
    adoption_dallas = list(
      name = "adoption_dallas", unit = "year", window = adoption_window,
      event_date = eff("Dallas"), start_date = as.Date("2010-01-01"),
      end_date = hb2127_date - 1, group_col = "grp_adopt_dallas",
      cz_treated = dallas_cz, label = "Dallas ordinance"),
    repeal = list(
      name = "repeal", unit = "quarter", window = repeal_window,
      event_date = hb2127_date, start_date = repeal_start,
      end_date = as.Date("2100-01-01"), group_col = "grp_repeal",
      cz_treated = c(dallas_cz, austin_cz), label = "HB 2127 repeal")
  )
}

event_xlab <- function(ev) {
  paste0(switch(ev$unit, year = "Years", quarter = "Quarters", month = "Months"), " relative to ", ev$label,
         " (", format(ev$event_date), ")")
}

# ── Coefficient helpers (fixest i(event_time, var, ref = -1) names) ──────────
# Pull one tidy table of event-time coefficients for variable `var`.
es_coefs <- function(fit, var, level = 0.95) {
  b <- coef(fit); V <- vcov(fit)
  pat <- paste0("^event_time::(-?[0-9]+):", var, "$")
  nm <- names(b)[grepl(pat, names(b))]
  k <- as.integer(sub(pat, "\\1", nm))
  z <- qnorm(1 - (1 - level) / 2)
  se <- sqrt(diag(V)[nm])
  out <- data.frame(event_time = k, est = unname(b[nm]), se = unname(se),
                    lo = unname(b[nm] - z * se), hi = unname(b[nm] + z * se))
  out <- rbind(out, data.frame(event_time = es_ref, est = 0, se = 0, lo = 0, hi = 0))
  out[order(out$event_time), ]
}

# Equal-weight average of the post-period (event_time >= 0) coefficients, with
# its SE from the full covariance matrix.
es_post_avg <- function(fit, var) {
  b <- coef(fit); V <- vcov(fit)
  pat <- paste0("^event_time::(-?[0-9]+):", var, "$")
  nm <- names(b)[grepl(pat, names(b))]
  k <- as.integer(sub(pat, "\\1", nm))
  post <- nm[k >= 0]
  w <- rep(1 / length(post), length(post))
  est <- sum(w * b[post]); se <- sqrt(drop(t(w) %*% V[post, post, drop = FALSE] %*% w))
  c(est = unname(est), se = unname(se))
}

# Joint Wald test that all pre-period (event_time < ref) coefficients are zero.
# `cluster` is the clustering used for this test. The main estimates cluster by
# CZ, but every treated ZCTA sits in one or two CZs, so the CZ-clustered
# covariance of the treated coefficients is (near-)singular and the test is
# invalid; the default is therefore ZCTA clustering. Returns NA if the
# covariance is rank deficient (always the case at CZ grain, one unit per CZ).
es_pretrend_p <- function(fit, var, cluster = ~zcta5, min_k = -Inf) {
  nm <- names(coef(fit))
  pat <- paste0("^event_time::(-?[0-9]+):", var, "$")
  nm <- nm[grepl(pat, nm)]
  k <- as.integer(sub(pat, "\\1", nm))
  pre <- nm[k < es_ref & k > min_k]   # min_k: pass the pooled period to leave it out
  if (length(pre) == 0) return(NA_real_)
  V <- tryCatch(vcov(fit, vcov = cluster)[pre, pre, drop = FALSE], error = function(e) NULL)
  if (is.null(V) || qr(V)$rank < length(pre)) return(NA_real_)
  b <- coef(fit)[pre]
  pchisq(drop(t(b) %*% solve(V) %*% b), df = length(pre), lower.tail = FALSE)
}

# Distance-from-zero of the pre-period coefficients (mean square), used for the
# randomization-inference pre-trend test.
es_pretrend_stat <- function(fit, var, min_k = -Inf) {
  nm <- names(coef(fit))
  pat <- paste0("^event_time::(-?[0-9]+):", var, "$")
  nm <- nm[grepl(pat, nm)]
  k <- as.integer(sub(pat, "\\1", nm))
  mean(coef(fit)[nm[k < es_ref & k > min_k]]^2)
}
