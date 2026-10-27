# ============================================================
# Script: heat_index.R
# Purpose: NWS heat index (Rothfusz regression with the Steadman simple
#          estimate and the low/high-humidity adjustments), vectorised.
#          R port of the `heatindex` program in the co-authors' Stata file
#          "0a.Add heat index to cz data.do".
# Inputs:  none (functions only)
# Outputs: heat_index_f(), check_heat_index()
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Usage:
#   source("DeathStar/utils/heat_index.R")
#   hi <- heat_index_f(temp_f = tmax_f, rh = rh_mean)
#
# Self-check against the NWS heat index table:  check_heat_index()

# temp_f: temperature in degrees Fahrenheit.  rh: relative humidity in percent
# (0-100).  Returns the heat index in degrees F; NA if temp_f or rh is NA.
heat_index_f <- function(temp_f, rh) {
  t <- temp_f
  # Step 1: simple (Steadman) estimate
  simple <- 0.5 * (t + 61 + ((t - 68) * 1.2) + (rh * 0.094))

  # Step 2: full Rothfusz regression
  full <- -42.379 +
    2.04901523 * t +
    10.14333127 * rh -
    0.22475541 * t * rh -
    0.00683783 * t^2 -
    0.05481717 * rh^2 +
    0.00122874 * t^2 * rh +
    0.00085282 * t * rh^2 -
    0.00000199 * t^2 * rh^2

  # Step 3: low-humidity adjustment (subtract) if RH < 13 and 80 <= T <= 112
  low <- !is.na(rh) & !is.na(t) & rh < 13 & t >= 80 & t <= 112
  adj_low <- ifelse(low, ((13 - rh) / 4) * sqrt(pmax(17 - abs(t - 95), 0) / 17), 0)
  full <- full - adj_low

  # Step 4: high-humidity adjustment (add) if RH > 85 and 80 <= T <= 87
  high <- !is.na(rh) & !is.na(t) & rh > 85 & t >= 80 & t <= 87
  adj_high <- ifelse(high, ((rh - 85) / 10) * ((87 - t) / 5), 0)
  full <- full + adj_high

  # Step 5: use the simple estimate if (simple + T) / 2 < 80
  out <- ifelse((simple + t) / 2 < 80, simple, full)

  # Step 6: NA if either input is NA
  out[is.na(t) | is.na(rh)] <- NA_real_
  out
}

# Spot-check against published NWS table values (within 1 degree F).
check_heat_index <- function() {
  ref <- data.frame(
    temp_f   = c(80, 90, 96, 100, 110, 85),
    rh       = c(40, 70, 65, 40, 40, 90),
    expected = c(80, 106, 121, 109, 136, 101)   # NWS heat index chart
  )
  ref$got <- heat_index_f(ref$temp_f, ref$rh)
  ref$ok  <- abs(ref$got - ref$expected) <= 1
  print(ref)
  stopifnot(all(ref$ok), is.na(heat_index_f(NA_real_, 50)), is.na(heat_index_f(90, NA_real_)))
  cat("heat_index_f: all NWS table spot-checks passed\n")
  invisible(ref)
}
