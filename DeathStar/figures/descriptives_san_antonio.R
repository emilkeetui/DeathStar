# ============================================================
# Script: descriptives_san_antonio.R
# Purpose: Descriptive figures and tables for the daily heat index in the San
#          Antonio CZ (480). R port of the co-authors'
#          descriptives_san_antonio_cz.do.
# Inputs:  intermediate_dir/tx_cz_daily_panel_hi.parquet
#            (build/add_heat_index_cz.R)
# Outputs: output/figures/sanant_*.png
#          output/tables/sanant_month_summary.csv, sanant_year_summary.csv
#          intermediate_dir/logs/descriptives_san_antonio.log
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Differences from the Stata original: every figure is saved explicitly (the
# original exported nothing); the overlaid-years plot colours lines by year
# with a proper legend (the Stata legend() referred to plots by year instead of
# plot number); the leftover single-year plot is dropped; the calendar heatmap
# is filled by the heat index (the Stata version was a one-colour placeholder).

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/rd_config.R")

stop_log <- start_log("descriptives_san_antonio")

d <- load_sa_panel()
d$running <- d$hi_tmax - hi_cutoff
d$above95 <- as.numeric(d$hi_tmax >= hi_cutoff)
ylab_hi <- "Heat Index (°F)"
tab_dir <- file.path(paths$output_dir, "tables")

hline95 <- geom_hline(yintercept = hi_cutoff, colour = "red", linetype = "dashed")

# ── 1. Time series ───────────────────────────────────────────────────────────
save_fig(
  ggplot(d, aes(date, hi_tmax)) + geom_line(linewidth = 0.25) + hline95 +
    labs(title = "Daily Heat Index Over Time", x = "Date", y = ylab_hi,
         caption = "Red dashed line = 95°F ordinance trigger threshold") +
    theme_rd(),
  "sanant_hi_timeseries.png")

# ── 2. Overall distribution ──────────────────────────────────────────────────
x_ok <- d$hi_tmax[!is.na(d$hi_tmax)]
binw <- diff(range(x_ok)) / 30
save_fig(
  ggplot(d, aes(hi_tmax)) +
    geom_histogram(aes(y = after_stat(count / sum(count) * 100)), bins = 30,
                   fill = "grey70", colour = "white") +
    stat_function(fun = function(x) dnorm(x, mean(x_ok), sd(x_ok)) * binw * 100,
                  colour = "#1b6ca8", linewidth = 0.8) +
    geom_vline(xintercept = hi_cutoff, colour = "red", linetype = "dashed") +
    labs(title = "Distribution of Daily Heat Index Values",
         x = "Heat Index (°F)", y = "Percent of days",
         caption = "Red line = 95°F threshold; blue = normal density") +
    theme_rd(),
  "sanant_hitmax_hist.png")

save_fig(
  ggplot(d, aes(hi_tmax)) + geom_density(fill = "grey85") + cutoff_vline(hi_cutoff) +
    labs(title = "Kernel Density of Daily Heat Index", x = "Heat Index (°F)", y = "Density") +
    theme_rd(),
  "sanant_hi_kdensity.png")

cat("Summary statistics, hi_tmax:\n")
print(summary(d$hi_tmax)); cat("SD:", sd(d$hi_tmax, na.rm = TRUE), "\n")

# ── 3. Seasonal / monthly distribution ───────────────────────────────────────
save_fig(
  ggplot(d, aes(factor(month, labels = month.abb), hi_tmax)) + geom_boxplot(outlier.size = 0.5) +
    hline95 + labs(title = "Heat Index Distribution by Month", x = NULL, y = ylab_hi) + theme_rd(),
  "sanant_hi_box_month.png")

summ <- function(g) {
  data.frame(mean_hi = mean(g$hi_tmax, na.rm = TRUE), sd_hi = sd(g$hi_tmax, na.rm = TRUE),
             min_hi = min(g$hi_tmax, na.rm = TRUE), max_hi = max(g$hi_tmax, na.rm = TRUE),
             pct_above95 = 100 * mean(g$above95, na.rm = TRUE))
}
month_tab <- do.call(rbind, lapply(split(d, d$month), function(g) cbind(month = g$month[1], summ(g))))
write.csv(round(month_tab, 1), file.path(tab_dir, "sanant_month_summary.csv"), row.names = FALSE)
print(round(month_tab, 1), row.names = FALSE)

# ── 4. Day of week ───────────────────────────────────────────────────────────
save_fig(
  ggplot(d, aes(factor(dow, levels = 0:6, labels = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")),
                hi_tmax)) + geom_boxplot(outlier.size = 0.5) + hline95 +
    labs(title = "Heat Index Distribution by Day of Week", x = NULL, y = ylab_hi) + theme_rd(),
  "sanant_hi_box_dow.png")

# ── 5. Year over year ────────────────────────────────────────────────────────
save_fig(
  ggplot(d, aes(doy, hi_tmax, group = year, colour = year)) +
    geom_line(linewidth = 0.3) + hline95 +
    scale_colour_viridis_c(name = "Year", breaks = seq(2010, 2025, 5)) +
    labs(title = "Heat Index by Day of Year", x = "Day of Year", y = ylab_hi) +
    theme_rd() + theme(legend.key.width = unit(1.5, "cm")),
  "sanant_hi_doy_by_year.png")

save_fig(
  ggplot(d, aes(doy, hi_tmax)) + geom_line(linewidth = 0.2) + hline95 +
    facet_wrap(~year) +
    labs(title = "Heat Index by Day of Year, by Year", x = "Day of Year", y = ylab_hi) +
    theme_rd() + theme(strip.text = element_text(size = 7), axis.text = element_text(size = 6)),
  "sanant_hi_doy_by_year_facets.png")

year_tab <- do.call(rbind, lapply(split(d, d$year), function(g) {
  data.frame(year = g$year[1], mean_hi = mean(g$hi_tmax, na.rm = TRUE),
             n_days = sum(!is.na(g$hi_tmax)), days_above95 = sum(g$above95, na.rm = TRUE))
}))
year_tab$pct_above95 <- 100 * year_tab$days_above95 / year_tab$n_days
write.csv(round(year_tab, 1), file.path(tab_dir, "sanant_year_summary.csv"), row.names = FALSE)
print(round(year_tab, 1), row.names = FALSE)

# ── 6. Calendar heatmap (day of month x month, one panel per year) ───────────
d$day_of_month <- as.integer(format(d$date, "%d"))
save_fig(
  ggplot(d, aes(factor(month, labels = month.abb), day_of_month, fill = hi_tmax)) +
    geom_tile() + facet_wrap(~year) +
    scale_y_reverse(breaks = c(1, 15, 31)) +
    scale_fill_viridis_c(option = "inferno", name = ylab_hi) +
    labs(title = "Calendar Heatmap of Heat Index", x = "Month", y = "Day of Month") +
    theme_rd() + theme(strip.text = element_text(size = 7),
                       axis.text = element_text(size = 5),
                       legend.key.width = unit(1.5, "cm")),
  "sanant_hi_calendar_heatmap.png")

# ── 7. Days around the 95 degree threshold ───────────────────────────────────
cat("\nShare of days with heat index >= 95:\n"); print(table(d$above95, useNA = "ifany"))
cat("\nBy year:\n"); print(table(d$year, d$above95))

running_hist <- function(dat, suffix, subtitle) {
  save_fig(
    ggplot(dat, aes(running)) +
      geom_histogram(aes(y = after_stat(count / sum(count) * 100)), bins = 40,
                     fill = "grey70", colour = "white") +
      cutoff_vline(0) +
      labs(title = "Distribution of Running Variable Around the Cutoff", subtitle = subtitle,
           x = "Heat Index - 95", y = "Percent") + theme_rd(),
    paste0("sanant_running_hist", suffix, ".png"))
}
running_hist(d, "_all", "All days")
running_hist(d[d$date >= ordinance_date, ], "_post", "On/after 2023-08-31")
running_hist(d[d$date < ordinance_date, ], "_pre", "Before 2023-08-31")

stop_log()
cat("Done: descriptives_san_antonio.R\n")
