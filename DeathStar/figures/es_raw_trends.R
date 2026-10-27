# ============================================================
# Script: es_raw_trends.R
# Purpose: Descriptive companions to the ordinance event studies: raw trends in
#          medical-bill counts for treated vs control ZCTAs, and the
#          treated-minus-control gap on hot vs non-hot days.
# Inputs:  intermediate_dir/es_zcta_panel.parquet (build/build_es_panel.R)
#          raw_dir/ordinances/Anti-deathstar_ordinances.xlsx
# Outputs: output/figures/es_raw_{e}_{o}.png, es_raw_hotgap_{e}_{o}.png
#          intermediate_dir/logs/es_raw_trends.log
# Author: EK  Date: 2026-10-27
# ============================================================
#
# {e} = adoption_dallas | repeal.  Bills are counts of workers' comp medical
# bills, not visits. Same samples as event_study_ordinances.R: San Antonio and
# buffer ZCTAs dropped, treatment fixed at the event's base date.

source("DeathStar/utils/project_paths.R")
source("DeathStar/analysis/es_config.R")

suppressMessages({library(arrow); library(dplyr)})

stop_log <- start_log("es_raw_trends")
fig_dir <- file.path(paths$output_dir, "figures")
if (exists("es_output_dir")) { paths$output_dir <- es_output_dir; fig_dir <- file.path(es_output_dir, "figures") }

ord <- load_ordinance_dates()
events <- make_events(ord)
panel <- arrow::read_parquet(file.path(paths$intermediate_dir, "es_zcta_panel.parquet"))
if (exists("es_sample_frac")) {
  set.seed(ri_seed)
  z <- unique(panel$zcta5); panel <- panel[panel$zcta5 %in% sample(z, ceiling(es_sample_frac * length(z))), ]
}

save_unless_exists <- function(p, name) {
  if (file.exists(file.path(fig_dir, name)) && !exists("es_overwrite")) {
    cat("Exists, not overwriting:", name, "\n")
  } else save_fig(p, name)
}

for (e in names(events)) {
  ev <- events[[e]]
  g <- panel[[ev$group_col]]
  d <- panel[!is.na(g) & g %in% c(0L, 1L) & panel$date >= as.Date("2010-01-01") &
               panel$date <= if (e == "repeal") as.Date("2100-01-01") else ev$end_date, ]
  d$treated <- as.integer(d[[ev$group_col]] == 1L)
  d$grp <- factor(ifelse(d$treated == 1, "Treated", "Control"), c("Treated", "Control"))
  d$event_time <- event_time(d$date, ev$event_date, ev$unit, c(-Inf, Inf))
  d$qtr <- as.Date(paste0(d$year, "-", 3 * ((d$month - 1) %/% 3) + 1, "-01"))
  cat("\n", e, ": ", nrow(d), " ZCTA-days; ", n_distinct(d$zcta5[d$treated == 1]), " treated / ",
      n_distinct(d$zcta5[d$treated == 0]), " control ZCTAs\n", sep = "")

  for (o in es_outcomes) {
    x <- d[!is.na(d[[o]]), ]
    x$y <- x[[o]]

    # (1) quarterly mean per ZCTA-day, indexed to the reference period (= 100)
    ref <- x %>% filter(event_time == es_ref) %>% group_by(grp) %>% summarise(ref = mean(y), .groups = "drop")
    q <- x %>% group_by(grp, qtr) %>% summarise(m = mean(y), .groups = "drop") %>% left_join(ref, by = "grp") %>%
      mutate(index = 100 * m / ref)
    p1 <- ggplot(q, aes(qtr, index, colour = grp)) +
      geom_hline(yintercept = 100, colour = "grey60") +
      geom_vline(xintercept = ev$event_date, colour = "red", linetype = "dashed") +
      geom_line(linewidth = 0.6) +
      scale_colour_manual(values = c(Treated = "#1b6ca8", Control = "grey40"), name = NULL) +
      labs(title = paste0(ev$label, ": ", o, ", raw trend"),
           subtitle = sprintf("Mean bills per ZCTA-day by quarter, %s = 100 (event-time %d). %d treated / %d control ZCTAs.",
                              ifelse(ev$unit == "year", "reference year", "reference quarter"), es_ref,
                              n_distinct(x$zcta5[x$treated == 1]), n_distinct(x$zcta5[x$treated == 0])),
           x = paste0("Quarter (dashed line: ", ev$label, ", ", format(ev$event_date), ")"),
           y = paste0(outcome_labels[[o]], " (index)")) +
      theme_rd() + theme(plot.subtitle = element_text(size = 8))
    save_unless_exists(p1, paste0("es_raw_", e, "_", o, ".png"))

    # (2) treated-minus-control gap in mean bills per ZCTA-day, hot vs non-hot days, by year
    gap <- x %>% mutate(day_type = ifelse(hot == 1, "Hot days (heat index >= 95 F)", "Other days")) %>%
      group_by(year, day_type, grp) %>% summarise(m = mean(y), .groups = "drop") %>%
      tidyr::pivot_wider(names_from = grp, values_from = m) %>% mutate(gap = Treated - Control)
    p2 <- ggplot(gap, aes(year, gap, colour = day_type)) +
      geom_hline(yintercept = 0, colour = "grey60") +
      geom_vline(xintercept = as.numeric(format(ev$event_date, "%Y")) + (as.numeric(format(ev$event_date, "%j")) - 1) / 365,
                 colour = "red", linetype = "dashed") +
      geom_line(linewidth = 0.6) + geom_point(size = 1.4) +
      scale_colour_manual(values = c("Hot days (heat index >= 95 F)" = "#c0392b", "Other days" = "grey40"), name = NULL) +
      labs(title = paste0(ev$label, ": ", o, ", treated minus control by day type"),
           subtitle = "Gap in mean bills per ZCTA-day, treated minus control (level differences reflect ZCTA size).",
           x = paste0("Year (dashed line: ", format(ev$event_date), ")"),
           y = paste0(outcome_labels[[o]], ": treated - control")) +
      theme_rd() + theme(plot.subtitle = element_text(size = 8))
    save_unless_exists(p2, paste0("es_raw_hotgap_", e, "_", o, ".png"))
    cat(sprintf("  %s: raw figures done\n", o))
  }
}
stop_log()
cat("Done: es_raw_trends.R\n")
