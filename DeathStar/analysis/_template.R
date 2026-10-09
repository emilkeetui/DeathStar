# ============================================================
# Script: _template.R
# Purpose: Starter script — copy it, rename it, and replace the example
#          analysis with your own. Shows how to read shared data, and how to
#          write a figure and a table that Overleaf picks up automatically.
# Inputs:  clean_dir/tx_cz_daily_panel.parquet
# Outputs: output/figures/template_example.png
#          output/tables/template_example.tex
# Author: EK  Date: 2026-10-09
# ============================================================
#
# How to use:
#   1. Open DeathStar.Rproj in RStudio (the working directory is then the repo
#      root, which the source() line below relies on).
#   2. Copy this file in the same folder, e.g. analysis/event_study_cz.R.
#   3. Update the header block above, and change the two output file names
#      below ("template_example" is never committed — it's in .gitignore).
#   4. Never type a drive letter or a C:/Users/... path. Use paths$... only.

# Load this person's data folders (Box Drive, or config/paths.yaml if present).
# Keep this line first, before any library() calls.
source("DeathStar/utils/project_paths.R")

library(arrow)
library(dplyr)
library(ggplot2)
library(tinytable)

# ── 0. Paths ──────────────────────────────────────────────────────────────────
# Inputs come from paths$clean_dir (shared data in Box).
# Outputs go to paths$output_dir (this repo's output/ folder, read by Overleaf).

panel_in   <- file.path(paths$clean_dir, "tx_cz_daily_panel.parquet")
figure_out <- file.path(paths$output_dir, "figures", "template_example.png")
table_out  <- file.path(paths$output_dir, "tables",  "template_example.tex")

# ── 1. Read data ──────────────────────────────────────────────────────────────
# Column definitions: tx_cz_daily_panel_data_dictionary.txt in clean_dir.

panel <- read_parquet(
  panel_in,
  col_select = c(cz_id, date, tmax, visits_inst_home, inst_covered)
)

# ── 2. Analysis (example: visits by daily max temperature) ───────────────────

by_temp <- panel %>%
  filter(inst_covered) %>%
  mutate(
    tmax_f   = tmax * 9 / 5 + 32,
    tmax_bin = cut(tmax_f, breaks = c(-Inf, seq(50, 100, 10), Inf), right = FALSE)
  ) %>%
  group_by(tmax_bin) %>%
  summarise(
    n_cz_days   = n(),
    mean_visits = mean(visits_inst_home, na.rm = TRUE),
    .groups = "drop"
  )

# ── 3. Figure → output/figures/ ───────────────────────────────────────────────
# In Overleaf: \includegraphics[width=\linewidth]{template_example.png}

fig <- ggplot(by_temp, aes(x = tmax_bin, y = mean_visits)) +
  geom_col() +
  labs(x = "Daily max temperature (°F)",
       y = "Institutional visits per CZ-day") +
  theme_minimal()

ggsave(figure_out, fig, width = 6, height = 4, dpi = 300)

# ── 4. Table → output/tables/ ─────────────────────────────────────────────────
# In Overleaf: \input{template_example}

by_temp %>%
  mutate(tmax_bin = as.character(tmax_bin)) %>%
  rename(`Max temp (F)`  = tmax_bin,
         `CZ-days`       = n_cz_days,
         `Mean visits`   = mean_visits) %>%
  tt(digits = 3) %>%
  save_tt(table_out, overwrite = TRUE)

cat("Wrote", figure_out, "and", table_out, "\n")
