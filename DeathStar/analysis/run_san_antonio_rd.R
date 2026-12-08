# ============================================================
# Script: run_san_antonio_rd.R
# Purpose: Run the analysis end to end: heat index build, San Antonio RD,
#          diff-in-disc and descriptives, then the ordinance event studies
#          (panel build, event studies, raw trends). Stops on the first error.
#          (The file keeps its original name so existing calls still work.)
# Inputs:  clean_dir/tx_cz_daily_panel.parquet
# Outputs: everything the four scripts below write, plus
#          intermediate_dir/logs/run_san_antonio_rd_versions.txt
# Author: EK  Date: 2026-10-26
# ============================================================
#
# Run from the repo root:  Rscript DeathStar/analysis/run_san_antonio_rd.R
# (To rebuild the heat index panel first: rebuild <- TRUE before sourcing.)

source("DeathStar/utils/project_paths.R")

# Record the R and package versions used, next to the other logs.
log_dir <- file.path(paths$intermediate_dir, "logs")
dir.create(log_dir, showWarnings = FALSE, recursive = TRUE)
pk <- c("rdrobust", "rddensity", "lpdensity", "fixest", "haven", "arrow", "dplyr", "readxl")
writeLines(c(capture.output(sessionInfo()), "",
             paste(pk, vapply(pk, function(p) as.character(packageVersion(p)), ""))),
           file.path(log_dir, "run_san_antonio_rd_versions.txt"))

steps <- c("DeathStar/build/add_heat_index_cz.R",
           "DeathStar/analysis/rd_san_antonio.R",
           "DeathStar/analysis/rd_diff_in_disc_san_antonio.R",
           "DeathStar/figures/descriptives_san_antonio.R",
           # ordinance event studies (need raw_dir/ordinances/ and the ZCTA panel
           # with the step-34 city indicators; the last two are slow, ~1 hour)
           "DeathStar/build/build_es_panel.R",
           "DeathStar/analysis/event_study_ordinances.R",
           "DeathStar/figures/es_raw_trends.R",
           # ZCTA DiD and monthly event studies: Dallas ordinance and the HB 2127
           # repeal (plan: analysis/PLAN_did_ordinances.md). The last step is
           # slow (randomization inference): see the benchmark in its header.
           "DeathStar/build/build_did_panel.R",
           "DeathStar/analysis/did_ordinances.R")

for (s in steps) {
  cat("\n>>> ", s, "\n", sep = "")
  source(s, local = new.env(), echo = FALSE)
}
cat("\nSan Antonio RD pipeline complete.\n")
