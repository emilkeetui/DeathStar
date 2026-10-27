# ============================================================
# Script: run_san_antonio_rd.R
# Purpose: Run the San Antonio RD analysis end to end: heat index build, RD,
#          diff-in-disc and descriptives. Stops on the first error.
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
pk <- c("rdrobust", "rddensity", "lpdensity", "fixest", "haven")
writeLines(c(capture.output(sessionInfo()), "",
             paste(pk, vapply(pk, function(p) as.character(packageVersion(p)), ""))),
           file.path(log_dir, "run_san_antonio_rd_versions.txt"))

steps <- c("DeathStar/build/add_heat_index_cz.R",
           "DeathStar/analysis/rd_san_antonio.R",
           "DeathStar/analysis/rd_diff_in_disc_san_antonio.R",
           "DeathStar/figures/descriptives_san_antonio.R")

for (s in steps) {
  cat("\n>>> ", s, "\n", sep = "")
  source(s, local = new.env(), echo = FALSE)
}
cat("\nSan Antonio RD pipeline complete.\n")
