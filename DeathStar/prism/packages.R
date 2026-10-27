# environment/packages.R
# Install all required R packages for the TX CZ Weather workflow

cat("Installing R dependencies...\n")

# CRAN packages
cran_packages <- c(
  "prism",          # PRISM Climate Group API wrapper
  "terra",          # Modern raster handling (replaces raster pkg)
  "sf",             # Simple features / vector data
  "exactextractr",  # Fast, accurate zonal statistics
  "tidyverse",      # dplyr, tidyr, readr, purrr, ggplot2
  "lubridate",      # Date manipulation
  "yaml",           # Read config.yaml
  "glue",           # String interpolation
  "furrr",          # Parallel purrr (parallel extraction by year)
  "progressr",      # Progress bars
  "fs",             # File system operations
  "arrow",          # Parquet read/write (build/ and figures/ scripts)
  "readxl",         # Excel crosswalks (build/claimsdata.r)
  "tinytable",      # LaTeX tables (figures/ scripts)
  "haven",          # Stata .dta export (build/add_heat_index_cz.R)
  "fixest",         # Regressions, etable (analysis/)
  "openxlsx",       # xlsx summary tables (analysis/)
  "rdrobust",       # Regression discontinuity (analysis/rd_*.R)
  "rddensity",      # RD density tests
  "lpdensity"       # Local polynomial density (rddensity dependency)
)

install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    cat(sprintf("  Installed: %s\n", pkg))
  } else {
    cat(sprintf("  Already installed: %s\n", pkg))
  }
}

invisible(lapply(cran_packages, install_if_missing))
cat("\nAll R packages ready.\n")
