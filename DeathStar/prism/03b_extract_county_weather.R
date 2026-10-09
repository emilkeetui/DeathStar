# ============================================================
# Script: 03b_extract_county_weather.R
# Purpose: Extract area-weighted mean weather values from PRISM
#          daily rasters for each Texas county polygon.
# Inputs:  prism_raw/ (BIL rasters), intermediate_data/county_shapefiles/tx_counties_2024.gpkg
# Outputs: intermediate_data/extracted_county/{var}_{year}.csv
# Author: EK  Date: 2026-08-07
#
# Strategy: identical to 03_extract_cz_weather.R but keyed on
# county (fips) polygons instead of CZ polygons. Stack a full
# year of rasters per variable into a SpatRaster, crop once to
# Texas, then call exact_extract once. This amortizes per-call
# overhead (CRS transform, spatial index build) across all days.
#
# Memory: ~120 MB per variable-year (TX-cropped float32 stack).
# ============================================================

# Locate the repo root and load this person's data paths (config/paths.yaml)
.root <- normalizePath(getwd(), "/")
while (!file.exists(file.path(.root, "config/paths_template.yaml")) &&
       dirname(.root) != .root) .root <- dirname(.root)
source(file.path(.root, "DeathStar/utils/project_paths.R"))
suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(exactextractr)
  library(dplyr)
  library(lubridate)
  library(yaml)
  library(glue)
  library(purrr)
  library(fs)
  library(readr)
  library(tidyr)
})

# ── 0. Configuration ───────────────────────────────────────
cfg           <- load_config()
PRISM_DIR     <- cfg$prism$data_dir
VARIABLES     <- cfg$prism$variables
START_DATE    <- as.Date(cfg$prism$start_date)
END_DATE      <- as.Date(cfg$prism$end_date)
SHP_PATH      <- file.path(cfg$counties$shp_dir,
                           "tx_counties_2024.gpkg")
EXTRACTED_DIR <- cfg$output$extracted_county_dir

fs::dir_create(EXTRACTED_DIR, recurse = TRUE)

cat(glue("
╔══════════════════════════════════════════════════════╗
║  Step 3b: Zonal Extraction — PRISM -> County Polygons ║
╚══════════════════════════════════════════════════════╝
  Variables : {paste(VARIABLES, collapse=', ')}
  Date range: {START_DATE} -> {END_DATE}
  PRISM dir : {PRISM_DIR}
  Shapefile : {SHP_PATH}
  Output dir: {EXTRACTED_DIR}
\n"))

# ── 1. Load Texas county shapefile ─────────────────────────
if (!file.exists(SHP_PATH)) {
  stop(glue("Shapefile not found: {SHP_PATH}\nRun 02b_get_counties.py first."))
}

county_sf <- sf::st_read(SHP_PATH, quiet = TRUE) |> sf::st_transform(4326)
cat(glue("  Loaded {nrow(county_sf)} Texas counties.\n\n"))

if (nrow(county_sf) != 254) {
  stop(glue("Expected 254 Texas counties, found {nrow(county_sf)}. Aborting (§1 tripwire)."))
}

# Pre-compute TX bounding box for cropping (used every year)
tx_bbox <- sf::st_bbox(county_sf)
tx_ext  <- terra::ext(tx_bbox[["xmin"]], tx_bbox[["xmax"]],
                      tx_bbox[["ymin"]], tx_bbox[["ymax"]])

# ── 2. Scan prism_raw for available raster files ───────────
# Handles two naming conventions:
#   Pre-downloaded: prism_{var}_us_25m_{YYYYMMDD}/
#   prism-package:  PRISM_{var}_stable_4kmD2_{YYYYMMDD}_bil/
get_prism_files <- function(var) {
  pattern  <- paste0("(?i)(PRISM|prism)_", var, "_.+_(\\d{8})")
  all_dirs <- fs::dir_ls(PRISM_DIR, type = "directory")
  matched  <- all_dirs[grepl(pattern, basename(all_dirs), perl = TRUE)]

  if (length(matched) == 0) {
    warning(glue("No folders found for variable '{var}' in {PRISM_DIR}"))
    return(tibble(date = as.Date(character()), bil_path = character()))
  }

  folder_names <- basename(matched)
  date_str     <- regmatches(folder_names, regexpr("\\d{8}", folder_names))
  dates        <- as.Date(date_str, format = "%Y%m%d")
  bil_paths    <- file.path(matched, paste0(folder_names, ".bil"))

  tibble(date = dates, bil_path = bil_paths) |>
    filter(date >= START_DATE, date <= END_DATE, file.exists(bil_path)) |>
    arrange(date)
}

# ── 3. Extract one variable × one year (stacked) ──────────
# Loads all daily BIL files for the year as a SpatRaster stack,
# crops once to TX, then calls exact_extract once for all days.
# Returns a tidy data frame: fips | date | <var>
extract_year <- function(var, yr, file_tbl, county_nad83, tx_ext, out_dir) {
  out_file <- file.path(out_dir, glue("{var}_{yr}.csv"))

  if (file.exists(out_file)) {
    cat(glue("    [{var}] {yr}: already done. Skipping.\n"))
    return(invisible(NULL))
  }

  yr_files <- file_tbl |> filter(year(date) == yr)

  if (nrow(yr_files) == 0) {
    cat(glue("    [{var}] {yr}: no files. Skipping.\n"))
    return(invisible(NULL))
  }

  cat(glue("    [{var}] {yr}: stacking {nrow(yr_files)} rasters..."))

  tryCatch({
    # Stack all daily rasters for this year into a single SpatRaster
    # terra reads BIL files lazily — minimal memory until crop/extract
    r_stack <- terra::rast(yr_files$bil_path)

    # Name layers as date strings — exact_extract uses layer names as column
    # names, so this lets us recover the date directly after pivot_longer
    names(r_stack) <- as.character(yr_files$date)

    # Crop entire stack to Texas in one pass
    r_tx <- terra::crop(r_stack, tx_ext)

    # exact_extract returns a data frame: nrow = n_counties, cols = mean.<date>
    vals <- exactextractr::exact_extract(
      x        = r_tx,
      y        = county_nad83,
      fun      = "mean",
      progress = FALSE
    )

    # Reshape to long: fips | date | <var>
    result <- vals |>
      as.data.frame() |>
      mutate(fips = county_nad83$fips) |>
      tidyr::pivot_longer(
        cols      = -fips,
        names_to  = "date",
        values_to = var
      ) |>
      mutate(date = as.Date(sub("^mean\\.", "", date))) |>
      select(fips, date, !!var) |>
      arrange(fips, date)

    readr::write_csv(result, out_file)
    cat(glue(" {nrow(result)} rows -> {basename(out_file)}\n"))
    invisible(result)

  }, error = function(e) {
    cat(glue(" ERROR: {conditionMessage(e)}\n"))
  })
}

# ── 4. Pre-transform county polygons to raster CRS (once) ─
# All PRISM rasters use NAD83 geographic CRS. Transform county
# polygons once here rather than inside the extraction loop.
cat("  Pre-transforming county polygons to NAD83...\n")
# Read CRS from any raster file
sample_bil <- fs::dir_ls(PRISM_DIR, type = "directory")[1] |>
  (\(d) file.path(d, paste0(basename(d), ".bil")))()
r_sample     <- terra::rast(sample_bil)
raster_crs   <- terra::crs(r_sample)
county_nad83 <- sf::st_transform(county_sf, crs = raster_crs)
rm(r_sample)

# ── 5. Main extraction loop ────────────────────────────────
years <- seq(year(START_DATE), year(END_DATE))

for (var in VARIABLES) {
  cat(glue("\n>> Variable: {var}\n"))

  file_tbl <- get_prism_files(var)
  cat(glue("   Found {nrow(file_tbl)} raster files\n"))

  if (nrow(file_tbl) == 0) next

  for (yr in years) {
    extract_year(var, yr, file_tbl, county_nad83, tx_ext, EXTRACTED_DIR)
  }
}

# ── 6. Summary ─────────────────────────────────────────────
cat("\n=== Extraction Summary ===\n")
all_csv <- fs::dir_ls(EXTRACTED_DIR, glob = "*.csv")
for (var in VARIABLES) {
  var_csvs <- all_csv[grepl(glue("/{var}_[0-9]{{4}}\\.csv$"), all_csv)]
  cat(glue("  {var}: {length(var_csvs)}/{length(years)} years complete\n"))
}
cat("\nDone. Proceed to 04b_build_county_panel.py\n")
