# Data inventory

What is in the shared Box folder `Death star/Data/`, where it came from, and
which script makes it. Data never goes in git — only this description does.
`DeathStar/utils/sync_to_box.ps1` copies this file to Box alongside the data.

**Rules**
- Never edit a file in Box by hand. Change the script, rebuild, re-upload.
- Keep file names stable when you replace a file, and log it in the change
  log at the bottom (one line).
- Files in `Raw/` are never modified or deleted.

Paths below are relative to the folder named by each key in your
`config/paths.yaml` (`raw_dir`, `intermediate_dir`, `clean_dir`).

---

## Raw (`raw_dir` → Box `Data/Raw`)

| Path | Source | Notes |
|---|---|---|
| `DeathStar health data/` | Texas Dept. of Insurance (TDI) workers' comp medical billing: SV1 professional and SV2 institutional, header and detail files, 2010–2026 | **Confidential — data use agreement.** Detail files have no geography; join to headers on Bill ID. |
| `bls_data/` | BLS Quarterly Census of Employment & Wages, all counties | |
| `commuting-zones-2020.csv` | USDA ERS 2020 commuting zones (county → CZ) | |
| `admin_boundaries/cb_2024_us_county_500k/` | Census cartographic boundary counties, 2024 | |
| `txdot/<receipt date>/` | TxDOT DWR workbooks (contract labor, locations, entries), 2010 on. **Not yet in `raw_dir`** -- to be copied by the user; read by `build/txdot_convert.R` (not yet written) | The July 2026 entries file was incomplete; the September 2026 re-request replaces it |
| `ordinances/Anti-deathstar_ordinances.xlsx` | Hand-built table of the Austin, Dallas and San Antonio ordinances (dates, scope, text, sources). In `raw_dir` since 2026-10-27; read by `analysis/es_config.R` (`load_ordinance_dates()`) | Source for exact ordinance dates (Excel serials; Dallas effective date is text) |
| `icd9 and icd10/` | CMS ICD-9 (2015) and ICD-10-CM (FY24) code descriptions | |
| `admin_boundaries/ZIP_COUNTY_032020.xlsx` | HUD USPS ZIP–county crosswalk, Q1 2020 | **Missing on Z: drive** — needed by `build/claimsdata.r` |

PRISM daily rasters (`prism_raw_dir`, `prism800_dir`) are not in Box: they are
tens of thousands of small files and can be re-downloaded by
`prism/01_download_prism.R` and `prism/10_download_clip_prism800.py`.

## Clean (`clean_dir` → Box `Data/Clean`)

Large CSVs that have a `.parquet` twin are not uploaded to Box by default
(read the parquet). Every script that writes one of these files is in
`DeathStar/prism/` unless noted.

| File | Grain | Made by |
|---|---|---|
| `tx_county_daily_weather.parquet` | 254 TX counties × day, 2010–2026 | `04b_build_county_panel.py` |
| `tx_cz_daily_weather.parquet` | 49 TX commuting zones × day (area-weighted from county panel) | `04c_build_cz_panel.py` |
| `tx_zcta_daily_weather.parquet` | TX ZCTA × day | `13_build_zcta_panel.py` |
| `tx_zcta_daily_panel.parquet` | ZCTA × day: TDI visit counts + weather (+ city flags) | `16_build_zcta_health_panel.py`, city flags by `34_join_city_indicators.py` |
| `tx_cz_daily_panel.parquet` | CZ × day: TDI visit counts + weather (+ city flags) | `18_build_cz_health_panel.py`, city flags by `34_join_city_indicators.py` |
| `tx_zcta_daily_panel_data_dictionary.txt`, `tx_cz_daily_panel_data_dictionary.txt` | Column definitions for the two health panels | |
| `county_meta.csv` | County crosswalk / metadata (254 rows) | `02b_get_counties.py` |
| `cz_meta.csv` | CZ metadata (49 rows) | `04c_build_cz_panel.py` |
| `zcta_meta.csv` | ZCTA metadata | `11_get_zctas.py` |
| `city_meta.csv` | Ordinance cities and boundary vintages | `30_get_city_boundaries.py` |
| `city_cz_xwalk.csv`, `city_zcta_xwalk.csv` | City ↔ CZ / ZCTA overlap crosswalks | `31_assign_city_geographies.py` |
| `city_cz_indicator.parquet`, `city_zcta_indicator.parquet` | City-membership indicators by geography × day | `33_build_city_indicators.py` |

## Intermediate (`intermediate_dir` → Box `Data/Intermediate`, optional)

Reproducible from scripts; upload only what a teammate needs. Notable files:

| Path | Made by |
|---|---|
| `claimsclean.parquet` | `build/claimsdata.r` |
| `health_visits/visit_counts_long.parquet` | `prism/15_aggregate_health_visits.py` (reads the full TDI files) |
| `tx_cz_daily_panel_hi.parquet`, `tx_cz_daily_panel_hi.dta` | CZ panel plus Fahrenheit temps, NWS heat index and day of week (`.dta` keeps Stata variable labels) | `build/add_heat_index_cz.R` |
| `es_zcta_panel.parquet` | ZCTA x day estimation panel for the ordinance event studies: heat index, hot-day and tmax-bin variables, treated / control / dropped group codes per event (about 10M rows, 200 MB) | `build/build_es_panel.R` |
| `did_zcta_panel.parquet` | ZCTA x day panel for the Dallas-ordinance and HB 2127 repeal DiD / event studies: institutional bill counts, fixed CZ per design, temperature bins, treated / control group codes with and without suburbs (about 11.5M rows, 130 MB) | `build/build_did_panel.R` |
| `logs/` | Text logs of the RD analysis scripts and package versions | `analysis/*.R`, `figures/*.R` |
| `cz_shapefiles/`, `county_shapefiles/`, `zcta_shapefiles/`, `city_shapefiles/` | `02`, `02b`, `11`, `30` |

---

## Change log

Newest first. One line per upload: date, file(s), what changed, who.

| Date | File(s) | Change | Who |
|---|---|---|---|
| 2026-12-08 | `did_zcta_panel.parquet` (intermediate) | New: ZCTA estimation panel for the DiD / monthly event studies of the Dallas ordinance and the repeal | EK |
| 2026-10-27 | `es_zcta_panel.parquet` (intermediate) | New: ZCTA estimation panel for the ordinance event studies | EK |
| 2026-10-27 | `raw_dir/ordinances/Anti-deathstar_ordinances.xlsx` | Copied into `raw_dir` by EK; now read by the event-study code | EK |
| 2026-10-26 | `tx_cz_daily_panel_hi.{parquet,dta}` (intermediate) | New: heat index added to the CZ panel (R port of the co-authors' 0a.do) | EK |
| 2026-10-06 | — | Inventory created | EK |
