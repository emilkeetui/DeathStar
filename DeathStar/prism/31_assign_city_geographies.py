"""
31_assign_city_geographies.py
===========================================================
Step 31: Assign commuting zones and ZCTAs to each city analysis-
year (2010-2026) by areal intersection with the city boundaries
built in step 30, using intersection area > 0 as the inclusion
rule (plan §6).

One shared overlay routine drives both crosswalks so they cannot
drift apart (plan §6.1). 2026 does not get its own boundary vintage
(TIGER2026 isn't published) — it reuses the 2025 polygon, flagged
carried_forward=True (plan §5.3).

CZ crosswalk: expected degenerate (plan §1.5) — each city lies
entirely inside exactly one CZ in both eras, so this must produce
exactly one CZ per city-year with pct_of_city_area > 99.9. Any
other outcome means the CRS handling or CZ layer is broken; the
script stops rather than emitting a bad crosswalk.

ZCTA crosswalk: era-matched (plan §6.3) — a city-year's boundary is
only overlaid against the ZCTA delineation that existed in that
year (zcta510 for 2010-2019, zcta520 for 2020-2026). The >0 rule
admits ~40 m^2 slivers (plan §1.6); both intersection-area shares
are stored so a stricter threshold can be applied later without
re-running, and per-city-year sliver-band counts are written to
overlap_diagnostics.csv so the choice stays visible (plan §6.4).

Inputs:  config.yaml (cities, output_cities, zcta blocks)
         intermediate_data/city_shapefiles/tx_city_boundaries.gpkg
         intermediate_data/cz_shapefiles/tx_commuting_zones_2020.gpkg
         intermediate_data/zcta_shapefiles/tx_zcta510.gpkg, tx_zcta520.gpkg
Outputs: clean_data/city_cz_xwalk.csv
         clean_data/city_zcta_xwalk.csv
         intermediate_data/city_shapefiles/overlap_diagnostics.csv
Author: EK  Date: 2026-08-28
===========================================================
"""

import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import geopandas as gpd
import yaml

# ── 0. Config ─────────────────────────────────────────────
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

C = cfg["cities"]
AREA_CRS = C["area_crs"]
END_YEAR = C["end_year"]                    # 2025 — last real vintage
CARRY_FORWARD_TO = C["carry_forward_to"]     # 2026
START_YEAR = C["start_year"]                 # 2010
MIN_M2 = C["min_intersection_m2"]

CITY_GPKG = Path(cfg["output_cities"]["city_boundaries_gpkg"])
CZ_GPKG   = Path(cfg["commuting_zones"]["shp_dir"]) / "tx_commuting_zones_2020.gpkg"
ZCTA_SHP_DIR = Path(cfg["zcta"]["shp_dir"])
ERAS = cfg["zcta"]["eras"]                   # [{name, start, end, ...}, ...]

OUT_CZ_XWALK   = Path(cfg["output_cities"]["city_cz_xwalk_csv"])
OUT_ZCTA_XWALK = Path(cfg["output_cities"]["city_zcta_xwalk_csv"])
OUT_DIAG       = Path(cfg["output_cities"]["overlap_report_csv"])

LOG_DIR = Path("logs")
LOG_DIR.mkdir(parents=True, exist_ok=True)
OUT_DIAG.parent.mkdir(parents=True, exist_ok=True)

_LOG_FH = None


def log(msg=""):
    line = f"[{time.strftime('%H:%M:%S')}] {msg}" if msg else ""
    print(line, flush=True)
    if _LOG_FH is not None:
        _LOG_FH.write(line + "\n")
        _LOG_FH.flush()


def stop(msg):
    log(f"\n*** STOP: {msg} ***")
    sys.exit(1)


def overlap(city_gdf, unit_gdf, min_m2):
    """Areal intersection of city-years with a unit layer (plan §6.1).
    Both inputs must already be in EPSG:3083 with area_m2 columns."""
    ov = gpd.overlay(city_gdf, unit_gdf, how="intersection", keep_geom_type=True)
    ov["int_area_m2"] = ov.geometry.area
    ov = ov[ov["int_area_m2"] > min_m2].copy()
    ov["int_area_km2"]     = ov["int_area_m2"] / 1e6
    ov["pct_of_city_area"] = 100 * ov["int_area_m2"] / ov["city_area_m2"]
    ov["pct_of_unit_area"] = 100 * ov["int_area_m2"] / ov["unit_area_m2"]
    ov["in_city"] = True
    return ov


print("=" * 55)
print("  Step 31: Assign CZ / ZCTA to City Analysis-Years")
print("=" * 55)

log_path = LOG_DIR / f"step31_{time.strftime('%Y%m%d_%H%M%S')}.log"
_LOG_FH = open(log_path, "w", encoding="utf-8")

log("=" * 55)
log("  Step 31: Assign CZ / ZCTA to City Analysis-Years")
log("=" * 55)

for p in (OUT_CZ_XWALK, OUT_ZCTA_XWALK):
    if p.exists():
        stop(f"Output already exists ({p}). Per .claude/CLAUDE.md, "
             "do not overwrite without confirming with the user.")

# ── 1. Load city boundaries, build 51 city analysis-years ──
if not CITY_GPKG.exists():
    stop(f"{CITY_GPKG} not found. Run 30_get_city_boundaries.py first.")

cities = gpd.read_file(CITY_GPKG).to_crs(AREA_CRS)
cities["city_geoid"] = cities["city_geoid"].astype(str)
log(f"\n  Loaded {len(cities)} city-vintage rows from {CITY_GPKG}")

vintage_for = lambda y: min(y, END_YEAR)   # 2026 -> 2025 (plan §5.3)

rows = []
for analysis_year in range(START_YEAR, CARRY_FORWARD_TO + 1):
    vy = vintage_for(analysis_year)
    sub = cities[cities["vintage_year"] == vy].copy()
    if len(sub) != 3:
        stop(f"Analysis year {analysis_year} maps to vintage {vy}, "
             f"which has {len(sub)} city rows in the gpkg (expected 3).")
    sub["analysis_year"] = analysis_year
    sub["carried_forward"] = analysis_year != vy
    rows.append(sub)

city_years = gpd.GeoDataFrame(pd.concat(rows, ignore_index=True), crs=cities.crs)
city_years["city_area_m2"] = city_years.geometry.area
city_years = city_years[["city_geoid", "city_name", "analysis_year", "vintage_year",
                          "carried_forward", "city_area_m2", "geometry"]]
log(f"  Built {len(city_years)} city analysis-years "
    f"(expected {3 * (CARRY_FORWARD_TO - START_YEAR + 1)})")

# ── 2. CZ crosswalk (plan §6.2) ─────────────────────────────
log("\n>> CZ crosswalk")
if not CZ_GPKG.exists():
    stop(f"{CZ_GPKG} not found.")

cz = gpd.read_file(CZ_GPKG).to_crs(AREA_CRS)
cz = cz.rename(columns={"CZName": "cz_name"})   # plan §1.4 gotcha 1
cz["cz_id"] = cz["cz_id"].astype(str)
cz["unit_area_m2"] = cz.geometry.area
cz = cz[["cz_id", "cz_name", "unit_area_m2", "geometry"]]

cz_ov = overlap(city_years, cz, MIN_M2)

# Degeneracy check (plan §1.5 / §6.2) — stop rather than emit a bad crosswalk
n_per_city_year = cz_ov.groupby(["city_geoid", "analysis_year"]).size()
if (n_per_city_year != 1).any():
    bad = n_per_city_year[n_per_city_year != 1]
    stop(f"Expected exactly 1 CZ per city analysis-year; found:\n{bad}")
low_pct = cz_ov[cz_ov["pct_of_city_area"] < 99.9]
if not low_pct.empty:
    stop(f"Expected pct_of_city_area > 99.9 on every CZ-crosswalk row; "
         f"{len(low_pct)} rows below threshold:\n"
         f"{low_pct[['city_name', 'analysis_year', 'cz_id', 'pct_of_city_area']]}")

cz_ov["city_area_km2"] = cz_ov["city_area_m2"] / 1e6
cz_ov["unit_area_km2"] = cz_ov["unit_area_m2"] / 1e6
cz_ov["cz_id"] = cz_ov["cz_id"].astype(str)

CZ_COLS = ["city_geoid", "city_name", "analysis_year", "vintage_year", "carried_forward",
           "cz_id", "cz_name", "int_area_km2", "city_area_km2", "unit_area_km2",
           "pct_of_city_area", "pct_of_unit_area", "in_city"]
cz_out = cz_ov[CZ_COLS].sort_values(
    ["city_geoid", "analysis_year", "pct_of_unit_area"], ascending=[True, True, False]
).reset_index(drop=True)

for city in cz_out["city_name"].unique():
    ids = cz_out.loc[cz_out["city_name"] == city, "cz_id"].unique()
    log(f"  {city:15s} cz_id constant across years: {list(ids)}")

cz_out.to_csv(OUT_CZ_XWALK, index=False)
log(f"  Saved: {OUT_CZ_XWALK} ({len(cz_out)} rows)")

# ── 3. ZCTA crosswalk — era-matched (plan §6.3) ─────────────
log("\n>> ZCTA crosswalk")
era_for = lambda y: "zcta510" if y <= 2019 else "zcta520"
city_years["zcta_era"] = city_years["analysis_year"].apply(era_for)

zcta_ov_parts = []
for era in ERAS:
    era_name = era["name"]
    era_gpkg = ZCTA_SHP_DIR / f"tx_{era_name}.gpkg"
    years_in_era = sorted(city_years.loc[city_years["zcta_era"] == era_name,
                                          "analysis_year"].unique())
    if not years_in_era:
        continue
    if not era_gpkg.exists():
        stop(f"{era_gpkg} not found.")

    log(f"  Era {era_name}: analysis years {years_in_era[0]}-{years_in_era[-1]}")
    zcta = gpd.read_file(era_gpkg).to_crs(AREA_CRS)
    zcta["zcta5"] = zcta["zcta5"].astype(str)
    zcta["unit_area_m2"] = zcta.geometry.area
    zcta = zcta[["zcta5", "zcta_vintage", "unit_area_m2", "geometry"]]

    city_sub = city_years[city_years["zcta_era"] == era_name].drop(columns=["zcta_era"])
    ov = overlap(city_sub, zcta, MIN_M2)
    zcta_ov_parts.append(ov)

zcta_ov = pd.concat(zcta_ov_parts, ignore_index=True)
zcta_ov["city_area_km2"] = zcta_ov["city_area_m2"] / 1e6
zcta_ov["unit_area_km2"] = zcta_ov["unit_area_m2"] / 1e6
zcta_ov["zcta5"] = zcta_ov["zcta5"].astype(str)
zcta_ov["city_geoid"] = zcta_ov["city_geoid"].astype(str)

ZCTA_COLS = ["city_geoid", "city_name", "analysis_year", "vintage_year", "carried_forward",
             "zcta5", "zcta_vintage", "int_area_km2", "city_area_km2", "unit_area_km2",
             "pct_of_city_area", "pct_of_unit_area", "in_city"]
zcta_out = zcta_ov[ZCTA_COLS].sort_values(
    ["city_geoid", "analysis_year", "pct_of_unit_area"], ascending=[True, True, False]
).reset_index(drop=True)

# No-duplicates check before writing (plan §6.8 / §7 check 8)
dup_cz   = cz_out.duplicated(subset=["city_geoid", "analysis_year", "cz_id"]).any()
dup_zcta = zcta_out.duplicated(subset=["city_geoid", "analysis_year", "zcta5"]).any()
if dup_cz or dup_zcta:
    stop(f"Duplicate crosswalk keys found (cz dup={dup_cz}, zcta dup={dup_zcta}).")

zcta_out.to_csv(OUT_ZCTA_XWALK, index=False)
log(f"  Saved: {OUT_ZCTA_XWALK} ({len(zcta_out)} rows)")

# ── 4. Sliver diagnostics + overlap_diagnostics.csv (plan §6.4) ──
log("\n>> Sliver diagnostics")
BAND_EDGES = [0, 0.01, 0.1, 1, 5, 50, 100]
BAND_LABELS = ["(0,0.01%]", "(0.01%,0.1%]", "(0.1%,1%]", "(1%,5%]", "(5%,50%]", "(50%,100%]"]

diag_rows = []
for (geoid, name, ay), grp in zcta_out.groupby(["city_geoid", "city_name", "analysis_year"]):
    bands = pd.cut(grp["pct_of_unit_area"], bins=BAND_EDGES, labels=BAND_LABELS,
                    include_lowest=False, right=True)
    band_counts = bands.value_counts().reindex(BAND_LABELS, fill_value=0)

    n_zctas = len(grp)
    sum_int_km2 = grp["int_area_km2"].sum()
    city_km2 = grp["city_area_km2"].iloc[0]
    coverage = sum_int_km2 / city_km2 if city_km2 else np.nan

    small_bands_pct = 100 * (band_counts["(0,0.01%]"] + band_counts["(0.01%,0.1%]"]) / n_zctas
    if small_bands_pct > 15:
        log(f"  WARNING: {name} {ay} — {small_bands_pct:.1f}% of included ZCTAs are "
            f"slivers (<0.1% of the ZCTA's own area). Sliver share exceeds 15%.")

    row = {
        "city_geoid": geoid, "city_name": name, "analysis_year": ay,
        "n_zctas": n_zctas, "sum_int_area_km2": sum_int_km2,
        "city_area_km2": city_km2, "coverage_ratio": coverage,
    }
    for label in BAND_LABELS:
        row[f"n_pct_of_unit_{label}"] = int(band_counts[label])
    diag_rows.append(row)

diag = pd.DataFrame(diag_rows).sort_values(["city_geoid", "analysis_year"]).reset_index(drop=True)
diag.to_csv(OUT_DIAG, index=False)
log(f"  Saved: {OUT_DIAG} ({len(diag)} rows)")

log("\n" + "=" * 55)
log("  Summary")
log("=" * 55)
for city in zcta_out["city_name"].unique():
    sub_diag = diag[diag["city_name"] == city]
    log(f"  {city:15s} n_zctas 2010={sub_diag.iloc[0]['n_zctas']}  "
        f"{sub_diag.iloc[-1]['analysis_year']}={sub_diag.iloc[-1]['n_zctas']}  "
        f"coverage range {sub_diag['coverage_ratio'].min():.4f}-{sub_diag['coverage_ratio'].max():.4f}")

log("\nDone. Proceed to 32_validate_city_geographies.py")
_LOG_FH.close()
