"""
30_get_city_boundaries.py
===========================================================
Step 30: Download annual Census TIGER/Line Place boundaries for
Austin, Dallas, and San Antonio (2010-2025) and normalize them to
one canonical schema, regardless of vintage-specific column names
(plan §1.2, §3.2, §5).

2010 uses a different URL path and a "10"-suffixed column schema
(GEOID10, NAME10, ...); 2011+ uses bare column names, and 2023+
adds a GEOIDFQ column that must NOT be picked up by a startswith
match (plan §1.2). Columns are selected explicitly per vintage.

TIGER2026 is not published (plan §1.1); this script writes only
2010-2025 vintages (48 rows = 3 cities x 16 years). The 2026
carry-forward is handled downstream in step 31, not here.

Inputs:  config.yaml (cities block)
Outputs: intermediate_data/city_shapefiles/tx_city_boundaries.gpkg
         clean_data/city_meta.csv
Author: EK  Date: 2026-08-28
===========================================================
"""

import sys
import time
from pathlib import Path

import requests
import pandas as pd
import geopandas as gpd
import yaml

# ── 0. Config ─────────────────────────────────────────────
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

C = cfg["cities"]
URL_TEMPLATE      = C["url_template"]
URL_TEMPLATE_2010 = C["url_template_2010"]
START_YEAR = C["start_year"]
END_YEAR   = C["end_year"]
AREA_CRS   = C["area_crs"]
TARGETS    = C["targets"]                        # [{geoid, city}, ...]
TARGET_GEOIDS = {t["geoid"] for t in TARGETS}
GEOID_TO_NAME = {t["geoid"]: t["city"] for t in TARGETS}

SHP_DIR   = Path(C["shp_dir"])
CACHE_DIR = Path(C["cache_dir"])

OUT_GPKG = Path(cfg["output_cities"]["city_boundaries_gpkg"])
OUT_META = Path(cfg["output_cities"]["city_meta_csv"])

LOG_DIR = Path("logs")
SHP_DIR.mkdir(parents=True, exist_ok=True)
CACHE_DIR.mkdir(parents=True, exist_ok=True)
OUT_META.parent.mkdir(parents=True, exist_ok=True)
LOG_DIR.mkdir(parents=True, exist_ok=True)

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


def download_zip(url: str, dest: Path):
    """Download url to dest (streaming, no manual unzip)."""
    log(f"    Downloading {url} ...")
    resp = requests.get(url, timeout=300)
    resp.raise_for_status()
    dest.write_bytes(resp.content)


def is_valid_cache(path: Path) -> bool:
    """Valid = openable by geopandas AND contains all three target GEOIDs
    (plan §5.1 — stub files have poisoned re-runs before, PLAN_zcta_panel §3.2)."""
    if not path.exists():
        return False
    try:
        gdf = gpd.read_file(f"zip://{path}")
    except Exception as e:
        log(f"    Cached file failed to open ({e}); will re-download.")
        return False
    id_col = None
    for cand in ("GEOID10", "GEOID"):
        if cand in gdf.columns:
            id_col = cand
            break
    if id_col is None:
        log("    Cached file has no GEOID column; will re-download.")
        return False
    found = set(gdf[id_col].astype(str))
    if not TARGET_GEOIDS.issubset(found):
        log("    Cached file missing target GEOIDs; will re-download.")
        return False
    return True


def normalize_vintage(gdf: gpd.GeoDataFrame, year: int) -> gpd.GeoDataFrame:
    """Rename this vintage's columns to the canonical schema (plan §3.2).
    Column selection is explicit — GEOIDFQ (2023+) starts with GEOID and
    would be picked up by a naive startswith match."""
    suffix = "10" if year == 2010 else ""
    ren = {
        f"GEOID{suffix}":   "city_geoid",
        f"NAME{suffix}":    "city_name",
        f"LSAD{suffix}":    "lsad",
        f"ALAND{suffix}":   "aland_m2",
        f"AWATER{suffix}":  "awater_m2",
    }
    missing = [c for c in ren if c not in gdf.columns]
    if missing:
        stop(f"[{year}] Expected columns not found: {missing}. "
             f"Available: {sorted(gdf.columns)}")
    gdf = gdf.rename(columns=ren)[list(ren.values()) + ["geometry"]]
    return gdf


print("=" * 55)
print("  Step 30: TIGER/Line City Boundaries (Austin/Dallas/San Antonio)")
print("=" * 55)

log_path = LOG_DIR / f"step30_{time.strftime('%Y%m%d_%H%M%S')}.log"
_LOG_FH = open(log_path, "w", encoding="utf-8")

log("=" * 55)
log("  Step 30: TIGER/Line City Boundaries (Austin/Dallas/San Antonio)")
log("=" * 55)

if OUT_GPKG.exists() or OUT_META.exists():
    stop(f"Output already exists ({OUT_GPKG} or {OUT_META}). "
         "Per .claude/CLAUDE.md, do not overwrite without confirming with the user.")

all_years = []

for year in range(START_YEAR, END_YEAR + 1):
    log(f"\n>> Year {year}")
    url = URL_TEMPLATE_2010 if year == 2010 else URL_TEMPLATE.format(year=year)
    cache_path = CACHE_DIR / f"tl_{year}_48_place.zip"

    if is_valid_cache(cache_path):
        log(f"    Using cached copy: {cache_path}")
    else:
        download_zip(url, cache_path)
        if not is_valid_cache(cache_path):
            stop(f"[{year}] Download from {url} did not pass the validity check "
                 "(openable + contains all 3 target GEOIDs).")
        time.sleep(1)

    gdf = gpd.read_file(f"zip://{cache_path}")
    log(f"    Read {len(gdf)} places, CRS={gdf.crs}")

    gdf = normalize_vintage(gdf, year)
    gdf["city_geoid"] = gdf["city_geoid"].astype(str)

    sub = gdf[gdf["city_geoid"].isin(TARGET_GEOIDS)].copy()
    if len(sub) != 3:
        stop(f"[{year}] Expected exactly 3 target cities, found {len(sub)} "
             f"(geoids found: {sorted(sub['city_geoid'])}). "
             "A missing city means a GEOID change or a bad download.")

    # Overwrite city_name from config — stable join key across vintages (plan §5.2.3)
    sub["city_name"] = sub["city_geoid"].map(GEOID_TO_NAME)

    # make_valid before any overlay-adjacent operation (plan §5.2.4)
    sub["geometry"] = sub.geometry.make_valid()

    # Dissolve by city_geoid — no-op for these cities, guarantees 1 row each (plan §5.2.5)
    sub = sub.dissolve(by="city_geoid", aggfunc="first").reset_index()

    # Area / n_parts / centroid in Texas Albers (plan §5.2.6)
    proj = sub.to_crs(AREA_CRS)
    sub["area_km2"] = proj.geometry.area / 1e6
    sub["n_parts"] = proj.geometry.apply(
        lambda g: len(g.geoms) if g.geom_type == "MultiPolygon" else 1
    )
    centroids_wgs84 = proj.geometry.centroid.to_crs("EPSG:4326")
    sub["centroid_lon"] = centroids_wgs84.x
    sub["centroid_lat"] = centroids_wgs84.y

    sub["vintage_year"] = year
    sub["aland_m2"] = sub["aland_m2"].astype("int64")
    sub["awater_m2"] = sub["awater_m2"].astype("int64")

    for _, row in sub.iterrows():
        log(f"    {row['city_name']:15s} area={row['area_km2']:.3f} km2  "
            f"n_parts={row['n_parts']}")

    all_years.append(sub)

# ── Concatenate, store in EPSG:4269 (matches ZCTA layers on disk) ──
COLS = ["city_geoid", "city_name", "vintage_year", "lsad", "aland_m2", "awater_m2",
        "area_km2", "n_parts", "centroid_lon", "centroid_lat", "geometry"]

all_cities = gpd.GeoDataFrame(
    pd.concat(all_years, ignore_index=True), crs=all_years[0].crs
)[COLS]
all_cities = all_cities.to_crs("EPSG:4269")

log(f"\n  Total rows: {len(all_cities)} (expected {3 * (END_YEAR - START_YEAR + 1)})")

all_cities.to_file(OUT_GPKG, driver="GPKG")
log(f"  Saved: {OUT_GPKG}")

meta = pd.DataFrame(all_cities.drop(columns="geometry"))
meta.to_csv(OUT_META, index=False)
log(f"  Saved: {OUT_META}")

log("\n" + "=" * 55)
log("  Summary")
log("=" * 55)
for city in meta["city_name"].unique():
    sub = meta[meta["city_name"] == city].sort_values("vintage_year")
    first_area, last_area = sub["area_km2"].iloc[0], sub["area_km2"].iloc[-1]
    pct_change = 100 * (last_area - first_area) / first_area
    log(f"  {city:15s} {sub['vintage_year'].min()}: {first_area:.3f} km2  ->  "
        f"{sub['vintage_year'].max()}: {last_area:.3f} km2  ({pct_change:+.2f}%)")

log("\nDone. Proceed to 31_assign_city_geographies.py")
_LOG_FH.close()
