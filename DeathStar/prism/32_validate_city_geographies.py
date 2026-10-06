"""
32_validate_city_geographies.py
===========================================================
Step 32: Validate the city boundary file and the CZ/ZCTA
crosswalks built in steps 30-31. Mirrors 14_validate_zcta_panel.py's
check(name, condition, detail) idiom; exits non-zero on ANY failure
(plan §7).

Check 2 (area trajectory) is the single strongest signal for CRS
handling, the 2010 column-suffix rename, and make_valid() all having
behaved — per plan §7.2, if Austin 2010 is not 790.108 km2 this
script stops immediately rather than running the remaining checks
against boundaries that are already known to be wrong.

Inputs:  intermediate_data/city_shapefiles/tx_city_boundaries.gpkg
         clean_data/city_meta.csv, city_cz_xwalk.csv, city_zcta_xwalk.csv
         clean_data/zcta_meta.csv
Outputs: none (console report only)
Author: EK  Date: 2026-08-28
===========================================================
"""

import sys
import numpy as np
import pandas as pd
import geopandas as gpd
from pathlib import Path
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

CITY_GPKG   = Path(cfg["output_cities"]["city_boundaries_gpkg"])
CITY_META   = Path(cfg["output_cities"]["city_meta_csv"])
CZ_XWALK    = Path(cfg["output_cities"]["city_cz_xwalk_csv"])
ZCTA_XWALK  = Path(cfg["output_cities"]["city_zcta_xwalk_csv"])
ZCTA_META   = Path(cfg["output_zcta"]["zcta_meta_csv"])
TARGETS     = cfg["cities"]["targets"]

TARGET_GEOIDS = {t["geoid"] for t in TARGETS}
GEOID_TO_NAME = {t["geoid"]: t["city"] for t in TARGETS}
NAME_TO_GEOID = {v: k for k, v in GEOID_TO_NAME.items()}

# plan §1.3 — measured area (km2), EPSG:3083, 8 sampled vintages
EXPECTED_AREA = {
    2010: {"Austin": 790.108, "Dallas": 999.334, "San Antonio": 1208.780},
    2012: {"Austin": 790.113, "Dallas": 999.350, "San Antonio": 1208.778},
    2015: {"Austin": 827.504, "Dallas": 997.852, "San Antonio": 1208.777},
    2016: {"Austin": 827.513, "Dallas": 996.578, "San Antonio": 1208.777},
    2017: {"Austin": 847.942, "Dallas": 996.667, "San Antonio": 1208.718},
    2020: {"Austin": 845.658, "Dallas": 993.105, "San Antonio": 1306.982},
    2023: {"Austin": 862.305, "Dallas": 993.652, "San Antonio": 1307.203},
    2025: {"Austin": 858.762, "Dallas": 993.652, "San Antonio": 1307.203},
}
EXPECTED_CZ = {"Austin": "482", "Dallas": "423", "San Antonio": "480"}

failures = []


def check(name: str, condition: bool, detail: str = ""):
    status = "PASS" if condition else "FAIL"
    print(f"  [{status}] {name}" + (f" — {detail}" if detail else ""))
    if not condition:
        failures.append(name)


print("=" * 55)
print("  Step 32: City Geography Validation")
print("=" * 55)

for p in (CITY_GPKG, CITY_META, CZ_XWALK, ZCTA_XWALK, ZCTA_META):
    if not p.exists():
        print(f"\n*** STOP: {p} not found. Run steps 30-31 first. ***")
        sys.exit(1)

meta = pd.read_csv(CITY_META, dtype={"city_geoid": str})
cz_xwalk = pd.read_csv(CZ_XWALK, dtype={"city_geoid": str, "cz_id": str})
zcta_xwalk = pd.read_csv(ZCTA_XWALK, dtype={"city_geoid": str, "zcta5": str})
zcta_meta = pd.read_csv(ZCTA_META, dtype={"zcta5": str})
zcta_meta["cz_id"] = zcta_meta["cz_id"].astype(str)

print(f"\n  city_meta.csv     : {len(meta)} rows")
print(f"  city_cz_xwalk.csv : {len(cz_xwalk)} rows")
print(f"  city_zcta_xwalk.csv: {len(zcta_xwalk)} rows")

# ── 1. Boundary shape ────────────────────────────────────
print("\n--- 1. Boundary shape ---")
check("48 rows in city_meta.csv", len(meta) == 48, f"found {len(meta)}")
vintages = sorted(meta["vintage_year"].unique())
check("16 distinct vintage_year values, 2010-2025", vintages == list(range(2010, 2026)),
      f"found {vintages}")
rows_per_year = meta.groupby("vintage_year").size()
check("exactly 3 rows per vintage_year", (rows_per_year == 3).all(),
      f"years off from 3: {rows_per_year[rows_per_year != 3].to_dict()}")
for yr, grp in meta.groupby("vintage_year"):
    found_geoids = set(grp["city_geoid"].astype(str))
    if found_geoids != TARGET_GEOIDS:
        check(f"GEOID set correct for {yr}", False, f"found {found_geoids}")
check("GEOID set correct in every year (see above for exceptions)",
      all(set(g["city_geoid"].astype(str)) == TARGET_GEOIDS
          for _, g in meta.groupby("vintage_year")))

# ── 2. Area trajectory — CRITICAL, stop immediately on failure ──
print("\n--- 2. Area trajectory (plan §1.3, tolerance 0.01 km2) ---")
austin_2010 = meta.loc[(meta["vintage_year"] == 2010) & (meta["city_name"] == "Austin"),
                        "area_km2"]
if austin_2010.empty or abs(austin_2010.iloc[0] - 790.108) > 0.01:
    found = austin_2010.iloc[0] if not austin_2010.empty else "MISSING"
    print(f"\n*** STOP: Austin 2010 area is {found}, expected 790.108 km2. "
          "Everything downstream is wrong (plan §7.2) — investigate CRS handling, "
          "the 2010 column-suffix rename, or make_valid() before re-running. ***")
    sys.exit(1)
check("Austin 2010 == 790.108 km2 (within 0.01)", True, f"found {austin_2010.iloc[0]:.3f}")

for yr, city_areas in EXPECTED_AREA.items():
    for city, expected in city_areas.items():
        found = meta.loc[(meta["vintage_year"] == yr) & (meta["city_name"] == city), "area_km2"]
        ok = not found.empty and abs(found.iloc[0] - expected) <= 0.01
        check(f"{city} {yr} area == {expected} km2", ok,
              f"found {found.iloc[0]:.3f}" if not found.empty else "MISSING ROW")

# ── 3. Monotone sanity (flag, not fail) ──────────────────
print("\n--- 3. Monotone sanity (flag only) ---")
for city in GEOID_TO_NAME.values():
    sub = meta[meta["city_name"] == city].sort_values("vintage_year")
    pct_change = 100 * sub["area_km2"].pct_change()
    big = pct_change[pct_change.abs() > 10]
    if not big.empty:
        yrs = sub.loc[big.index, "vintage_year"].tolist()
        print(f"  FLAG: {city} year-over-year area change > 10% in vintage_year(s) {yrs}")
    total_drift = 100 * (sub["area_km2"].iloc[-1] - sub["area_km2"].iloc[0]) / sub["area_km2"].iloc[0]
    print(f"  {city:15s} total drift {sub['vintage_year'].iloc[0]}->{sub['vintage_year'].iloc[-1]}: "
          f"{total_drift:+.2f}%"
          + ("  (measurement noise, not disannexation — plan §1.3)" if city == "Dallas" else ""))

# ── 4. CZ crosswalk degeneracy ───────────────────────────
print("\n--- 4. CZ crosswalk degeneracy (plan §1.5) ---")
n_per_cy = cz_xwalk.groupby(["city_geoid", "analysis_year"]).size()
check("exactly 1 CZ per city analysis-year", (n_per_cy == 1).all(),
      f"{(n_per_cy != 1).sum()} city-years with != 1 CZ")
check("pct_of_city_area > 99.9 on every CZ row", (cz_xwalk["pct_of_city_area"] > 99.9).all(),
      f"{(cz_xwalk['pct_of_city_area'] <= 99.9).sum()} rows below threshold")
for city, expected_cz in EXPECTED_CZ.items():
    cz_ids = set(cz_xwalk.loc[cz_xwalk["city_name"] == city, "cz_id"])
    check(f"{city} cz_id constant == {expected_cz}", cz_ids == {expected_cz}, f"found {cz_ids}")

# ── 5. ZCTA city-area coverage ───────────────────────────
print("\n--- 5. ZCTA city-area coverage (>= 98%, plan §1.7) ---")
cov = (zcta_xwalk.groupby(["city_geoid", "city_name", "analysis_year"])
       .agg(sum_int_km2=("int_area_km2", "sum"), city_km2=("city_area_km2", "first"))
       .reset_index())
cov["coverage"] = cov["sum_int_km2"] / cov["city_km2"]
low_cov = cov[cov["coverage"] < 0.98]
check("every city-year: ZCTA coverage of city area >= 98%", low_cov.empty,
      f"{len(low_cov)} city-years below 98%: "
      f"{low_cov[['city_name', 'analysis_year', 'coverage']].values.tolist()}")

# ── 6. ZCTA membership ────────────────────────────────────
print("\n--- 6. ZCTA membership in zcta_meta.csv ---")
zcta_xwalk_key = zcta_xwalk[["zcta5", "zcta_vintage"]].drop_duplicates()
meta_key = zcta_meta[["zcta5", "zcta_vintage"]].drop_duplicates()
missing = zcta_xwalk_key.merge(meta_key, on=["zcta5", "zcta_vintage"], how="left", indicator=True)
missing = missing[missing["_merge"] == "left_only"]
check("every (zcta5, zcta_vintage) in crosswalk exists in zcta_meta.csv", missing.empty,
      f"{len(missing)} missing pairs: {missing[['zcta5', 'zcta_vintage']].values.tolist()[:10]}")

# ── 7. Cross-check CZ against ZCTA ───────────────────────
print("\n--- 7. Cross-check: modal CZ from ZCTAs vs CZ crosswalk ---")
z = zcta_xwalk.merge(zcta_meta[["zcta5", "zcta_vintage", "cz_id"]],
                      on=["zcta5", "zcta_vintage"], how="left", suffixes=("", "_meta"))
n_unmatched_cz = z["cz_id"].isna().sum()
if n_unmatched_cz:
    print(f"  Note: {n_unmatched_cz} ZCTA-crosswalk rows have no cz_id in zcta_meta.csv "
          "(border sliver, excluded from modal calc)")
z = z.dropna(subset=["cz_id"])

modal = (z.groupby(["city_geoid", "city_name", "analysis_year", "cz_id"])["int_area_km2"]
         .sum().reset_index()
         .sort_values("int_area_km2", ascending=False)
         .drop_duplicates(subset=["city_geoid", "analysis_year"], keep="first")
         .rename(columns={"cz_id": "modal_cz_id"}))

xcheck = modal.merge(cz_xwalk[["city_geoid", "analysis_year", "cz_id"]],
                      on=["city_geoid", "analysis_year"], how="left")
mismatch = xcheck[xcheck["modal_cz_id"] != xcheck["cz_id"]]
check("area-weighted modal CZ from ZCTAs matches the CZ crosswalk, every city-year",
      mismatch.empty,
      f"{len(mismatch)} mismatches: "
      f"{mismatch[['city_name', 'analysis_year', 'modal_cz_id', 'cz_id']].values.tolist()}")

diff_cz_share = 100 * (z["cz_id"] != z["city_geoid"].map(
    dict(zip(cz_xwalk["city_geoid"], cz_xwalk["cz_id"])))).mean()
print(f"  Report (not assert): {diff_cz_share:.2f}% of included ZCTA-rows are assigned "
      "to a CZ different from the city's own CZ (edge ZCTAs extending beyond the metro — expected)")

# ── 8. No duplicates ──────────────────────────────────────
print("\n--- 8. No duplicates ---")
check("(city_geoid, analysis_year, cz_id) unique",
      not cz_xwalk.duplicated(subset=["city_geoid", "analysis_year", "cz_id"]).any())
check("(city_geoid, analysis_year, zcta5) unique",
      not zcta_xwalk.duplicated(subset=["city_geoid", "analysis_year", "zcta5"]).any())

# ── 9. Spot check ──────────────────────────────────────────
print("\n--- 9. Spot check ---")
print("  Austin included ZCTA count and city area, 2010 / 2017 / 2025:")
austin_zcta = zcta_xwalk[zcta_xwalk["city_name"] == "Austin"]
for yr in (2010, 2017, 2025):
    row = austin_zcta[austin_zcta["analysis_year"] == yr]
    n = row["zcta5"].nunique()
    area = row["city_area_km2"].iloc[0] if not row.empty else float("nan")
    print(f"    {yr}: n_zctas={n:3d}  city_area_km2={area:.3f}")

n_2010 = austin_zcta[austin_zcta["analysis_year"] == 2010]["zcta5"].nunique()
n_2025 = austin_zcta[austin_zcta["analysis_year"] == 2025]["zcta5"].nunique()
a_2010 = austin_zcta[austin_zcta["analysis_year"] == 2010]["city_area_km2"].iloc[0]
a_2025 = austin_zcta[austin_zcta["analysis_year"] == 2025]["city_area_km2"].iloc[0]
check("Austin ZCTA count moves in same direction as area, 2010 -> 2025",
      (n_2025 >= n_2010) == (a_2025 >= a_2010),
      f"n: {n_2010} -> {n_2025}; area: {a_2010:.1f} -> {a_2025:.1f}")

print("\n  Five largest-share ZCTAs per city, 2025 (eyeball prefixes):")
EXPECTED_PREFIX = {"Austin": "787", "Dallas": "752", "San Antonio": "782"}
zcta_2025 = zcta_xwalk[zcta_xwalk["analysis_year"] == 2025]
for city, prefix in EXPECTED_PREFIX.items():
    top5 = (zcta_2025[zcta_2025["city_name"] == city]
            .sort_values("pct_of_unit_area", ascending=False).head(5))
    print(f"    {city}:")
    for _, r in top5.iterrows():
        print(f"      {r['zcta5']}  pct_of_unit_area={r['pct_of_unit_area']:.2f}%")
    wrong_prefix = top5[~top5["zcta5"].str.startswith(prefix)]
    check(f"{city} top-5 ZCTAs dominated by {prefix}xx", wrong_prefix.empty,
          f"unexpected prefixes: {wrong_prefix['zcta5'].tolist()}")

# ── Summary ──────────────────────────────────────────────
print("\n" + "=" * 55)
if failures:
    print(f"  VALIDATION FAILED — {len(failures)} check(s) failed:")
    for f in failures:
        print(f"    - {f}")
    print("=" * 55)
    sys.exit(1)
else:
    print("  VALIDATION PASSED — all checks OK")
    print("=" * 55)
    sys.exit(0)
