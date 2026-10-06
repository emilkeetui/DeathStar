"""
17_validate_zcta_health_panel.py
===========================================================
Step 17: Validate the ZCTA health-visit panel. Mirrors
14_validate_zcta_panel.py; exits non-zero on ANY failure so
this script is usable as a CI-style gate (plan §7).

Checks (plan §5):
  1. Shape — row count == weather panel; no duplicate (zcta5,
     date); column count == weather columns + 6.
  2. Weather untouched — every weather value column identical
     to the source panel after sorting on the key.
  3. Accounting identity, per dataset x geo: sum(panel column,
     skipna) + unmatched_visits + n_zip_missing + n_zip_invalid
     + n_bad_date + n_date_out_of_panel_range +
     n_dropped_as_duplicate == n_rows in that dataset's sources.
  4. Zero/missing semantics — no NaN inside coverage; every
     value outside coverage is <NA>; no negatives; dtype Int32;
     all 2020 rows <NA> for both prof columns.
  5. Era tripwire — every row's zcta5 belongs to its
     zcta_vintage's ZCTA set in zcta_meta.csv.
  6. Plausibility spot checks for visits_prof_home.
===========================================================
"""

import sys
import numpy as np
import pandas as pd
from pathlib import Path
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

OUT_ZCTA   = cfg["output_zcta"]
OUT_HEALTH = cfg["output_health"]

WEATHER_PANEL  = Path(OUT_ZCTA["zcta_panel_parquet"])
ZCTA_META      = Path(OUT_ZCTA["zcta_meta_csv"])
PANEL_PARQUET  = Path(OUT_HEALTH["panel_parquet"])
SOURCE_PROFILE = Path(OUT_HEALTH["source_profile"])
DIAGNOSTICS_CSV = Path(OUT_HEALTH["diagnostics_csv"])
UNMATCHED_CSV  = Path(OUT_HEALTH["unmatched_csv"])

ZCTA_ERAS = cfg["zcta"]["eras"]

COUNT_COLS = {
    ("inst", "home"): "visits_inst_home",
    ("inst", "fac"):  "visits_inst_fac",
    ("prof", "home"): "visits_prof_home",
    ("prof", "fac"):  "visits_prof_fac",
}

failures = []


def check(name: str, condition: bool, detail: str = ""):
    status = "PASS" if condition else "FAIL"
    print(f"  [{status}] {name}" + (f" — {detail}" if detail else ""))
    if not condition:
        failures.append(name)


def coverage_intervals(profile: pd.DataFrame, dataset: str):
    rows = profile[profile["dataset"] == dataset]
    intervals = sorted(
        (pd.Timestamp(r.date_min), pd.Timestamp(r.date_max)) for r in rows.itertuples()
    )
    merged = []
    for lo, hi in intervals:
        if merged and lo <= merged[-1][1] + pd.Timedelta(days=1):
            merged[-1] = (merged[-1][0], max(merged[-1][1], hi))
        else:
            merged.append((lo, hi))
    return merged


def in_any_interval(dates: pd.Series, intervals) -> pd.Series:
    mask = pd.Series(False, index=dates.index)
    for lo, hi in intervals:
        mask |= (dates >= lo) & (dates <= hi)
    return mask


print("=" * 55)
print("  Step 17: ZCTA Health-Visit Panel Validation")
print("=" * 55)

weather = pd.read_parquet(WEATHER_PANEL)
weather["zcta5"] = weather["zcta5"].astype(str)
weather["date"] = pd.to_datetime(weather["date"])

panel = pd.read_parquet(PANEL_PARQUET)
panel["zcta5"] = panel["zcta5"].astype(str)
panel["date"] = pd.to_datetime(panel["date"])

zcta_meta = pd.read_csv(ZCTA_META, dtype={"zcta5": str})
profile = pd.read_csv(SOURCE_PROFILE)
diagnostics = pd.read_csv(DIAGNOSTICS_CSV)
unmatched = pd.read_csv(UNMATCHED_CSV)

print(f"\n  Weather panel: {len(weather):,} rows, {weather.shape[1]} cols")
print(f"  Health panel : {len(panel):,} rows, {panel.shape[1]} cols")

# ── 1. Shape ─────────────────────────────────────────────
print("\n--- 1. Shape ---")
check("Row count == weather panel", len(panel) == len(weather),
      f"panel={len(panel):,}, weather={len(weather):,}")
check("No duplicate (zcta5, date)", not panel.duplicated(subset=["zcta5", "date"]).any())
new_cols = ["visits_inst_home", "visits_inst_fac", "visits_prof_home", "visits_prof_fac",
            "inst_covered", "prof_covered"]
check("Column count == weather columns + 6", panel.shape[1] == weather.shape[1] + 6,
      f"panel cols={panel.shape[1]}, weather cols={weather.shape[1]}")
check("New columns present", all(c in panel.columns for c in new_cols))

# ── 2. Weather untouched ──────────────────────────────────
print("\n--- 2. Weather untouched ---")
weather_cols = [c for c in weather.columns if c not in ("zcta5", "date")]
w_sorted = weather.sort_values(["zcta5", "date"]).reset_index(drop=True)
p_sorted = panel.sort_values(["zcta5", "date"]).reset_index(drop=True)
check("Key order aligns after sort",
      (w_sorted["zcta5"].to_numpy() == p_sorted["zcta5"].to_numpy()).all()
      and (w_sorted["date"].to_numpy() == p_sorted["date"].to_numpy()).all())
for col in weather_cols:
    if pd.api.types.is_numeric_dtype(w_sorted[col]):
        same = np.allclose(w_sorted[col].to_numpy(dtype=float), p_sorted[col].to_numpy(dtype=float),
                            equal_nan=True)
    else:
        same = (w_sorted[col].astype(str).to_numpy() == p_sorted[col].astype(str).to_numpy()).all()
    check(f"Weather column unchanged: {col}", same)

# ── 3. Accounting identity ────────────────────────────────
print("\n--- 3. Accounting identity ---")
diag_cols = ["n_zip_missing", "n_zip_invalid", "n_bad_date", "n_date_out_of_panel_range",
             "n_dropped_as_duplicate"]
for (dataset, geo), col_name in COUNT_COLS.items():
    d = diagnostics[(diagnostics["dataset"] == dataset) & (diagnostics["geo"] == geo)]
    n_rows_total = int(d["n_rows"].sum())
    diag_total = int(d[diag_cols].sum().sum())
    panel_sum = int(panel[col_name].sum(skipna=True))
    u = unmatched[(unmatched["dataset"] == dataset) & (unmatched["geo"] == geo)]
    unmatched_total = int(u["n_visits_total"].sum())
    lhs = panel_sum + unmatched_total + diag_total
    check(f"{dataset}/{geo}: identity reconciles exactly",
          lhs == n_rows_total,
          f"panel_sum={panel_sum:,} + unmatched={unmatched_total:,} + diag={diag_total:,} "
          f"= {lhs:,}  vs  n_rows={n_rows_total:,}")

# ── 4. Zero/missing semantics ─────────────────────────────
print("\n--- 4. Zero/missing semantics ---")
intervals = {ds: coverage_intervals(profile, ds) for ds in ["inst", "prof"]}
for (dataset, geo), col_name in COUNT_COLS.items():
    covered = in_any_interval(panel["date"], intervals[dataset])
    vals = panel[col_name]
    check(f"{col_name}: dtype is Int32", str(vals.dtype) == "Int32")
    check(f"{col_name}: no NaN inside coverage", not vals[covered].isna().any())
    check(f"{col_name}: all <NA> outside coverage", vals[~covered].isna().all())
    non_na = vals.dropna()
    check(f"{col_name}: no negatives", (non_na >= 0).all())

n_2020 = panel[panel["date"].dt.year == 2020]
check("All 2020 rows <NA> for visits_prof_home", n_2020["visits_prof_home"].isna().all(),
      f"{n_2020['visits_prof_home'].notna().sum()} non-NA rows found")
check("All 2020 rows <NA> for visits_prof_fac", n_2020["visits_prof_fac"].isna().all(),
      f"{n_2020['visits_prof_fac'].notna().sum()} non-NA rows found")
check("2020 rows present in panel", len(n_2020) > 0, f"{len(n_2020)} rows")

# ── 5. Era tripwire ────────────────────────────────────────
print("\n--- 5. Era tripwire ---")
for era in ZCTA_ERAS:
    era_name = era["name"]
    era_df = panel[panel["zcta_vintage"] == era_name]
    valid_zctas = set(zcta_meta.loc[zcta_meta["zcta_vintage"] == era_name, "zcta5"])
    bad = ~era_df["zcta5"].isin(valid_zctas)
    check(f"{era_name}: all zcta5 in zcta_meta.csv for this vintage", not bad.any(),
          f"{bad.sum()} rows with unexpected zcta5")

# ── 6. Plausibility spot checks (visits_prof_home) ─────────
print("\n--- 6. Plausibility spot checks: visits_prof_home ---")
p = panel.dropna(subset=["visits_prof_home"]).copy()

print("\n  (a) Annual totals:")
annual = p.groupby(p["date"].dt.year)["visits_prof_home"].sum()
print(annual.to_string())

print("\n  (b) Mean weekday vs weekend count:")
p["is_weekend"] = p["date"].dt.dayofweek >= 5
wk = p.groupby("is_weekend")["visits_prof_home"].mean()
weekday_mean = wk.get(False, np.nan)
weekend_mean = wk.get(True, np.nan)
ratio = weekday_mean / weekend_mean if weekend_mean else np.nan
print(f"    weekday mean={weekday_mean:.3f}  weekend mean={weekend_mean:.3f}  ratio={ratio:.2f}")
check("Weekday/weekend ratio > 1.2 (soft plausibility check)", ratio > 1.2, f"ratio={ratio:.2f}")

print("\n  (c) Top 10 ZCTAs by total visits_prof_home:")
top10 = p.groupby("zcta5")["visits_prof_home"].sum().sort_values(ascending=False).head(10)
print(top10.to_string())

print("\n  (d) ZCTA 77002, 2011-08-01..08-07:")
spot = panel[(panel["zcta5"] == "77002") &
             (panel["date"] >= "2011-08-01") & (panel["date"] <= "2011-08-07")]
if spot.empty:
    print("    ZCTA 77002 not found for this date range")
else:
    print(spot[["zcta5", "date", "visits_prof_home", "visits_prof_fac",
                "visits_inst_home", "visits_inst_fac"]].to_string(index=False))

# ── Summary ──────────────────────────────────────────────
print("\n" + "=" * 55)
if failures:
    print(f"  VALIDATION FAILED — {len(failures)} check(s) failed:")
    for fname in failures:
        print(f"    - {fname}")
    print("=" * 55)
    sys.exit(1)
else:
    print("  VALIDATION PASSED — all checks OK")
    print("=" * 55)
    sys.exit(0)
