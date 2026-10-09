"""
19_validate_cz_health_panel.py
===========================================================
Step 19: Validate the CZ health-visit panel. Mirrors
17_validate_zcta_health_panel.py; exits non-zero on ANY
failure so this script is usable as a CI-style gate.

Checks (plan §4):
  1. Shape — row count == 290,080 == weather panel; unique on
     (cz_id, date); 49 distinct cz_id all in cz_meta.csv; 5,920
     distinct dates 2010-01-01..2026-03-17; column count == 28.
  2. Weather untouched — every weather value column identical
     to tx_cz_daily_weather.parquet after sorting on the key.
  3. Zero/missing semantics — dtype Int32; no NaN inside
     coverage; every value outside coverage is <NA>; no
     negatives; all 2020 rows <NA> for both prof columns.
  4. Cross-panel reconciliation — per dataset x geo x year:
     cz_total == zcta_panel_total + union_recovered, exactly.
  5. Accounting identity against Step 15 diagnostics.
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

OUT_CZ     = cfg["output_cz_health"]
OUT_ZCTA   = cfg["output_zcta"]
OUT_HEALTH = cfg["output_health"]

WEATHER_PANEL   = Path(cfg["output"]["panel_parquet"])
CZ_META         = Path(cfg["output"]["cz_meta_csv"])
ZCTA_META       = Path(OUT_ZCTA["zcta_meta_csv"])
ZCTA_PANEL      = Path(OUT_HEALTH["panel_parquet"])
COUNTS_PARQUET  = Path(OUT_HEALTH["counts_parquet"])
SOURCE_PROFILE  = Path(OUT_HEALTH["source_profile"])
DIAGNOSTICS_CSV = Path(OUT_HEALTH["diagnostics_csv"])

ZIP5_TO_CZ_CSV   = Path(OUT_CZ["zip5_to_cz_csv"])
CZ_UNMATCHED_CSV = Path(OUT_CZ["cz_unmatched_csv"])
PANEL_PARQUET    = Path(OUT_CZ["cz_panel_parquet"])
RECONCILIATION_CSV = Path(OUT_CZ["reconciliation_csv"])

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
print("  Step 19: CZ Health-Visit Panel Validation")
print("=" * 55)

weather = pd.read_parquet(WEATHER_PANEL)
weather["cz_id"] = weather["cz_id"].astype(str)
weather["date"] = pd.to_datetime(weather["date"])

panel = pd.read_parquet(PANEL_PARQUET)
panel["cz_id"] = panel["cz_id"].astype(str)
panel["date"] = pd.to_datetime(panel["date"])

cz_meta = pd.read_csv(CZ_META, dtype={"cz_id": str})
zcta_meta = pd.read_csv(ZCTA_META, dtype={"zcta5": str, "cz_id": str})
profile = pd.read_csv(SOURCE_PROFILE)
diagnostics = pd.read_csv(DIAGNOSTICS_CSV)
xw = pd.read_csv(ZIP5_TO_CZ_CSV, dtype={"zip5": str, "cz_id": str})
cz_unmatched = pd.read_csv(CZ_UNMATCHED_CSV)

print(f"\n  Weather panel: {len(weather):,} rows, {weather.shape[1]} cols")
print(f"  CZ health panel: {len(panel):,} rows, {panel.shape[1]} cols")

# ── 1. Shape (plan §4.1) ────────────────────────────────────
print("\n--- 1. Shape ---")
check("Row count == 290,080", len(panel) == 290_080, f"panel={len(panel):,}")
check("Row count == weather panel", len(panel) == len(weather),
      f"panel={len(panel):,}, weather={len(weather):,}")
check("No duplicate (cz_id, date)", not panel.duplicated(subset=["cz_id", "date"]).any())
n_cz = panel["cz_id"].nunique()
check("49 distinct cz_id", n_cz == 49, f"n_cz={n_cz}")
check("All cz_id present in cz_meta.csv", panel["cz_id"].isin(cz_meta["cz_id"]).all())
n_dates = panel["date"].nunique()
check("5,920 distinct dates", n_dates == 5920, f"n_dates={n_dates}")
check("Date range 2010-01-01..2026-03-17",
      panel["date"].min() == pd.Timestamp("2010-01-01") and
      panel["date"].max() == pd.Timestamp("2026-03-17"))
new_cols = ["visits_inst_home", "visits_inst_fac", "visits_prof_home", "visits_prof_fac",
            "inst_covered", "prof_covered"]
check("Column count == 28 (22 weather + 6)", panel.shape[1] == 28, f"panel cols={panel.shape[1]}")
check("New columns present", all(c in panel.columns for c in new_cols))

# ── 2. Weather untouched (plan §4.2) ────────────────────────
print("\n--- 2. Weather untouched ---")
weather_cols = [c for c in weather.columns if c not in ("cz_id", "date")]
w_sorted = weather.sort_values(["cz_id", "date"]).reset_index(drop=True)
p_sorted = panel.sort_values(["cz_id", "date"]).reset_index(drop=True)
check("Key order aligns after sort",
      (w_sorted["cz_id"].to_numpy() == p_sorted["cz_id"].to_numpy()).all()
      and (w_sorted["date"].to_numpy() == p_sorted["date"].to_numpy()).all())
for col in weather_cols:
    if pd.api.types.is_numeric_dtype(w_sorted[col]):
        same = np.allclose(w_sorted[col].to_numpy(dtype=float), p_sorted[col].to_numpy(dtype=float),
                            equal_nan=True)
    else:
        same = (w_sorted[col].astype(str).to_numpy() == p_sorted[col].astype(str).to_numpy()).all()
    check(f"Weather column unchanged: {col}", same)

# ── 3. Zero/missing semantics (plan §4.3) ───────────────────
print("\n--- 3. Zero/missing semantics ---")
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

# ── 4. Cross-panel reconciliation (plan §4.4) ───────────────
print("\n--- 4. Cross-panel reconciliation ---")
zcta_panel = pd.read_parquet(ZCTA_PANEL, columns=["zcta5", "date"] + list(COUNT_COLS.values()))
zcta_panel["date"] = pd.to_datetime(zcta_panel["date"])
zcta_panel["year"] = zcta_panel["date"].dt.year

counts = pd.read_parquet(COUNTS_PARQUET)
counts["zip5"] = counts["zip5"].astype(str)
counts["date"] = pd.to_datetime(counts["date"])
counts["year"] = counts["date"].dt.year
counts = counts.merge(xw[["zip5", "cz_id"]], on="zip5", how="left")

zcta510_set = set(zcta_meta.loc[zcta_meta["zcta_vintage"] == "zcta510", "zcta5"])
zcta520_set = set(zcta_meta.loc[zcta_meta["zcta_vintage"] == "zcta520", "zcta5"])
era_owner_is_520 = counts["date"] >= pd.Timestamp("2020-01-01")
in_era_zcta = np.where(era_owner_is_520, counts["zip5"].isin(zcta520_set),
                        counts["zip5"].isin(zcta510_set))

union_matched = counts["cz_id"].notna()
recovered_mask = union_matched & ~in_era_zcta
recovered = (counts.loc[recovered_mask]
             .groupby(["dataset", "geo", "year"])["n_visits"].sum())

def _to_int0(v):
    """NA (a whole-group-NA sum, e.g. 2020 for prof columns) counts as 0 here —
    the reconciliation identity is about matched visits, and NA means none."""
    return 0 if pd.isna(v) else int(v)


panel["year"] = panel["date"].dt.year
recon_rows = []
for (dataset, geo), col_name in COUNT_COLS.items():
    cz_total_by_year = panel.groupby("year")[col_name].sum(min_count=1)
    zcta_total_by_year = zcta_panel.groupby("year")[col_name].sum(min_count=1)
    years = sorted(set(cz_total_by_year.index) | set(zcta_total_by_year.index))
    for y in years:
        cz_t = _to_int0(cz_total_by_year.get(y))
        zcta_t = _to_int0(zcta_total_by_year.get(y))
        rec = int(recovered.get((dataset, geo, y), 0))
        residual = cz_t - (zcta_t + rec)
        recon_rows.append({"dataset": dataset, "geo": geo, "year": y,
                            "cz_total": cz_t, "zcta_panel_total": zcta_t,
                            "union_recovered": rec, "residual": residual})

recon_df = pd.DataFrame(recon_rows)
RECONCILIATION_CSV.parent.mkdir(parents=True, exist_ok=True)
recon_df.to_csv(RECONCILIATION_CSV, index=False)
print(f"  Wrote {RECONCILIATION_CSV} ({len(recon_df)} rows)")

all_zero = (recon_df["residual"] == 0).all()
check("Cross-panel reconciliation residual is exactly zero for all dataset x geo x year",
      all_zero, f"{(recon_df['residual'] != 0).sum()} non-zero residual rows")
if not all_zero:
    print(recon_df[recon_df["residual"] != 0].to_string(index=False))

# ── 5. Accounting identity against Step 15 (plan §4.5) ──────
print("\n--- 5. Accounting identity ---")
diag_cols = ["n_zip_missing", "n_zip_invalid", "n_bad_date", "n_date_out_of_panel_range",
             "n_dropped_as_duplicate"]
for (dataset, geo), col_name in COUNT_COLS.items():
    d = diagnostics[(diagnostics["dataset"] == dataset) & (diagnostics["geo"] == geo)]
    n_rows_total = int(d["n_rows"].sum())
    diag_total = int(d[diag_cols].sum().sum())
    panel_sum = int(panel[col_name].sum(skipna=True))
    u = cz_unmatched[(cz_unmatched["dataset"] == dataset) & (cz_unmatched["geo"] == geo)]
    unmatched_total = int(u["n_visits_total"].sum())
    lhs = panel_sum + unmatched_total + diag_total
    check(f"{dataset}/{geo}: identity reconciles exactly",
          lhs == n_rows_total,
          f"panel_sum={panel_sum:,} + cz_unmatched={unmatched_total:,} + diag={diag_total:,} "
          f"= {lhs:,}  vs  n_rows={n_rows_total:,}")

# ── 6. Plausibility spot checks (plan §4.6) ─────────────────
print("\n--- 6. Plausibility spot checks ---")
p = panel.dropna(subset=["visits_prof_home"]).copy()

print("\n  (1) Annual totals, all four columns:")
annual = panel.groupby("year")[list(COUNT_COLS.values())].sum(min_count=1)
print(annual.to_string())

print("\n  (2) Mean weekday vs weekend count, visits_prof_home:")
p["is_weekend"] = p["date"].dt.dayofweek >= 5
wk = p.groupby("is_weekend")["visits_prof_home"].mean()
weekday_mean = wk.get(False, np.nan)
weekend_mean = wk.get(True, np.nan)
ratio = weekday_mean / weekend_mean if weekend_mean else np.nan
print(f"    weekday mean={weekday_mean:.3f}  weekend mean={weekend_mean:.3f}  ratio={ratio:.2f}")
check("Weekday/weekend ratio > 1.2 for visits_prof_home", ratio > 1.2, f"ratio={ratio:.2f}")

print("\n  (3) Top 10 CZs by total visits_prof_home:")
top10 = (p.groupby(["cz_id", "cz_name"])["visits_prof_home"].sum()
         .sort_values(ascending=False).head(10))
print(top10.to_string())

print("\n  (4) Houston CZ (481), 2011-08-01..08-07 (2011 TX heat wave):")
spot = panel[(panel["cz_id"] == "481") &
             (panel["date"] >= "2011-08-01") & (panel["date"] <= "2011-08-07")]
if spot.empty:
    print("    Houston CZ (481) not found for this date range")
else:
    print(spot[["cz_id", "date", "tmax", "visits_inst_home", "visits_inst_fac",
                "visits_prof_home", "visits_prof_fac"]].to_string(index=False))

print("\n  (5) CZ-days with a 0 count inside coverage, by CZ (visits_prof_home):")
covered_prof = in_any_interval(panel["date"], intervals["prof"])
zero_mask = covered_prof & (panel["visits_prof_home"] == 0)
zero_by_cz = panel.loc[zero_mask].groupby(["cz_id", "cz_name"]).size().sort_values(ascending=False)
print(zero_by_cz.to_string() if len(zero_by_cz) else "    (none)")

houston_zero = panel[(panel["cz_id"] == "481") & zero_mask &
                      (panel["date"].dt.dayofweek < 5)]
if not houston_zero.empty:
    print(f"\n  *** WARNING: Houston CZ (481) has {len(houston_zero)} covered WEEKDAY(S) with a "
          f"ZERO visits_prof_home count — unexpected for the state's largest CZ. Dates:")
    print(houston_zero[["date"]].to_string(index=False))
else:
    print("\n  Confirmed: Houston CZ (481) has no covered weekday with a zero visits_prof_home count.")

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
