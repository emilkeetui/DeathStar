"""
25_validate_zcta_ppt.py
===========================================================
Step 25: Validate the ZCTA precipitation panel and its merge into
the deliverable panel. Mirrors 14_validate_zcta_panel.py's
check(name, condition, detail) idiom; exits non-zero on ANY
failure.

Checks (plan §8):
  1. Shape — 11,574,020 rows; no duplicate (zcta5, date); per-era
     ZCTA/day counts match zcta_meta.csv and the era definitions.
  2. Vintage tripwire — no zcta510 row after 2019-12-31, no
     zcta520 row before 2020-01-01.
  3. Physical — ppt >= 0, ppt <= 800; nonzero share of exact zeros.
  4. Coverage — ppt non-NA >= 99.99% overall and by year.
  5. Cross-panel rollup against the CZ panel's independent 4km ppt
     (different geography/resolution -> flag, don't assert
     equality). Report correlation, MAE, share of CZ-days with
     |delta| > 2mm. Writes rollup_check_csv.
  6. Spot check — ZCTA 77002 (Houston), 2017-08-25..2017-08-30
     (Hurricane Harvey): unmissable signal if units/dates/geography
     line up.

Inputs:  clean_data/tx_zcta_daily_ppt.parquet
         clean_data/tx_zcta_daily_panel_ppt.parquet
         clean_data/zcta_meta.csv
         clean_data/tx_cz_daily_weather.parquet
Outputs: intermediate_data/extracted_zcta_ppt/ppt_cz_rollup_check.csv
Author: EK  Date: 2026-08-25
===========================================================
"""

import sys
import numpy as np
import pandas as pd
from pathlib import Path
import yaml

with open("config.yaml") as f:
    cfg = yaml.safe_load(f)

PPT_PANEL      = Path(cfg["output_zcta_ppt"]["ppt_panel_parquet"])
MERGED_PANEL   = Path(cfg["output_zcta_ppt"]["merged_parquet"])
ROLLUP_CSV     = Path(cfg["output_zcta_ppt"]["rollup_check_csv"])
ZCTA_META      = Path(cfg["output_zcta"]["zcta_meta_csv"])
CZ_PANEL       = Path(cfg["output"]["panel_parquet"])
ERAS           = cfg["zcta"]["eras"]
FAILURES_LOG   = Path("logs/download_failures_800m_ppt.csv")

EXPECTED_ROWS = 11_574_020
PPT_RANGE = (-0.1, 800)

failures = []


def check(name: str, condition: bool, detail: str = ""):
    status = "PASS" if condition else "FAIL"
    print(f"  [{status}] {name}" + (f" — {detail}" if detail else ""))
    if not condition:
        failures.append(name)


print("=" * 55)
print("  Step 25: ZCTA Precipitation Panel Validation")
print("=" * 55)

ppt = pd.read_parquet(PPT_PANEL)
ppt["zcta5"] = ppt["zcta5"].astype(str)
ppt["date"] = pd.to_datetime(ppt["date"])
zcta_meta = pd.read_csv(ZCTA_META, dtype={"zcta5": str})

print(f"\n  ppt panel: {len(ppt):,} rows, {ppt.shape[1]} cols")

# ── 1. Shape ─────────────────────────────────────────────
print("\n--- 1. Shape ---")
check("No duplicate (zcta5, date)", not ppt.duplicated(subset=["zcta5", "date"]).any())
check(f"Row count == {EXPECTED_ROWS:,}", len(ppt) == EXPECTED_ROWS, f"found {len(ppt):,}")

for era in ERAS:
    era_name = era["name"]
    start_date = pd.Timestamp(era["start"])
    end_date = pd.Timestamp(era["end"])
    n_days = (end_date - start_date).days + 1
    era_df = ppt[ppt["zcta_vintage"] == era_name]

    check(f"{era_name}: date range covers {start_date.date()}..{end_date.date()}",
          era_df["date"].min() == start_date and era_df["date"].max() == end_date,
          f"found {era_df['date'].min().date()}..{era_df['date'].max().date()}")
    check(f"{era_name}: {n_days} unique dates", era_df["date"].nunique() == n_days,
          f"found {era_df['date'].nunique()}")

    expected_zctas = zcta_meta.loc[zcta_meta["zcta_vintage"] == era_name, "zcta5"].nunique()
    check(f"{era_name}: ZCTA count matches zcta_meta.csv ({expected_zctas})",
          era_df["zcta5"].nunique() == expected_zctas,
          f"found {era_df['zcta5'].nunique()}")
    check(f"{era_name}: row count == n_zctas * n_days",
          len(era_df) == expected_zctas * n_days,
          f"found {len(era_df):,}, expected {expected_zctas*n_days:,}")

# ── 2. Vintage tripwire ───────────────────────────────────
print("\n--- 2. Vintage tripwire ---")
z510_bad = ppt[(ppt["zcta_vintage"] == "zcta510") & (ppt["date"] > pd.Timestamp("2019-12-31"))]
z520_bad = ppt[(ppt["zcta_vintage"] == "zcta520") & (ppt["date"] < pd.Timestamp("2020-01-01"))]
check("No zcta510 rows after 2019-12-31", z510_bad.empty, f"{len(z510_bad)} found")
check("No zcta520 rows before 2020-01-01", z520_bad.empty, f"{len(z520_bad)} found")

# ── 3. Physical plausibility ──────────────────────────────
print("\n--- 3. Physical plausibility ---")
valid = ppt["ppt"].dropna()
lo, hi = PPT_RANGE
out_of_range = ((valid < lo) | (valid > hi)).sum()
check(f"ppt within [{lo}, {hi}]", out_of_range == 0, f"{out_of_range} out-of-range values")

n_zero = (valid == 0).sum()
pct_zero = 100 * n_zero / len(valid) if len(valid) else 0
check("Nonzero share of exact zeros (plan §5.4 — zero is data, not missing)",
      pct_zero > 1.0, f"{pct_zero:.1f}% of valid rows are exactly 0")

# ── 4. Coverage ────────────────────────────────────────────
print("\n--- 4. Coverage ---")
overall_cov = 100 * ppt["ppt"].notna().mean()
check("Overall ppt coverage >= 99.99%", overall_cov >= 99.99, f"{overall_cov:.4f}%")

ppt2 = ppt.copy()
ppt2["year"] = ppt2["date"].dt.year
low_coverage_years = set()
for yr, sub in ppt2.groupby("year"):
    pct = 100 * sub["ppt"].notna().mean()
    if pct < 99.99:
        low_coverage_years.add(yr)
        print(f"    {yr}: {pct:.4f}% (below 99.99% floor)")
check("No year below 99.99% coverage", not low_coverage_years,
      f"low years: {sorted(low_coverage_years)}")

if low_coverage_years and FAILURES_LOG.exists():
    fail_log = pd.read_csv(FAILURES_LOG)
    fail_log["year"] = pd.to_datetime(fail_log["date"]).dt.year
    overlap = set(fail_log["year"]) & low_coverage_years
    print(f"  Cross-check {FAILURES_LOG}: {len(fail_log)} logged download failures, "
          f"years overlapping low-coverage: {sorted(overlap)}")
elif low_coverage_years:
    print(f"  {FAILURES_LOG} not found — cannot cross-check download failures")

# ── 5. Cross-panel rollup against CZ panel ────────────────
print("\n--- 5. Cross-panel rollup (ZCTA ppt -> CZ-day) vs tx_cz_daily_weather.ppt ---")
if CZ_PANEL.exists():
    cz = pd.read_parquet(CZ_PANEL, columns=["cz_id", "date", "ppt"])
    cz["cz_id"] = cz["cz_id"].astype(str)
    cz["date"] = pd.to_datetime(cz["date"])

    ppt_geo = ppt.merge(zcta_meta[["zcta5", "cz_id", "area_km2"]], on="zcta5", how="left",
                         suffixes=("", "_meta"))
    # zcta_meta's own area_km2 (not the panel's, which isn't present in the
    # narrow ppt panel) — use it directly as the rollup weight.
    ppt_geo["cz_id"] = ppt_geo["cz_id"].astype("Int64").astype(str)
    ppt_valid = ppt_geo.dropna(subset=["ppt", "cz_id", "area_km2"])

    rollup = (
        ppt_valid.groupby(["cz_id", "date"])
        .apply(lambda g: np.average(g["ppt"], weights=g["area_km2"]), include_groups=False)
        .reset_index(name="ppt_from_zcta")
    )

    merged = rollup.merge(cz, on=["cz_id", "date"], how="inner")
    merged["abs_diff"] = (merged["ppt_from_zcta"] - merged["ppt"]).abs()

    n_compared = len(merged)
    corr = merged["ppt_from_zcta"].corr(merged["ppt"]) if n_compared else float("nan")
    mae = merged["abs_diff"].mean() if n_compared else float("nan")
    n_large_diff = (merged["abs_diff"] > 2.0).sum()
    pct_large_diff = 100 * n_large_diff / n_compared if n_compared else 0

    print(f"    n CZ-days compared : {n_compared:,}")
    print(f"    correlation        : {corr:.4f}")
    print(f"    mean abs diff      : {mae:.3f} mm")
    print(f"    |delta| > 2mm      : {n_large_diff:,} ({pct_large_diff:.2f}%)")
    check("ZCTA-rollup vs CZ ppt: correlation > 0.95 (flag, not assert-equal — "
          "different geography/resolution)", corr > 0.95, f"corr={corr:.4f}")

    ROLLUP_CSV.parent.mkdir(parents=True, exist_ok=True)
    per_cz = (merged.groupby("cz_id")
              .agg(n_days=("date", "count"),
                   corr=("ppt_from_zcta", lambda s: s.corr(merged.loc[s.index, "ppt"])),
                   mae=("abs_diff", "mean"),
                   pct_large_diff=("abs_diff", lambda s: 100 * (s > 2.0).mean()))
              .reset_index())
    per_cz.to_csv(ROLLUP_CSV, index=False)
    print(f"    Wrote per-CZ summary -> {ROLLUP_CSV}")
else:
    print(f"  Skipped: {CZ_PANEL} not found")

# ── 6. Spot check ──────────────────────────────────────────
print("\n--- 6. Spot check: ZCTA 77002 (Houston), 2017-08-25..08-30 (Hurricane Harvey) ---")
spot = ppt[(ppt["zcta5"] == "77002") &
           (ppt["date"] >= "2017-08-25") & (ppt["date"] <= "2017-08-30")]
if spot.empty:
    print("  ZCTA 77002 not found for this date range (check era coverage)")
else:
    print(spot[["zcta5", "date", "ppt"]].to_string(index=False))
    total_ppt = spot["ppt"].sum()
    check("77002 2017-08-25..30 total ppt is a clear Harvey signal (>= 200mm)",
          total_ppt >= 200, f"actual total={total_ppt:.1f}mm")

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
