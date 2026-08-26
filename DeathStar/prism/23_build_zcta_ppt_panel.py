"""
23_build_zcta_ppt_panel.py
===========================================================
Step 23: Assemble the standalone ZCTA x day precipitation panel.

Reads per-era per-month ppt CSVs from
intermediate_data/extracted_zcta_ppt/, and builds the skeleton PER
ERA (plan §5.1, same rule as 13_build_zcta_panel.py §6.1) — never
crossing the full ZCTA union with the full date range, since that
would fabricate rows for ZCTAs in periods where they did not exist
under that era's delineation, and would break the 1:1 merge in
step 24.

Output is narrow by design (plan §5.2): zcta5, date, ppt,
zcta_vintage only. The merge target (tx_zcta_daily_panel.parquet)
already carries every metadata/temporal column; duplicating them
here would create _x/_y collisions in step 24.

Zero is data, not missing (plan §5.4): 61.8-97.1% of Texas pixels
are exactly 0.0 on a given day. The skeleton left-join produces NaN
only where a raster-day genuinely failed to download — never
fillna(0).

Inputs:  intermediate_data/extracted_zcta_ppt/ppt_{era}_{YYYYMM}.csv
         clean_data/zcta_meta.csv
Outputs: clean_data/tx_zcta_daily_ppt.parquet
         clean_data/tx_zcta_daily_ppt.csv (only with --csv)
Author: EK  Date: 2026-08-25
===========================================================
"""

import argparse
import sys
import numpy as np
import pandas as pd
from pathlib import Path
import yaml

with open("config.yaml") as f:
    cfg = yaml.safe_load(f)

EXTRACTED_DIR = Path(cfg["output_zcta_ppt"]["extracted_ppt_dir"])
OUT_CSV       = Path(cfg["output_zcta_ppt"]["ppt_panel_csv"])
OUT_PARQUET   = Path(cfg["output_zcta_ppt"]["ppt_panel_parquet"])
OUT_DIR       = OUT_PARQUET.parent
ERAS          = cfg["zcta"]["eras"]
ZCTA_META     = Path(cfg["output_zcta"]["zcta_meta_csv"])
VAR           = cfg["prism800_ppt"]["variables"][0]  # "ppt"

OUT_DIR.mkdir(parents=True, exist_ok=True)

# Plausibility range, mirroring 04b_build_county_panel.py:215 / plan §5.3
PPT_RANGE = (-0.1, 800)  # mm/day; ~30 in/day covers extreme TX events


def stop(msg):
    print(f"\n*** STOP: {msg} ***", file=sys.stderr)
    sys.exit(1)


def load_extracted_data(era_name: str) -> pd.DataFrame:
    files = sorted(EXTRACTED_DIR.glob(f"{VAR}_{era_name}_*.csv"))
    if not files:
        print(f"  Warning: No extracted files for {VAR}/{era_name}")
        return pd.DataFrame()

    dfs = []
    for f in files:
        try:
            df = pd.read_csv(f, dtype={"zcta5": str})
            df["date"] = pd.to_datetime(df["date"])
            dfs.append(df)
        except Exception as e:
            print(f"  Warning: Could not read {f}: {e}")

    if not dfs:
        return pd.DataFrame()

    combined = pd.concat(dfs, ignore_index=True)
    combined = combined.sort_values(["zcta5", "date"]).reset_index(drop=True)
    print(f"  [{VAR}/{era_name}] Loaded {len(combined):,} rows from {len(files)} files")
    return combined


def create_era_skeleton(panel: pd.DataFrame, era_zctas, start_date, end_date) -> pd.DataFrame:
    all_dates = pd.date_range(start_date, end_date, freq="D")
    skeleton = pd.MultiIndex.from_product(
        [era_zctas, all_dates], names=["zcta5", "date"]
    ).to_frame(index=False)
    complete = skeleton.merge(panel, on=["zcta5", "date"], how="left")
    n_orig, n_full = len(panel), len(complete)
    if n_full > n_orig:
        print(f"    Skeleton added {n_full - n_orig:,} missing zcta-day rows")
    return complete


def flag_outliers(df: pd.DataFrame) -> pd.DataFrame:
    df = df.copy()
    lo, hi = PPT_RANGE
    mask_out = (df[VAR] < lo) | (df[VAR] > hi)
    n_out = mask_out.sum()
    if n_out > 0:
        print(f"  Warning: {n_out} implausible values in {VAR} set to NaN")
        df.loc[mask_out, VAR] = np.nan
    return df


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--csv", action="store_true",
                         help="also write the ~400 MB CSV output")
    args = parser.parse_args()

    print("=" * 55)
    print("  Step 23: Build ZCTA Precipitation Panel")
    print("=" * 55)
    print(f"  Variable  : {VAR}")
    print(f"  Eras      : {', '.join(e['name'] for e in ERAS)}")
    print(f"  Output    : {OUT_PARQUET}")
    print()

    if not ZCTA_META.exists():
        stop(f"{ZCTA_META} not found. Run 11_get_zctas.py first.")
    zcta_meta_full = pd.read_csv(ZCTA_META, dtype={"zcta5": str})

    era_panels = []
    for era in ERAS:
        era_name = era["name"]
        start_date = pd.Timestamp(era["start"])
        end_date = pd.Timestamp(era["end"])
        print(f"\n>> Era: {era_name} ({start_date.date()} -> {end_date.date()})")

        era_zctas = sorted(zcta_meta_full.loc[zcta_meta_full["zcta_vintage"] == era_name, "zcta5"].unique())
        if not era_zctas:
            stop(f"No ZCTAs found for era {era_name} in {ZCTA_META}")
        print(f"   {len(era_zctas)} ZCTAs for this era")

        panel = load_extracted_data(era_name)
        if panel.empty:
            stop(f"No data loaded for era {era_name}. Run 22_extract_zcta_ppt.py first.")
        print(f"   Loaded: {len(panel):,} rows")

        panel = create_era_skeleton(panel, era_zctas, start_date, end_date)
        panel["zcta_vintage"] = era_name
        panel = flag_outliers(panel)

        era_panels.append(panel)

    panel = pd.concat(era_panels, ignore_index=True)

    # ── Vintage tripwire ─────────────────────────────────────
    z510_bad = panel[(panel["zcta_vintage"] == "zcta510") & (panel["date"] > pd.Timestamp("2019-12-31"))]
    z520_bad = panel[(panel["zcta_vintage"] == "zcta520") & (panel["date"] < pd.Timestamp("2020-01-01"))]
    if not z510_bad.empty:
        stop(f"{len(z510_bad)} zcta510 rows found after 2019-12-31")
    if not z520_bad.empty:
        stop(f"{len(z520_bad)} zcta520 rows found before 2020-01-01")

    # ── Column order (plan §5.2) ─────────────────────────────
    panel = panel[["zcta5", "date", VAR, "zcta_vintage"]]
    panel = panel.sort_values(["zcta5", "date"]).reset_index(drop=True)

    # ── Tripwires before writing ─────────────────────────────
    if panel.duplicated(subset=["zcta5", "date"]).any():
        stop("Duplicate (zcta5, date) rows found")

    n_rows = len(panel)
    n_valid = panel[VAR].notna().sum()
    pct_valid = 100 * n_valid / n_rows if n_rows else 0
    n_zero = (panel[VAR] == 0).sum()
    pct_zero = 100 * n_zero / n_valid if n_valid else 0

    print("\n" + "=" * 55)
    print("  Coverage Report")
    print("=" * 55)
    print(f"  Total zcta-day rows : {n_rows:,}")
    print(f"  Unique ZCTAs        : {panel['zcta5'].nunique()}")
    print(f"  Date range          : {panel['date'].min().date()} -> {panel['date'].max().date()}")
    print(f"  {VAR:10s}: {pct_valid:5.4f}% valid  (mean={panel[VAR].mean():.2f} mm)")
    print(f"  Exact-zero share of valid rows: {pct_zero:.1f}%  (plan §5.4 — zero is data, not missing)")
    print()
    print("  Rows by era:")
    for era_name, cnt in panel["zcta_vintage"].value_counts().items():
        print(f"    {era_name:10s}: {cnt:,}")

    print(f"\n  Final row count: {n_rows:,} (plan §0/§1.4 expects 11,574,020)")
    if n_rows != 11_574_020:
        print("  WARNING: row count does not match the target panel's key set — "
              "investigate before running step 24.")

    if pct_zero < 1.0:
        print("  WARNING: near-zero exact-zero share — extraction may be wrong (plan §5.4).")

    # ── Save ──────────────────────────────────────────────────
    print(f"\n  Saving Parquet -> {OUT_PARQUET}")
    panel.to_parquet(OUT_PARQUET, index=False, compression="snappy")
    mb_parquet = OUT_PARQUET.stat().st_size / 1e6
    print(f"    Parquet : {mb_parquet:.1f} MB")

    if args.csv:
        print(f"  Saving CSV     -> {OUT_CSV}")
        panel.to_csv(OUT_CSV, index=False)
        mb_csv = OUT_CSV.stat().st_size / 1e6
        print(f"    CSV     : {mb_csv:.1f} MB")
        if mb_csv > 1024:
            print(f"  NOTE: CSV output is >1 GB ({mb_csv/1024:.2f} GB) — flagged per .claude/CLAUDE.md")
    else:
        print("  Skipped CSV output (pass --csv to write it; ~400 MB).")

    print("\nZCTA precipitation panel complete.")
    print(f"  Final shape: {panel.shape[0]:,} rows x {panel.shape[1]} columns")
    print("\n  Sample (first 5 rows):")
    print(panel.head().to_string(index=False))
