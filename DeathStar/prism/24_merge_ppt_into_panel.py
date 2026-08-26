"""
24_merge_ppt_into_panel.py
===========================================================
Step 24: Merge the standalone ZCTA ppt panel (step 23) onto the
existing ZCTA weather + health-visit panel
(tx_zcta_daily_panel.parquet), producing the deliverable
tx_zcta_daily_panel_ppt.parquet.

Output policy (plan §6.1): writes a NEW file by default. Never
overwrites tx_zcta_daily_panel.parquet implicitly —
.claude/CLAUDE.md requires explicit confirmation before replacing
anything in clean_data/. --in-place opts into overwriting the
existing merged output later, and refuses unless --force is also
passed (mirrors 16_build_zcta_health_panel.py's stop()-if-exists
pattern).

Key-identity assertion (plan §6.2) is the core correctness check:
the two panels' (zcta5, date) key sets must be IDENTICAL, not
merely overlapping. If this fails, the era skeletons diverged
between step 13 and step 23 — stop and report rather than merging
with how="left" and quietly accepting NaNs.

Column placement (plan §6.4): ppt is inserted immediately before
tmax, matching the CZ panel's existing column order.

Inputs:  clean_data/tx_zcta_daily_panel.parquet
         clean_data/tx_zcta_daily_ppt.parquet
Outputs: clean_data/tx_zcta_daily_panel_ppt.parquet
         clean_data/tx_zcta_daily_panel_ppt.csv (only with --csv)
Author: EK  Date: 2026-08-25
===========================================================
"""

import argparse
import sys
from pathlib import Path

import pandas as pd
import yaml

with open("config.yaml") as f:
    cfg = yaml.safe_load(f)

OUT_HEALTH = cfg["output_health"]
OUT_PPT    = cfg["output_zcta_ppt"]

WEATHER_HEALTH_PANEL = Path(OUT_HEALTH["panel_parquet"])   # tx_zcta_daily_panel.parquet
PPT_PANEL             = Path(OUT_PPT["ppt_panel_parquet"])  # tx_zcta_daily_ppt.parquet
MERGED_PARQUET         = Path(OUT_PPT["merged_parquet"])
MERGED_CSV             = Path(OUT_PPT["merged_csv"])
FAILURES_CSV           = Path("logs/download_failures_800m_ppt.csv")

EXPECTED_ROWS = 11_574_020


def stop(msg):
    print(f"\n*** STOP: {msg} ***", file=sys.stderr)
    sys.exit(1)


def log(msg):
    print(f"  {msg}", flush=True)


def main():
    ap = argparse.ArgumentParser(description="Step 24: merge ppt onto the ZCTA weather+health panel.")
    ap.add_argument("--csv", action="store_true", help="also write the ~3.3 GB CSV output")
    ap.add_argument("--in-place", action="store_true",
                     help="overwrite an existing merged output (requires --force)")
    ap.add_argument("--force", action="store_true",
                     help="required alongside --in-place to actually overwrite")
    ap.add_argument("--allow-known-gaps", action="store_true",
                     help="permit merging with ppt coverage below the 99.99%% floor "
                          "(plan §6.3), IF AND ONLY IF every gap date exactly matches "
                          f"a date logged in {FAILURES_CSV}. Any gap not explained by "
                          "that log still stops the run.")
    args = ap.parse_args()

    if args.in_place and not args.force:
        stop("--in-place requires --force (plan §6.1 — never overwrite clean_data/ silently).")

    if MERGED_PARQUET.exists() and not (args.in_place and args.force):
        stop(f"{MERGED_PARQUET} already exists. Pass --in-place --force to overwrite.")

    print("=" * 55)
    print("  Step 24: Merge ppt into ZCTA Panel")
    print("=" * 55)

    # ── 1. Load ──────────────────────────────────────────────
    log(f"Loading weather+health panel: {WEATHER_HEALTH_PANEL}")
    panel = pd.read_parquet(WEATHER_HEALTH_PANEL)
    panel["zcta5"] = panel["zcta5"].astype(str)
    panel["date"] = pd.to_datetime(panel["date"])
    orig_cols = list(panel.columns)
    n_panel_rows = len(panel)
    log(f"  {n_panel_rows:,} rows, {len(orig_cols)} cols")

    log(f"Loading ppt panel: {PPT_PANEL}")
    ppt = pd.read_parquet(PPT_PANEL)
    ppt["zcta5"] = ppt["zcta5"].astype(str)
    ppt["date"] = pd.to_datetime(ppt["date"])
    log(f"  {len(ppt):,} rows, {len(ppt.columns)} cols")

    # ── 2. Key-identity assertion (plan §6.2) ─────────────────
    if len(ppt) != n_panel_rows or n_panel_rows != EXPECTED_ROWS:
        stop(f"Row count mismatch: panel={n_panel_rows:,}, ppt={len(ppt):,}, "
             f"expected={EXPECTED_ROWS:,}. Era skeletons have diverged — do not merge.")

    if ppt.duplicated(subset=["zcta5", "date"]).any():
        stop("ppt panel has duplicate (zcta5, date) rows.")

    left = set(zip(panel["zcta5"], panel["date"]))
    right = set(zip(ppt["zcta5"], ppt["date"]))
    if left != right:
        stop(f"Key sets differ: {len(left - right):,} panel-only, "
             f"{len(right - left):,} ppt-only keys. Era skeletons diverged (plan §6.2).")
    log("Tripwire OK: (zcta5, date) key sets are identical between panel and ppt.")

    # ── 3. Merge and row-count tripwire (plan §6.3) ───────────
    before = len(panel)
    panel = panel.merge(ppt[["zcta5", "date", "ppt"]], on=["zcta5", "date"], how="left")
    if len(panel) != before:
        stop(f"Join blow-up: row count changed {before:,} -> {len(panel):,}.")
    coverage = panel["ppt"].notna().mean()
    if coverage < 0.9999:
        gap_dates = sorted(panel.loc[panel["ppt"].isna(), "date"].dt.strftime("%Y-%m-%d").unique())
        if not args.allow_known_gaps:
            stop(f"ppt coverage after merge is {100*coverage:.4f}%, below the 99.99% floor "
                 f"(plan §6.3) — investigate download gaps before proceeding. "
                 f"Gap dates ({len(gap_dates)}): {gap_dates}. "
                 f"Pass --allow-known-gaps to proceed if these are already-logged download failures.")

        if not FAILURES_CSV.exists():
            stop(f"--allow-known-gaps was passed but {FAILURES_CSV} does not exist — "
                 f"cannot verify the {len(gap_dates)} gap dates are known failures.")
        known_failed = set(pd.read_csv(FAILURES_CSV)["date"].astype(str))
        unexplained = sorted(set(gap_dates) - known_failed)
        if unexplained:
            stop(f"{len(unexplained)} gap date(s) are NOT in {FAILURES_CSV} — "
                 f"unexplained ppt gap, refusing to merge: {unexplained}")
        log(f"WARNING: ppt coverage after merge is {100*coverage:.4f}%, below the 99.99% floor "
            f"(plan §6.3), but all {len(gap_dates)} gap dates exactly match logged download "
            f"failures in {FAILURES_CSV} (--allow-known-gaps). Proceeding with a documented "
            f"gap to be backfilled later: {gap_dates}")
    else:
        log(f"Tripwire OK: row count unchanged ({len(panel):,}), ppt coverage {100*coverage:.4f}%.")

    # ── 4. Column placement (plan §6.4) ───────────────────────
    cols = list(orig_cols)
    cols.insert(cols.index("tmax"), "ppt")
    panel = panel[cols]

    # ── 5. Write ───────────────────────────────────────────────
    MERGED_PARQUET.parent.mkdir(parents=True, exist_ok=True)
    panel.to_parquet(MERGED_PARQUET, index=False)
    size_mb = MERGED_PARQUET.stat().st_size / 1e6
    log(f"Wrote {MERGED_PARQUET} ({len(panel):,} rows, {size_mb:.0f} MB)")

    if args.csv:
        panel.to_csv(MERGED_CSV, index=False)
        size_mb = MERGED_CSV.stat().st_size / 1e6
        log(f"Wrote {MERGED_CSV} ({size_mb:.0f} MB) — flagged: >1 GB output (.claude/CLAUDE.md)")
    else:
        log("Skipped CSV output (pass --csv to write it; ~3.3 GB, flagged as >1 GB).")

    print("\nStep 24 complete.")
    print(f"  Final shape: {panel.shape[0]:,} rows x {panel.shape[1]} columns")
    print(f"  ppt column position: index {panel.columns.get_loc('ppt')} "
          f"(immediately before tmax at {panel.columns.get_loc('tmax')})")


if __name__ == "__main__":
    main()
