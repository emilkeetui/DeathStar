"""
34_join_city_indicators.py
===========================================================
Step 34: Join the step-33 city-membership indicators onto the
finished ZCTA and CZ weather+health panels, adding in_austin,
in_dallas, in_san_antonio boolean columns to each. Modifies
tx_zcta_daily_panel.parquet and tx_cz_daily_panel.parquet IN PLACE
-- explicitly authorized by the user (2026-08-29) once the
concurrent session's edits to those panels' build scripts (16, 18)
were confirmed finished.

Left join only, on (zcta5, date) / (cz_id, date); rows absent from
the indicator file are not in any of the three cities that day and
are filled False, not dropped or left <NA> -- this is a boolean
geography flag, not a visit count, so "not in a city" is always a
known fact (unlike the visits_* columns' zero-vs-missing
distinction in steps 16/18).

Idempotent: if the panel already has in_austin/in_dallas/
in_san_antonio, this refuses to re-run unless --force (which drops
and rebuilds those three columns rather than duplicating them), so
re-running this step after a future rebuild of the base panels is
safe and reproducible.

CZ caveat (plan §1.5, restated by step 33): in_austin/in_dallas/
in_san_antonio on the CZ panel are True for the ENTIRE commuting
zone, not just the city -- each city is only 2.9-4.1% of its CZ's
area. Prefer the ZCTA panel's version of these columns for anything
treatment-adjacent.

Inputs:  clean_data/tx_zcta_daily_panel.parquet
         clean_data/tx_cz_daily_panel.parquet
         clean_data/city_zcta_indicator.parquet (step 33)
         clean_data/city_cz_indicator.parquet (step 33)
Outputs: clean_data/tx_zcta_daily_panel.parquet (in place, +3 cols)
         clean_data/tx_zcta_daily_panel.csv (only with --csv; ~3+ GB)
         clean_data/tx_cz_daily_panel.parquet (in place, +3 cols)
         clean_data/tx_cz_daily_panel.csv (in place, unless --no-csv)
Author: EK  Date: 2026-08-29
===========================================================
"""

import argparse
import sys
import time
from pathlib import Path

import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

ZCTA_PANEL_PARQUET = Path(cfg["output_health"]["panel_parquet"])
ZCTA_PANEL_CSV     = Path(cfg["output_health"]["panel_csv"])
CZ_PANEL_PARQUET   = Path(cfg["output_cz_health"]["cz_panel_parquet"])
CZ_PANEL_CSV       = Path(cfg["output_cz_health"]["cz_panel_csv"])

ZCTA_INDICATOR = Path(cfg["output_cities"]["city_zcta_indicator_parquet"])
CZ_INDICATOR   = Path(cfg["output_cities"]["city_cz_indicator_parquet"])

NEW_COLS = ["in_austin", "in_dallas", "in_san_antonio"]

LOG_DIR = Path("logs")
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


def join_indicator(panel_path: Path, key_col: str, indicator_path: Path,
                    force: bool, label: str) -> pd.DataFrame:
    log(f"\n>> {label}")
    log(f"  Loading panel: {panel_path}")
    panel = pd.read_parquet(panel_path)
    panel[key_col] = panel[key_col].astype(str)
    panel["date"] = pd.to_datetime(panel["date"])
    n_rows = len(panel)
    log(f"  {n_rows:,} rows, {panel.shape[1]} cols")

    already_joined = [c for c in NEW_COLS if c in panel.columns]
    if already_joined and not force:
        stop(f"{panel_path} already has {already_joined}. Pass --force to redo the join.")
    if already_joined:
        log(f"  --force: dropping existing {already_joined} before re-joining")
        panel = panel.drop(columns=already_joined)

    log(f"  Loading indicator: {indicator_path}")
    indicator = pd.read_parquet(indicator_path)
    indicator[key_col] = indicator[key_col].astype(str)
    indicator["date"] = pd.to_datetime(indicator["date"])
    expected_true = {c: int(indicator[c].sum()) for c in NEW_COLS}

    panel = panel.merge(indicator[[key_col, "date"] + NEW_COLS], on=[key_col, "date"], how="left")
    if len(panel) != n_rows:
        stop(f"Join blow-up: row count changed {n_rows:,} -> {len(panel):,}.")
    log(f"  Tripwire OK: row count unchanged ({len(panel):,}).")

    for c in NEW_COLS:
        panel[c] = panel[c].infer_objects(copy=False).fillna(False).astype(bool)
        actual_true = int(panel[c].sum())
        if actual_true != expected_true[c]:
            stop(f"{c}: {actual_true:,} True rows after join, expected {expected_true[c]:,} "
                 f"(computed independently from the indicator file). Join is dropping or "
                 f"duplicating matches.")
        log(f"  Tripwire OK: {c} True count matches indicator file exactly ({actual_true:,}).")

    panel = panel.sort_values([key_col, "date"]).reset_index(drop=True)
    return panel


def main():
    ap = argparse.ArgumentParser(description="Step 34: join city indicators onto the finished panels.")
    ap.add_argument("--force", action="store_true",
                     help="re-run the join even if in_austin/in_dallas/in_san_antonio already exist")
    ap.add_argument("--csv", action="store_true",
                     help="also write tx_zcta_daily_panel.csv (~3+ GB, matches step 16's --csv flag)")
    ap.add_argument("--no-csv", action="store_true",
                     help="skip rewriting tx_cz_daily_panel.csv (written by default, matches step 18)")
    args = ap.parse_args()

    global _LOG_FH
    log_path = LOG_DIR / f"step34_{time.strftime('%Y%m%d_%H%M%S')}.log"
    _LOG_FH = open(log_path, "w", encoding="utf-8")

    print("=" * 55)
    print("  Step 34: Join City Indicators onto Finished Panels")
    print("=" * 55)
    log("=" * 55)
    log("  Step 34: Join City Indicators onto Finished Panels")
    log("=" * 55)

    for p in (ZCTA_PANEL_PARQUET, CZ_PANEL_PARQUET, ZCTA_INDICATOR, CZ_INDICATOR):
        if not p.exists():
            stop(f"{p} not found.")

    # ── ZCTA panel ────────────────────────────────────────────
    zcta_panel = join_indicator(ZCTA_PANEL_PARQUET, "zcta5", ZCTA_INDICATOR, args.force, "ZCTA panel")
    zcta_panel.to_parquet(ZCTA_PANEL_PARQUET, index=False)
    size_mb = ZCTA_PANEL_PARQUET.stat().st_size / 1e6
    log(f"  Wrote {ZCTA_PANEL_PARQUET} ({len(zcta_panel):,} rows, {zcta_panel.shape[1]} cols, {size_mb:.1f} MB)")
    if args.csv:
        zcta_panel.to_csv(ZCTA_PANEL_CSV, index=False)
        log(f"  Wrote {ZCTA_PANEL_CSV} ({ZCTA_PANEL_CSV.stat().st_size/1e6:.0f} MB) -- flagged: >1 GB output")
    else:
        log("  Skipped ZCTA CSV output (pass --csv to write it; ~3+ GB).")

    # ── CZ panel ──────────────────────────────────────────────
    cz_panel = join_indicator(CZ_PANEL_PARQUET, "cz_id", CZ_INDICATOR, args.force, "CZ panel")
    cz_panel.to_parquet(CZ_PANEL_PARQUET, index=False)
    size_mb = CZ_PANEL_PARQUET.stat().st_size / 1e6
    log(f"  Wrote {CZ_PANEL_PARQUET} ({len(cz_panel):,} rows, {cz_panel.shape[1]} cols, {size_mb:.1f} MB)")
    if not args.no_csv:
        cz_panel.to_csv(CZ_PANEL_CSV, index=False)
        log(f"  Wrote {CZ_PANEL_CSV} ({CZ_PANEL_CSV.stat().st_size/1e6:.1f} MB)")
    else:
        log("  Skipped CZ CSV output (--no-csv passed).")

    log("\n  Reminder: in_austin/in_dallas/in_san_antonio on the CZ panel flag the ENTIRE")
    log("  commuting zone, not just the city (plan §1.5) -- use the ZCTA panel's columns")
    log("  for anything treatment-adjacent.")
    log("\nStep 34 complete.")
    _LOG_FH.close()


if __name__ == "__main__":
    main()
