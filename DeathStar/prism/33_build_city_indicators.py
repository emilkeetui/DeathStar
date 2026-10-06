"""
33_build_city_indicators.py
===========================================================
Step 33: Build standalone city-membership indicator tables,
joinable onto the existing CZ and ZCTA weather+health panels by
(zcta5, date) / (cz_id, date). Follow-up to
PLAN_city_treatment_geography.md, requested directly by the user
after step 32 validated the crosswalks.

This is geography membership ONLY: a ZCTA/CZ is flagged True on a
given day if it was a member of that city's crosswalk (steps
30-31) for the calendar year containing that day. It is NOT an
ordinance treatment indicator — no effective/repeal dates are
applied. Austin/Dallas ordinance years are documented but not exact
dates, and San Antonio's date (2023-08-31, DeathStar/.claude/CLAUDE.md)
sits one day before the HB2127 statewide repeal (2023-09-01);
resolving that is out of scope here per explicit user instruction
(2026-08-28) — build the membership flag only, not city_ord.

Written as SEPARATE files rather than columns added to
tx_zcta_daily_panel.parquet / tx_cz_daily_panel.parquet: those
panels' build scripts are mid-edit by a concurrent session (git
status at the time of PLAN_city_treatment_geography.md), so this
step reads them read-only (for date range/keys) and does not modify
them (user instruction, 2026-08-28).

The CZ indicator is close to meaningless as a treatment flag (plan
§1.5 — each city is 2.9-4.1% of its CZ's area, so the flag is True
for the whole CZ, not just where the city is). It is still written
because the health panel is CZ-grained and the user asked for both;
see the runtime warning this script prints/logs for each city.

Inputs:  clean_data/city_cz_xwalk.csv, city_zcta_xwalk.csv (steps 30-31)
         clean_data/tx_zcta_daily_panel.parquet (read-only, date range only)
         clean_data/tx_cz_daily_panel.parquet (read-only, date range only)
Outputs: clean_data/city_zcta_indicator.csv / .parquet
         clean_data/city_cz_indicator.csv / .parquet
Author: EK  Date: 2026-08-28
===========================================================
"""

import sys
import time
from pathlib import Path

import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

CZ_XWALK   = Path(cfg["output_cities"]["city_cz_xwalk_csv"])
ZCTA_XWALK = Path(cfg["output_cities"]["city_zcta_xwalk_csv"])
ZCTA_PANEL = Path(cfg["output_health"]["panel_parquet"])
CZ_PANEL   = Path(cfg["output_cz_health"]["cz_panel_parquet"])

OUT_ZCTA_IND_CSV     = Path(cfg["output_cities"]["city_zcta_indicator_csv"])
OUT_ZCTA_IND_PARQUET = Path(cfg["output_cities"]["city_zcta_indicator_parquet"])
OUT_CZ_IND_CSV       = Path(cfg["output_cities"]["city_cz_indicator_csv"])
OUT_CZ_IND_PARQUET   = Path(cfg["output_cities"]["city_cz_indicator_parquet"])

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


print("=" * 55)
print("  Step 33: City Membership Indicators (geography only)")
print("=" * 55)

log_path = LOG_DIR / f"step33_{time.strftime('%Y%m%d_%H%M%S')}.log"
_LOG_FH = open(log_path, "w", encoding="utf-8")
log("=" * 55)
log("  Step 33: City Membership Indicators (geography only)")
log("=" * 55)

for p in (OUT_ZCTA_IND_CSV, OUT_ZCTA_IND_PARQUET, OUT_CZ_IND_CSV, OUT_CZ_IND_PARQUET):
    if p.exists():
        stop(f"Output already exists ({p}). Per .claude/CLAUDE.md, "
             "do not overwrite without confirming with the user.")

for p in (CZ_XWALK, ZCTA_XWALK, ZCTA_PANEL, CZ_PANEL):
    if not p.exists():
        stop(f"{p} not found.")

# ── Panel date ranges (read-only — keeps this joinable without touching the panels) ──
zcta_panel_dates = pd.read_parquet(ZCTA_PANEL, columns=["date"])["date"]
cz_panel_dates = pd.read_parquet(CZ_PANEL, columns=["date"])["date"]
ZCTA_MIN, ZCTA_MAX = zcta_panel_dates.min(), zcta_panel_dates.max()
CZ_MIN, CZ_MAX = cz_panel_dates.min(), cz_panel_dates.max()
log(f"\n  ZCTA panel date range: {ZCTA_MIN.date()} .. {ZCTA_MAX.date()}")
log(f"  CZ panel date range  : {CZ_MIN.date()} .. {CZ_MAX.date()}")

CITY_COLS = {"Austin": "in_austin", "Dallas": "in_dallas", "San Antonio": "in_san_antonio"}


def expand_to_daily(xwalk: pd.DataFrame, key_col: str, panel_min, panel_max) -> pd.DataFrame:
    """One row per (key, date, city_name) for every day in each city analysis-year,
    clipped to the panel's actual date coverage."""
    parts = []
    for _, r in xwalk[[key_col, "city_name", "analysis_year"]].drop_duplicates().iterrows():
        year_start = pd.Timestamp(f"{int(r['analysis_year'])}-01-01")
        year_end = pd.Timestamp(f"{int(r['analysis_year'])}-12-31")
        start = max(year_start, panel_min)
        end = min(year_end, panel_max)
        if start > end:
            continue
        dates = pd.date_range(start, end, freq="D")
        parts.append(pd.DataFrame({key_col: r[key_col], "date": dates, "city_name": r["city_name"]}))
    return pd.concat(parts, ignore_index=True)


def build_wide_indicator(long_df: pd.DataFrame, key_col: str) -> pd.DataFrame:
    wide = (long_df.assign(flag=True)
            .pivot_table(index=[key_col, "date"], columns="city_name", values="flag",
                          aggfunc="max", fill_value=False))
    wide = wide.reindex(columns=list(CITY_COLS.keys()), fill_value=False)
    wide.columns = [CITY_COLS[c] for c in wide.columns]
    wide = wide.reset_index()
    for col in CITY_COLS.values():
        wide[col] = wide[col].astype(bool)
    return wide.sort_values([key_col, "date"]).reset_index(drop=True)


# ── ZCTA indicator ───────────────────────────────────────
log("\n>> ZCTA indicator")
zcta_xwalk = pd.read_csv(ZCTA_XWALK, dtype={"zcta5": str})
zcta_long = expand_to_daily(zcta_xwalk, "zcta5", ZCTA_MIN, ZCTA_MAX)
zcta_wide = build_wide_indicator(zcta_long, "zcta5")

log(f"  {len(zcta_wide):,} (zcta5, date) rows across "
    f"{zcta_wide['zcta5'].nunique()} distinct ZCTAs")
for city, col in CITY_COLS.items():
    n = zcta_wide[col].sum()
    n_zcta = zcta_wide.loc[zcta_wide[col], "zcta5"].nunique()
    log(f"    {col:16s}: {n:,} True rows ({n_zcta} ZCTAs)")

zcta_wide.to_csv(OUT_ZCTA_IND_CSV, index=False)
zcta_wide.to_parquet(OUT_ZCTA_IND_PARQUET, index=False)
log(f"  Saved: {OUT_ZCTA_IND_CSV}")
log(f"  Saved: {OUT_ZCTA_IND_PARQUET}")

# ── CZ indicator ──────────────────────────────────────────
log("\n>> CZ indicator")
cz_xwalk = pd.read_csv(CZ_XWALK, dtype={"cz_id": str})
cz_long = expand_to_daily(cz_xwalk, "cz_id", CZ_MIN, CZ_MAX)
cz_wide = build_wide_indicator(cz_long, "cz_id")

log(f"  {len(cz_wide):,} (cz_id, date) rows across {cz_wide['cz_id'].nunique()} distinct CZs")
for city, col in CITY_COLS.items():
    n = cz_wide[col].sum()
    ids = sorted(cz_wide.loc[cz_wide[col], "cz_id"].unique())
    log(f"    {col:16s}: {n:,} True rows (cz_id={ids})")
log("  WARNING: the CZ flags are True for the ENTIRE commuting zone on every "
    "included day, not just the city itself — each city is only 2.9-4.1% of "
    "its CZ's land area (plan §1.5). Do not use in_austin/in_dallas/"
    "in_san_antonio on the CZ panel as a proxy for 'the city is treated'; "
    "use the ZCTA indicator for that.")

cz_wide.to_csv(OUT_CZ_IND_CSV, index=False)
cz_wide.to_parquet(OUT_CZ_IND_PARQUET, index=False)
log(f"  Saved: {OUT_CZ_IND_CSV}")
log(f"  Saved: {OUT_CZ_IND_PARQUET}")

log("\nDone. Join onto tx_zcta_daily_panel.parquet by (zcta5, date) or "
    "tx_cz_daily_panel.parquet by (cz_id, date); rows absent from these "
    "indicator files are not in any of the three cities that day.")
_LOG_FH.close()
