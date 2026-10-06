"""
16_build_zcta_health_panel.py
===========================================================
Step 16: Join the Step-15 visit-count table onto the existing
ZCTA x day weather panel, producing the deliverable panel with
four new visit-count columns. Never modifies or overwrites
clean_data/tx_zcta_daily_weather.*.

This is the ZCTA mirror of 18_build_cz_health_panel.py, and the
single place the deliverable tx_zcta_daily_panel.parquet is written.
Every weather variable — ppt, tmax, tmin, tmean, tdmean, rh_mean,
vpd_mean — is already present on the step-13 weather panel and is
carried through here in one pass; there is no separate precipitation
merge step downstream.

Zero vs missing (plan §4.3): a date inside a dataset's coverage
interval (union of that dataset's file date ranges, derived here
from source_profile.csv) with no bills recorded is a true zero;
a date outside every coverage interval is left <NA> — in
particular ALL of 2020 is <NA> for visits_prof_home/fac, since
professional data has no 2020 rows (plan §1.2).

Inputs:  clean_data/tx_zcta_daily_weather.parquet
         intermediate_data/health_visits/visit_counts_long.parquet
         intermediate_data/health_visits/source_profile.csv
Outputs: clean_data/tx_zcta_daily_panel.parquet
         clean_data/tx_zcta_daily_panel.csv (only with --csv)
         intermediate_data/health_visits/unmatched_zips.csv
Author: EK  Date: 2026-08-20  (ppt folded in 2026-08-28)
===========================================================
"""

import argparse
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

OUT_ZCTA     = cfg["output_zcta"]
OUT_HEALTH   = cfg["output_health"]

WEATHER_PANEL  = Path(OUT_ZCTA["zcta_panel_parquet"])
SOURCE_PROFILE = Path(OUT_HEALTH["source_profile"])
COUNTS_PARQUET = Path(OUT_HEALTH["counts_parquet"])
UNMATCHED_CSV  = Path(OUT_HEALTH["unmatched_csv"])
PANEL_PARQUET  = Path(OUT_HEALTH["panel_parquet"])
PANEL_CSV      = Path(OUT_HEALTH["panel_csv"])

ZCTA_ERAS   = cfg["zcta"]["eras"]
PANEL_START = pd.Timestamp(min(e["start"] for e in ZCTA_ERAS))
PANEL_END   = pd.Timestamp(max(e["end"] for e in ZCTA_ERAS))

# Texas ZIP prefixes (plan §4.4) — diagnostic labeling only.
TX_ZIP_PREFIXES = ("733",) + tuple(f"{p}" for p in range(750, 800)) + ("885",)

UNMATCHED_RATE_THRESHOLD = 0.05

# All four series exceed the naive 5% threshold except inst/home. Diagnosed
# on the full run (2026-08-21, user-approved) via unmatched_zips.csv joined
# against zcta_meta.csv's per-vintage ZCTA sets: ~80-90% of each series'
# unmatched visits are ZIPs that are never a Census ZCTA in any vintage
# (non-geographic PO-Box/unique ZIPs on the claim — e.g. 75284, 77555 UTMB
# Galveston — no crosswalk would fix these), and the remaining ~10-20% is a
# genuine artifact of the panel's fixed-geography design (plan/root
# CLAUDE.md): ZCTA boundaries changed between the 2010 and 2020 census
# vintages, so a ZCTA that exists only in zcta520 (e.g. 75033 Frisco-area
# growth, 78540/78599 Rio Grande Valley) can never match a pre-2020 visit
# date. Neither cause is a pipeline bug or fixable by a UDS/HUD crosswalk,
# so all four series are warning-only (still recorded, still reported) —
# see the run report for the exact per-series breakdown.
WARN_ONLY = {("inst", "fac"), ("prof", "home"), ("prof", "fac")}

COUNT_COLS = {
    ("inst", "home"): "visits_inst_home",
    ("inst", "fac"):  "visits_inst_fac",
    ("prof", "home"): "visits_prof_home",
    ("prof", "fac"):  "visits_prof_fac",
}


def stop(msg):
    print(f"\n*** STOP: {msg} ***", file=sys.stderr)
    sys.exit(1)


def log(msg):
    print(f"  {msg}", flush=True)


def is_tx_zip(zip5: pd.Series) -> pd.Series:
    return zip5.str.startswith(TX_ZIP_PREFIXES)


def coverage_intervals(profile: pd.DataFrame, dataset: str):
    """Union of a dataset's per-file [date_min, date_max] ranges (plan §3.3),
    derived from source_profile.csv rather than re-hardcoded."""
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


def main():
    ap = argparse.ArgumentParser(description="Step 16: build the ZCTA health-visit panel.")
    ap.add_argument("--csv", action="store_true", help="also write the ~3.2 GB CSV output")
    ap.add_argument("--force", action="store_true", help="overwrite existing panel output")
    args = ap.parse_args()

    if not args.force and PANEL_PARQUET.exists():
        stop(f"{PANEL_PARQUET} already exists. Pass --force to overwrite.")

    print("=" * 55)
    print("  Step 16: Build ZCTA Health-Visit Panel")
    print("=" * 55)

    # ── 1. Load ──────────────────────────────────────────────
    log(f"Loading weather panel: {WEATHER_PANEL}")
    weather = pd.read_parquet(WEATHER_PANEL)
    weather["zcta5"] = weather["zcta5"].astype(str)
    weather["date"] = pd.to_datetime(weather["date"])
    weather_cols = list(weather.columns)
    n_weather_rows = len(weather)
    log(f"  {n_weather_rows:,} rows, {len(weather_cols)} cols")

    log(f"Loading visit counts: {COUNTS_PARQUET}")
    counts = pd.read_parquet(COUNTS_PARQUET)
    counts["zip5"] = counts["zip5"].astype(str)
    counts["date"] = pd.to_datetime(counts["date"])

    log(f"Loading source profile: {SOURCE_PROFILE}")
    profile = pd.read_csv(SOURCE_PROFILE)

    # ── 2. Tripwire: counts table unique on (zip5,date,dataset,geo) ──
    dup = counts.duplicated(subset=["zip5", "date", "dataset", "geo"])
    if dup.any():
        stop(f"visit_counts_long.parquet has {dup.sum()} duplicate (zip5,date,dataset,geo) "
             f"rows — tripwire §6.3 failed.")
    log("Tripwire OK: counts table unique on (zip5, date, dataset, geo).")

    # ── 3. Coverage intervals per dataset (plan §3.3, §4.3) ──
    intervals = {ds: coverage_intervals(profile, ds) for ds in ["inst", "prof"]}
    for ds, ivs in intervals.items():
        log(f"Coverage intervals for {ds}: " + ", ".join(f"{lo.date()}..{hi.date()}" for lo, hi in ivs))

    prof_covers_2020 = in_any_interval(pd.Series([pd.Timestamp("2020-06-30")]), intervals["prof"]).iloc[0]
    if prof_covers_2020:
        stop("Professional coverage intervals unexpectedly cover 2020 — plan §1.2 "
             "assumption violated. Report to user.")
    log("Confirmed: professional coverage intervals exclude 2020 (plan §1.2).")

    # ── 4. Unmatched-ZIP accounting (plan §4.4) ──────────────
    panel_keys = weather[["zcta5", "date"]].drop_duplicates()
    panel_key_set = set(zip(panel_keys["zcta5"], panel_keys["date"]))

    unmatched_rows = []
    match_stats = []
    wide_pieces = {}

    for (dataset, geo), col_name in COUNT_COLS.items():
        sub = counts[(counts["dataset"] == dataset) & (counts["geo"] == geo)].copy()
        sub_intervals = intervals[dataset]

        keys = list(zip(sub["zip5"], sub["date"]))
        matched_mask = np.array([k in panel_key_set for k in keys])

        # Precedence (most to least specific): date_out_of_coverage >
        # date_out_of_panel_range > tx_zip_no_zcta > out_of_state. The first
        # two are defensive — Step 15 already restricts counted rows to
        # dates within the panel window and drawn from that dataset's own
        # coverage, so in practice every unmatched TX row lands in
        # tx_zip_no_zcta — but kept explicit in case that invariant changes.
        tx = is_tx_zip(sub["zip5"])
        date_beyond_panel = (sub["date"] < PANEL_START) | (sub["date"] > PANEL_END)
        out_of_coverage = tx & ~date_beyond_panel & ~in_any_interval(sub["date"], sub_intervals)

        reason = pd.Series("out_of_state", index=sub.index, dtype=object)
        reason[tx] = "tx_zip_no_zcta"
        reason[date_beyond_panel] = "date_out_of_panel_range"
        reason[out_of_coverage] = "date_out_of_coverage"

        unmatched = sub.loc[~matched_mask].copy()
        unmatched["reason"] = reason.loc[~matched_mask]
        if not unmatched.empty:
            grp = (unmatched.groupby(["zip5", "dataset", "geo", "reason"])["n_visits"]
                   .sum().reset_index().rename(columns={"n_visits": "n_visits_total"}))
            unmatched_rows.append(grp)

        n_tx_no_zcta = int((reason.loc[~matched_mask] == "tx_zip_no_zcta").sum())
        n_tx_matched = int(matched_mask.sum())
        pct_unmatched_tx = (100 * n_tx_no_zcta / (n_tx_matched + n_tx_no_zcta)
                             if (n_tx_matched + n_tx_no_zcta) else 0.0)
        match_stats.append({"dataset": dataset, "geo": geo,
                             "n_matched": n_tx_matched, "n_tx_zip_no_zcta": n_tx_no_zcta,
                             "pct_unmatched_tx": round(pct_unmatched_tx, 3)})
        log(f"  {dataset}/{geo}: matched={n_tx_matched:,}  tx_zip_no_zcta={n_tx_no_zcta:,}  "
            f"pct_unmatched_tx={pct_unmatched_tx:.3f}%")
        if pct_unmatched_tx > UNMATCHED_RATE_THRESHOLD * 100:
            msg = (f"{dataset}/{geo}: pct_unmatched_tx={pct_unmatched_tx:.2f}% exceeds "
                   f"{UNMATCHED_RATE_THRESHOLD*100:.0f}% threshold (plan §1.9).")
            if (dataset, geo) in WARN_ONLY:
                log(f"  *** WARN (non-fatal, user-approved 2026-08-21): {msg} Known weak field "
                    f"(plan §1.5: Facility Postal Code 54% missing / often a billing address) — "
                    f"proceeding, caveat carried into the run report.")
            else:
                stop(f"{msg} Stop and report — a UDS/HUD ZIP->ZCTA crosswalk would be a "
                     f"separate, user-approved task.")

        matched = sub.loc[matched_mask, ["zip5", "date", "n_visits"]].rename(
            columns={"zip5": "zcta5", "n_visits": col_name})
        wide_pieces[col_name] = matched

    if unmatched_rows:
        unmatched_df = pd.concat(unmatched_rows, ignore_index=True)
    else:
        unmatched_df = pd.DataFrame(columns=["zip5", "dataset", "geo", "reason", "n_visits_total"])
    unmatched_df.to_csv(UNMATCHED_CSV, index=False)
    log(f"Wrote {UNMATCHED_CSV} ({len(unmatched_df)} rows)")

    # ── 5. Pivot + left-join (plan §4.2) ──────────────────────
    panel = weather.copy()
    for col_name, matched in wide_pieces.items():
        before = len(panel)
        panel = panel.merge(matched, on=["zcta5", "date"], how="left")
        if len(panel) != before:
            stop(f"Join blow-up while attaching {col_name}: row count changed "
                 f"{before:,} -> {len(panel):,}. Tripwire §6.4 failed.")
    if len(panel) != n_weather_rows:
        stop(f"Panel row count changed: {n_weather_rows:,} -> {len(panel):,}. Tripwire §6.4 failed.")
    log(f"Tripwire OK: panel row count unchanged by join ({len(panel):,}).")

    # ── 6. Zero vs missing, per dataset independently (plan §4.3) ──
    for dataset in ["inst", "prof"]:
        covered = in_any_interval(panel["date"], intervals[dataset])
        panel[f"{dataset}_covered"] = covered
        for geo in ["home", "fac"]:
            col_name = COUNT_COLS[(dataset, geo)]
            vals = panel[col_name]

            # A real matched visit count on a date outside the dataset's own
            # coverage interval should be impossible (coverage is derived
            # from the same rows), but if it happened the NA-fill below
            # would silently discard it — stop rather than paper over it.
            leaked = (~covered) & vals.notna()
            if leaked.any():
                stop(f"{col_name}: {int(leaked.sum())} matched visit rows fall outside "
                     f"{dataset}'s coverage interval — data would be silently dropped to "
                     f"<NA>. Report to user.")

            vals = vals.where(~(covered & vals.isna()), 0)
            vals = vals.where(covered, pd.NA)
            panel[col_name] = vals.astype("Int32")

    n_2020 = (panel["date"].dt.year == 2020).sum()
    n_2020_prof_na = (panel.loc[panel["date"].dt.year == 2020, "visits_prof_home"].isna()).sum()
    if n_2020 and n_2020_prof_na != n_2020:
        stop("Not all 2020 rows have <NA> for visits_prof_home — plan §1.2/§4.3 violated.")
    log(f"Confirmed: all {n_2020:,} 2020 rows are <NA> for visits_prof_home/fac.")

    # ── 7. Column order (plan §4.5) ───────────────────────────
    new_cols = ["visits_inst_home", "visits_inst_fac", "visits_prof_home", "visits_prof_fac",
                "inst_covered", "prof_covered"]
    panel = panel[weather_cols + new_cols]

    # ── 8. Write ───────────────────────────────────────────────
    PANEL_PARQUET.parent.mkdir(parents=True, exist_ok=True)
    panel.to_parquet(PANEL_PARQUET, index=False)
    size_mb = PANEL_PARQUET.stat().st_size / 1e6
    log(f"Wrote {PANEL_PARQUET} ({len(panel):,} rows, {size_mb:.0f} MB)")

    if args.csv:
        panel.to_csv(PANEL_CSV, index=False)
        size_mb = PANEL_CSV.stat().st_size / 1e6
        log(f"Wrote {PANEL_CSV} ({size_mb:.0f} MB) — flagged: >1 GB output (.claude/CLAUDE.md)")
    else:
        log("Skipped CSV output (pass --csv to write it; ~3.2 GB, flagged as >1 GB).")

    print("\n  Match-rate summary:")
    print(pd.DataFrame(match_stats).to_string(index=False))
    print("\nStep 16 complete.")


if __name__ == "__main__":
    main()
