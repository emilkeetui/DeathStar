"""
18_build_cz_health_panel.py
===========================================================
Step 18: Build the commuting-zone x day health-visit panel.
Re-maps the existing Step-15 visit-count table (visit_counts_long.parquet)
onto CZs via a ZIP5 -> CZ crosswalk built from zcta_meta.csv, aggregates
to (cz_id, date, dataset, geo), and left-joins the four resulting wide
count columns onto the existing tx_cz_daily_weather.parquet. Never
modifies or overwrites tx_cz_daily_weather.*, tx_zcta_daily_weather.*,
or tx_zcta_daily_panel.*. Does not re-run Step 15.

The crosswalk is a vintage-union, fixed mapping (zcta520 first, zcta510
fallback) applied uniformly across 2010-2026, matching how the CZ weather
panel treats geography as fixed (plan §1.1, §3.2) -- unlike the ZCTA
panel, which is era-partitioned. This lets the CZ panel recover visits
from ZIPs that are a ZCTA in only one census vintage.

Counts are SUMMED across the ZIPs in a CZ (extensive counts), which is
deliberately different from the weather variables in 04c_build_cz_panel.py,
which are area-weighted MEANS.

Zero vs missing (plan §3.5): a date inside a dataset's coverage interval
(union of that dataset's file date ranges, from source_profile.csv) with
no bills recorded is a true zero; a date outside every coverage interval
is left <NA> -- in particular ALL of 2020 is <NA> for
visits_prof_home/fac, since professional data has no 2020 rows.

Inputs:  clean_data/tx_cz_daily_weather.parquet
         clean_data/zcta_meta.csv
         clean_data/cz_meta.csv
         intermediate_data/health_visits/visit_counts_long.parquet
         intermediate_data/health_visits/source_profile.csv
Outputs: intermediate_data/health_visits/zip5_to_cz.csv
         intermediate_data/health_visits/cz_unmatched_zips.csv
         clean_data/tx_cz_daily_panel.parquet
         clean_data/tx_cz_daily_panel.csv (unless --no-csv)
Author: EK  Date: 2026-08-22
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

OUT_CZ       = cfg["output_cz_health"]
OUT_HEALTH   = cfg["output_health"]

WEATHER_PANEL  = Path(cfg["output"]["panel_parquet"])
CZ_META        = Path(cfg["output"]["cz_meta_csv"])
ZCTA_META      = Path(cfg["output_zcta"]["zcta_meta_csv"])
SOURCE_PROFILE = Path(OUT_HEALTH["source_profile"])
COUNTS_PARQUET = Path(OUT_HEALTH["counts_parquet"])

ZIP5_TO_CZ_CSV = Path(OUT_CZ["zip5_to_cz_csv"])
CZ_UNMATCHED_CSV = Path(OUT_CZ["cz_unmatched_csv"])
PANEL_PARQUET  = Path(OUT_CZ["cz_panel_parquet"])
PANEL_CSV      = Path(OUT_CZ["cz_panel_csv"])

# Texas ZIP prefixes (plan §3.4) — diagnostic labeling only.
TX_ZIP_PREFIXES = ("733",) + tuple(f"{p}" for p in range(750, 800)) + ("885",)

# Published ZCTA-panel unmatched rates (CAVEATS_zcta_health_visits.md §5),
# the comparison target for plan §3.4's inequality tripwire.
ZCTA_UNMATCHED_RATE = {
    ("inst", "home"): 1.95,
    ("inst", "fac"):  5.08,
    ("prof", "home"): 6.25,
    ("prof", "fac"):  8.23,
}

CONFLICT_VOLUME_THRESHOLD_PCT = 0.5

COUNT_COLS = {
    ("inst", "home"): "visits_inst_home",
    ("inst", "fac"):  "visits_inst_fac",
    ("prof", "home"): "visits_prof_home",
    ("prof", "fac"):  "visits_prof_fac",
}

# Expected visit_counts_long.parquet totals (plan §1.2) — asserted on load;
# a mismatch means Step 15 was re-run with different inputs.
EXPECTED_TOTALS = {
    ("inst", "home"): 3_477_347,
    ("inst", "fac"):  1_322_717,
    ("prof", "home"): 38_753_875,
    ("prof", "fac"):  38_752_407,
}


def stop(msg):
    print(f"\n*** STOP: {msg} ***", file=sys.stderr)
    sys.exit(1)


def log(msg):
    print(f"  {msg}", flush=True)


def is_tx_zip(zip5: pd.Series) -> pd.Series:
    return zip5.str.startswith(TX_ZIP_PREFIXES)


def coverage_intervals(profile: pd.DataFrame, dataset: str):
    """Union of a dataset's per-file [date_min, date_max] ranges, derived
    from source_profile.csv. Copied verbatim from 16_build_zcta_health_panel.py."""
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


def build_crosswalk(zcta_meta: pd.DataFrame, cz_meta: pd.DataFrame) -> pd.DataFrame:
    """Vintage-union, fixed ZIP5 -> CZ crosswalk (plan §3.2): zcta520
    assignment first, zcta510 fallback for ZCTAs absent from zcta520."""
    zm520 = zcta_meta[zcta_meta["zcta_vintage"] == "zcta520"].set_index("zcta5")
    zm510 = zcta_meta[zcta_meta["zcta_vintage"] == "zcta510"].set_index("zcta5")

    all_zips = pd.Index(sorted(set(zm510.index) | set(zm520.index)), name="zip5")

    xw = pd.DataFrame(index=all_zips)
    xw["cz_id"] = zm520["cz_id"].reindex(all_zips)
    xw["cz_name"] = zm520["cz_name"].reindex(all_zips)
    xw["source_vintage"] = np.where(xw["cz_id"].notna(), "zcta520", None)

    need_fallback = xw["cz_id"].isna()
    xw.loc[need_fallback, "cz_id"] = zm510["cz_id"].reindex(all_zips)[need_fallback]
    xw.loc[need_fallback, "cz_name"] = zm510["cz_name"].reindex(all_zips)[need_fallback]
    xw.loc[need_fallback, "source_vintage"] = "zcta510"

    both = zm510.index.intersection(zm520.index)
    conflict_zips = both[zm510.loc[both, "cz_id"].to_numpy() != zm520.loc[both, "cz_id"].to_numpy()]
    xw["vintage_conflict"] = xw.index.isin(conflict_zips)

    xw = xw.reset_index()
    xw["cz_id"] = xw["cz_id"].astype(str)

    # Tripwire §5.2: 1,999 rows, unique on zip5, no missing cz_id, all 49
    # CZs present, every cz_id present in cz_meta.csv.
    if len(xw) != 1999:
        stop(f"Crosswalk has {len(xw)} rows, expected 1,999 (plan §1.3).")
    if xw["zip5"].duplicated().any():
        stop("Crosswalk zip5 is not unique.")
    if xw["cz_id"].isna().any() or (xw["cz_id"] == "None").any():
        stop("Crosswalk has missing cz_id.")
    cz_meta_ids = set(cz_meta["cz_id"].astype(str))
    xw_ids = set(xw["cz_id"])
    if xw_ids != cz_meta_ids:
        missing = cz_meta_ids - xw_ids
        extra = xw_ids - cz_meta_ids
        stop(f"Crosswalk CZ set mismatch vs cz_meta.csv. Missing={missing} Extra={extra}")
    log(f"Tripwire OK: crosswalk has 1,999 rows, unique zip5, all 49 CZs present.")

    return xw, conflict_zips, zm510, zm520


def main():
    ap = argparse.ArgumentParser(description="Step 18: build the CZ health-visit panel.")
    ap.add_argument("--force", action="store_true", help="overwrite existing panel output")
    ap.add_argument("--no-csv", action="store_true", help="skip writing the CSV output")
    args = ap.parse_args()

    if not args.force and PANEL_PARQUET.exists():
        stop(f"{PANEL_PARQUET} already exists. Pass --force to overwrite.")

    print("=" * 55)
    print("  Step 18: Build CZ Health-Visit Panel")
    print("=" * 55)

    # ── 1. Load ──────────────────────────────────────────────
    log(f"Loading CZ weather panel: {WEATHER_PANEL}")
    weather = pd.read_parquet(WEATHER_PANEL)
    weather["cz_id"] = weather["cz_id"].astype(str)
    weather["date"] = pd.to_datetime(weather["date"])
    weather_cols = list(weather.columns)
    n_weather_rows = len(weather)
    log(f"  {n_weather_rows:,} rows, {len(weather_cols)} cols")
    assert weather["cz_id"].dtype == object, "weather cz_id must be object dtype (tripwire §5.7)"

    log(f"Loading visit counts: {COUNTS_PARQUET}")
    counts = pd.read_parquet(COUNTS_PARQUET)
    counts["zip5"] = counts["zip5"].astype(str)
    counts["date"] = pd.to_datetime(counts["date"])

    # ── 2. Tripwire §5.1: counts totals match plan §1.2 exactly ──
    totals = counts.groupby(["dataset", "geo"])["n_visits"].sum()
    for key, expected in EXPECTED_TOTALS.items():
        actual = int(totals.get(key, 0))
        if actual != expected:
            stop(f"visit_counts_long.parquet total for {key} is {actual:,}, expected "
                 f"{expected:,} (plan §1.2). Step 15 may have been re-run — stop and report.")
    log("Tripwire OK: visit_counts_long.parquet totals match plan §1.2 exactly.")

    log(f"Loading source profile: {SOURCE_PROFILE}")
    profile = pd.read_csv(SOURCE_PROFILE)

    log(f"Loading zcta_meta.csv: {ZCTA_META}")
    zcta_meta = pd.read_csv(ZCTA_META, dtype={"zcta5": str, "cz_id": str})

    log(f"Loading cz_meta.csv: {CZ_META}")
    cz_meta = pd.read_csv(CZ_META, dtype={"cz_id": str})

    # ── 3. Build ZIP5 -> CZ crosswalk (plan §3.2) ─────────────
    xw, conflict_zips, zm510, zm520 = build_crosswalk(zcta_meta, cz_meta)
    assert xw["cz_id"].dtype == object, "crosswalk cz_id must be object dtype (tripwire §5.7)"

    ZIP5_TO_CZ_CSV.parent.mkdir(parents=True, exist_ok=True)
    xw.to_csv(ZIP5_TO_CZ_CSV, index=False)
    log(f"Wrote {ZIP5_TO_CZ_CSV} ({len(xw):,} rows)")

    # ── 4. Vintage-conflict volume (plan §3.2, tripwire §5.6) ──
    conflict_totals = (counts[counts["zip5"].isin(conflict_zips)]
                        .groupby("zip5")["n_visits"].sum())
    print("\n  12 vintage-conflict ZCTAs (zcta510 cz_id -> zcta520 cz_id, total visits all 4 series):")
    for z in sorted(conflict_zips):
        cz510 = zm510.loc[z, "cz_id"]
        cz520 = zm520.loc[z, "cz_id"]
        vol = int(conflict_totals.get(z, 0))
        print(f"    {z}: {cz510} -> {cz520}   total_visits={vol:,}")

    conflict_by_dg = (counts[counts["zip5"].isin(conflict_zips)]
                       .groupby(["dataset", "geo"])["n_visits"].sum())
    total_by_dg = counts.groupby(["dataset", "geo"])["n_visits"].sum()
    for key in COUNT_COLS:
        conflict_vol = int(conflict_by_dg.get(key, 0))
        total_vol = int(total_by_dg.get(key, 0))
        pct = 100 * conflict_vol / total_vol if total_vol else 0.0
        log(f"  {key}: conflict volume={conflict_vol:,} / total={total_vol:,} = {pct:.4f}%")
        if pct > CONFLICT_VOLUME_THRESHOLD_PCT:
            stop(f"{key}: vintage-conflict ZCTAs account for {pct:.2f}% of visits, exceeding "
                 f"{CONFLICT_VOLUME_THRESHOLD_PCT}% (plan §3.2). The tie-break is material — "
                 f"stop and report for user decision.")
    log(f"Tripwire OK: vintage-conflict ZCTAs carry <{CONFLICT_VOLUME_THRESHOLD_PCT}% of visits "
        f"in every dataset x geo.")

    # ── 5. Join crosswalk onto counts, aggregate (plan §3.3) ──
    assert counts["zip5"].dtype == object and xw["zip5"].dtype == object
    counts = counts.merge(xw[["zip5", "cz_id"]], on="zip5", how="left")
    assert counts["cz_id"].dtype == object, "counts cz_id must be object dtype after merge (tripwire §5.7)"

    matched = counts[counts["cz_id"].notna()]
    agg = (matched.groupby(["cz_id", "date", "dataset", "geo"], as_index=False)
           ["n_visits"].sum())
    if agg.duplicated(subset=["cz_id", "date", "dataset", "geo"]).any():
        stop("agg is not unique on (cz_id, date, dataset, geo) before pivoting — tripwire §5.3 failed.")
    log(f"Tripwire OK: agg unique on (cz_id, date, dataset, geo) ({len(agg):,} rows).")

    # ── 6. Unmatched accounting (plan §3.4) ───────────────────
    unmatched = counts[counts["cz_id"].isna()].copy()
    unmatched["reason"] = np.where(is_tx_zip(unmatched["zip5"]), "tx_zip_no_zcta", "out_of_state")
    if not unmatched.empty:
        unmatched_grp = (unmatched.groupby(["zip5", "dataset", "geo", "reason"])["n_visits"]
                          .sum().reset_index().rename(columns={"n_visits": "n_visits_total"}))
    else:
        unmatched_grp = pd.DataFrame(columns=["zip5", "dataset", "geo", "reason", "n_visits_total"])
    CZ_UNMATCHED_CSV.parent.mkdir(parents=True, exist_ok=True)
    unmatched_grp.to_csv(CZ_UNMATCHED_CSV, index=False)
    log(f"Wrote {CZ_UNMATCHED_CSV} ({len(unmatched_grp)} rows)")

    print("\n  CZ vs ZCTA-panel unmatched-TX rate comparison (plan §3.4):")
    match_stats = []
    wide_pieces = {}
    for (dataset, geo), col_name in COUNT_COLS.items():
        n_matched = int(((counts["dataset"] == dataset) & (counts["geo"] == geo)
                          & counts["cz_id"].notna()).sum())
        n_tx_no_zcta = int(((unmatched["dataset"] == dataset) & (unmatched["geo"] == geo)
                             & (unmatched["reason"] == "tx_zip_no_zcta")).sum())
        pct_unmatched_tx = (100 * n_tx_no_zcta / (n_matched + n_tx_no_zcta)
                             if (n_matched + n_tx_no_zcta) else 0.0)
        zcta_rate = ZCTA_UNMATCHED_RATE[(dataset, geo)]
        match_stats.append({"dataset": dataset, "geo": geo, "n_matched": n_matched,
                             "n_tx_zip_no_zcta": n_tx_no_zcta,
                             "cz_pct_unmatched_tx": round(pct_unmatched_tx, 3),
                             "zcta_pct_unmatched": zcta_rate})
        print(f"    {dataset}/{geo}: CZ={pct_unmatched_tx:.3f}%   ZCTA={zcta_rate:.2f}%")

        # Tripwire §5.5: CZ rate must be strictly lower than ZCTA rate.
        if pct_unmatched_tx >= zcta_rate:
            stop(f"{dataset}/{geo}: CZ pct_unmatched_tx={pct_unmatched_tx:.3f}% is NOT lower than "
                 f"the ZCTA panel's {zcta_rate:.2f}% — the union crosswalk should only ever recover "
                 f"visits, never lose them. Crosswalk is broken — stop and report (plan §3.4).")

        piece = (agg[(agg["dataset"] == dataset) & (agg["geo"] == geo)]
                  [["cz_id", "date", "n_visits"]].rename(columns={"n_visits": col_name}))
        wide_pieces[col_name] = piece
    log("Tripwire OK: every CZ pct_unmatched_tx is lower than its ZCTA-panel counterpart.")

    # ── 7. Left-join onto CZ weather panel (plan §3.5) ────────
    panel = weather.copy()
    for col_name, piece in wide_pieces.items():
        assert piece["cz_id"].dtype == object, f"{col_name} piece cz_id must be object dtype"
        before = len(panel)
        panel = panel.merge(piece, on=["cz_id", "date"], how="left")
        if len(panel) != before:
            stop(f"Join blow-up while attaching {col_name}: row count changed "
                 f"{before:,} -> {len(panel):,}. Tripwire §5.4 failed.")
        if len(panel) != n_weather_rows:
            stop(f"Panel row count changed: {n_weather_rows:,} -> {len(panel):,}. Tripwire §5.4 failed.")
    log(f"Tripwire OK: panel row count stayed exactly {len(panel):,} after every merge.")

    # ── 8. Zero vs missing, per dataset independently (plan §3.5) ──
    intervals = {ds: coverage_intervals(profile, ds) for ds in ["inst", "prof"]}
    for dataset in ["inst", "prof"]:
        covered = in_any_interval(panel["date"], intervals[dataset])
        panel[f"{dataset}_covered"] = covered
        for geo in ["home", "fac"]:
            col_name = COUNT_COLS[(dataset, geo)]
            vals = panel[col_name]

            leaked = (~covered) & vals.notna()
            if leaked.any():
                stop(f"{col_name}: {int(leaked.sum())} matched visit rows fall outside "
                     f"{dataset}'s coverage interval — data would be silently dropped to "
                     f"<NA>. Report to user.")

            vals = vals.where(~(covered & vals.isna()), 0)
            vals = vals.where(covered, pd.NA)
            panel[col_name] = vals.astype("Int32")

    n_2020 = (panel["date"].dt.year == 2020).sum()
    n_2020_prof_na = panel.loc[panel["date"].dt.year == 2020, "visits_prof_home"].isna().sum()
    if n_2020 and n_2020_prof_na != n_2020:
        stop("Not all 2020 rows have <NA> for visits_prof_home — plan §1.4 violated.")
    log(f"Confirmed: all {n_2020:,} 2020 rows are <NA> for visits_prof_home/fac.")

    # ── 9. Column order and write (plan §3.6) ─────────────────
    new_cols = ["visits_inst_home", "visits_inst_fac", "visits_prof_home", "visits_prof_fac",
                "inst_covered", "prof_covered"]
    panel = panel[weather_cols + new_cols]
    panel = panel.sort_values(["cz_id", "date"]).reset_index(drop=True)

    PANEL_PARQUET.parent.mkdir(parents=True, exist_ok=True)
    panel.to_parquet(PANEL_PARQUET, index=False)
    size_mb = PANEL_PARQUET.stat().st_size / 1e6
    log(f"Wrote {PANEL_PARQUET} ({len(panel):,} rows, {panel.shape[1]} cols, {size_mb:.1f} MB)")

    if not args.no_csv:
        panel.to_csv(PANEL_CSV, index=False)
        size_mb = PANEL_CSV.stat().st_size / 1e6
        log(f"Wrote {PANEL_CSV} ({size_mb:.1f} MB)")
    else:
        log("Skipped CSV output (--no-csv passed).")

    print("\n  Match-rate summary:")
    print(pd.DataFrame(match_stats).to_string(index=False))
    print("\nStep 18 complete.")


if __name__ == "__main__":
    main()
