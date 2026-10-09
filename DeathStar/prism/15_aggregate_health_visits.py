"""
15_aggregate_health_visits.py
===========================================================
Step 15: Reduce the five raw TDI billing CSVs (12.7 GB, 42.7M
bill-header rows) to a small long-format visit-count table,
streaming each file in fixed-size chunks and holding only
normalized derived columns (never full raw rows) across chunks.

Four count series are produced: (inst, home), (inst, fac),
(prof, home), (prof, fac) — visit counts keyed (zip5, date).
Counts are bill counts after within-dataset Bill ID
deduplication (plan §1.7, §3.4), not distinct clinical
encounters.

See PLAN_zcta_health_visits.md for full design and the
tripwires asserted below (§6).

Inputs:  raw_data/DeathStar health data/*.csv (READ ONLY)
Outputs: intermediate_data/health_visits/visit_counts_long.parquet
         intermediate_data/health_visits/source_profile.csv
         intermediate_data/health_visits/diagnostics.csv
Author: EK  Date: 2026-08-20
===========================================================
"""

import argparse
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

HEALTH       = cfg["health"]
OUT_HEALTH   = cfg["output_health"]
RAW_DIR      = Path(HEALTH["raw_dir"])
DATE_COL     = HEALTH["date_col"]
BILL_ID_COL  = HEALTH["bill_id_col"]
ZIP_HOME_COL = HEALTH["zip_home_col"]
ZIP_FAC_COL  = HEALTH["zip_fac_col"]
CHUNKSIZE    = HEALTH["chunksize"]
FILES_CFG    = HEALTH["files"]

HEALTH_DIR      = Path(OUT_HEALTH["health_dir"])
COUNTS_PARQUET  = Path(OUT_HEALTH["counts_parquet"])
SOURCE_PROFILE  = Path(OUT_HEALTH["source_profile"])
DIAGNOSTICS_CSV = Path(OUT_HEALTH["diagnostics_csv"])

# Fixed panel date window (same as the ZCTA weather panel, plan §1.8).
# Rows outside this window are excluded from counting and tallied in
# n_date_out_of_panel_range.
ZCTA_ERAS   = cfg["zcta"]["eras"]
PANEL_START = pd.Timestamp(min(e["start"] for e in ZCTA_ERAS))
PANEL_END   = pd.Timestamp(max(e["end"] for e in ZCTA_ERAS))

DEDUP_MAX_WINDOW_DAYS = 90
DEDUP_MAX_SET_SIZE    = 20_000_000

# Verified facts (plan §1.1) — per-file row counts and date ranges as of
# 2026-08-20. Step 15 asserts observed values match these exactly (§6.8)
# outside of smoke-test mode; a mismatch means the file set changed since
# the plan was drafted and the run must stop.
EXPECTED = {
    "Institutional_Medical_Billing_Services_(SV2)_Header_Information_-_Historical_20260317.csv": {
        "dataset": "inst", "n_rows": 2_558_035,
        "date_min": "2010-01-01", "date_max": "2020-12-31"},
    "Institutional_Medical_Billing_Services_(SV2)_Header_Information_20260317.csv": {
        "dataset": "inst", "n_rows": 919_429,
        "date_min": "2021-01-01", "date_max": "2026-02-20"},
    "Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv": {
        "dataset": "prof", "n_rows": 26_866_844,
        "date_min": "2010-01-01", "date_max": "2019-12-31"},
    "Professional_Medical_Billing_Services_(SV1)_Header_Information_20260317.csv": {
        "dataset": "prof", "n_rows": 7_977_541,
        "date_min": "2021-01-01", "date_max": "2024-06-30"},
    "Professional_Medical_Billing_Services_(SV1)_Header_Information_20260616.csv": {
        "dataset": "prof", "n_rows": 4_400_373,
        "date_min": "2024-05-31", "date_max": "2026-05-31"},
}


# ── Normalization (plan §3.2) ────────────────────────────────
def norm_date(s: pd.Series) -> pd.Series:
    return pd.to_datetime(s, format="%m/%d/%Y", errors="coerce")


def norm_zip5(s: pd.Series) -> pd.Series:
    z = s.fillna("").astype(str).str.replace(r"\D", "", regex=True).str.slice(0, 5)
    return z.where(z.str.fullmatch(r"\d{5}") & (z != "00000"))


def norm_bill_id(s: pd.Series) -> pd.Series:
    return pd.to_numeric(s, errors="coerce").astype("Int64")


# Tripwires (plan §6.1) — asserted at import time.
assert norm_zip5(pd.Series(["02116-5066"])).iloc[0] == "02116"
assert norm_zip5(pd.Series(["75216581"])).iloc[0] == "75216"
assert pd.isna(norm_zip5(pd.Series(["00000-0000"])).iloc[0])


def stop(msg):
    print(f"\n*** STOP: {msg} ***", file=sys.stderr)
    sys.exit(1)


def log(msg):
    print(f"[{time.strftime('%H:%M:%S')}] {msg}", flush=True)


def interval_overlap_window(names):
    """Union of pairwise intersections of a dataset's file date ranges
    (plan §3.4), derived from EXPECTED so it is known before any file is
    read."""
    intervals = [(pd.Timestamp(EXPECTED[n]["date_min"]), pd.Timestamp(EXPECTED[n]["date_max"]))
                 for n in names]
    overlaps = []
    for i in range(len(intervals)):
        for j in range(i + 1, len(intervals)):
            lo = max(intervals[i][0], intervals[j][0])
            hi = min(intervals[i][1], intervals[j][1])
            if lo <= hi:
                overlaps.append((lo, hi))
    if not overlaps:
        return None
    overlaps.sort()
    merged = [overlaps[0]]
    for lo, hi in overlaps[1:]:
        plo, phi = merged[-1]
        if lo <= phi:
            merged[-1] = (plo, max(phi, hi))
        else:
            merged.append((lo, hi))
    if len(merged) > 1:
        stop(f"dataset has {len(merged)} disjoint overlap windows — plan assumed at most "
             f"one. Propose the hard-partition fallback (plan §3.4) to the user: {merged}")
    return merged[0]


def make_bucket(n, bad_date_mask, out_of_range_mask, dup_mask, eligible, blank_mask, invalid_mask):
    """Assign each row to exactly one diagnostics bucket (plan §3.5)."""
    b = np.full(n, "counted", dtype=object)
    b[bad_date_mask] = "bad_date"
    b[out_of_range_mask] = "out_of_range"
    b[dup_mask] = "dropped_dup"
    b[(eligible & blank_mask).to_numpy()] = "zip_missing"
    b[(eligible & ~blank_mask & invalid_mask).to_numpy()] = "zip_invalid"
    return b


def main():
    ap = argparse.ArgumentParser(description="Step 15: aggregate raw TDI billing CSVs to visit counts.")
    ap.add_argument("--nrows", type=int, default=None,
                     help="cap rows read per file (smoke test); disables §6.8 exact-match tripwires")
    ap.add_argument("--files", choices=["inst", "prof", "all"], default="all")
    ap.add_argument("--force", action="store_true", help="overwrite existing outputs")
    args = ap.parse_args()

    HEALTH_DIR.mkdir(parents=True, exist_ok=True)

    if not args.force and COUNTS_PARQUET.exists():
        stop(f"{COUNTS_PARQUET} already exists. Pass --force to overwrite.")

    smoke = args.nrows is not None
    if smoke:
        log(f"SMOKE TEST MODE: --nrows={args.nrows} per file. §6.8 exact-match "
            f"row-count/date-range tripwires are skipped in this mode.")

    fileset = [fc for fc in FILES_CFG if args.files == "all" or fc["dataset"] == args.files]
    fileset = sorted(fileset, key=lambda fc: (fc["dataset"], fc["priority"]))

    for fc in fileset:
        if fc["name"] not in EXPECTED:
            stop(f"{fc['name']} not in EXPECTED table — plan §1.1 must be updated first.")

    # ── dedup windows, derived from EXPECTED ranges (§3.4) ──────
    datasets = sorted(set(fc["dataset"] for fc in fileset))
    dedup_windows = {}
    for ds in datasets:
        names = [fc["name"] for fc in FILES_CFG if fc["dataset"] == ds]
        window = interval_overlap_window(names)
        dedup_windows[ds] = window
        if window is not None:
            days = (window[1] - window[0]).days + 1
            log(f"Dedup window for {ds}: {window[0].date()} .. {window[1].date()} ({days} days)")
            if days > DEDUP_MAX_WINDOW_DAYS:
                stop(f"{ds} dedup window is {days} days (> {DEDUP_MAX_WINDOW_DAYS}). "
                     f"Propose the hard-partition fallback (plan §3.4) to the user.")
        else:
            log(f"Dedup window for {ds}: none (file date ranges do not overlap)")

    # Professional coverage must have a 2020 gap (plan §1.2) — assert from EXPECTED.
    prof_names = [fc["name"] for fc in FILES_CFG if fc["dataset"] == "prof"]
    prof_ranges = [(pd.Timestamp(EXPECTED[n]["date_min"]), pd.Timestamp(EXPECTED[n]["date_max"]))
                   for n in prof_names]
    covers_2020 = any(lo <= pd.Timestamp("2020-06-30") <= hi for lo, hi in prof_ranges)
    if covers_2020:
        stop("Expected professional-data 2020 gap (plan §1.2) not found in EXPECTED ranges — "
             "file set has changed. Report to user.")
    log("Confirmed: professional data has the expected 2020 coverage gap.")

    seen_bill_ids = {ds: set() for ds in datasets}
    count_chunks = {}   # (dataset, geo) -> list[pd.Series indexed by (zip5, date)]
    diag_chunks = {}    # (dataset, geo) -> list[pd.Series indexed by (year, bucket)]
    profile_rows = []

    for fentry in fileset:
        name, dataset, priority = fentry["name"], fentry["dataset"], fentry["priority"]
        path = RAW_DIR / name
        exp = EXPECTED[name]
        window = dedup_windows[dataset]
        seen = seen_bill_ids[dataset]

        log(f"--- {name} (dataset={dataset}, priority={priority}) ---")
        t0 = time.time()

        file_n_rows = 0
        file_date_min = None
        file_date_max = None
        file_n_bad_dates = 0
        file_n_dropped_dup = 0
        file_zip_home_na = 0
        file_zip_fac_na = 0
        bill_id_pieces = []

        reader = pd.read_csv(
            path, usecols=[DATE_COL, BILL_ID_COL, ZIP_HOME_COL, ZIP_FAC_COL],
            dtype=str, chunksize=CHUNKSIZE, nrows=args.nrows)

        for i, chunk in enumerate(reader):
            n = len(chunk)
            file_n_rows += n

            date = norm_date(chunk[DATE_COL])
            bill_id = norm_bill_id(chunk[BILL_ID_COL])
            raw_home = chunk[ZIP_HOME_COL]
            raw_fac = chunk[ZIP_FAC_COL]
            zip_home = norm_zip5(raw_home)
            zip_fac = norm_zip5(raw_fac)

            valid_dates = date.dropna()
            file_n_bad_dates += n - len(valid_dates)
            if len(valid_dates):
                cmin, cmax = valid_dates.min(), valid_dates.max()
                file_date_min = cmin if file_date_min is None else min(file_date_min, cmin)
                file_date_max = cmax if file_date_max is None else max(file_date_max, cmax)

            bad_date_mask = date.isna()
            in_range_mask = date.notna() & (date >= PANEL_START) & (date <= PANEL_END)
            out_of_range_mask = date.notna() & ~in_range_mask

            # ── dedup: only rows whose date falls in the dataset's overlap
            # window are checked against a running per-dataset set (§3.4) ──
            dup_mask = pd.Series(False, index=chunk.index)
            if window is not None:
                in_window = date.notna() & (date >= window[0]) & (date <= window[1])
                if in_window.any():
                    sub_idx = np.flatnonzero(in_window.to_numpy())
                    sub_bid = bill_id.to_numpy()[sub_idx]
                    dup_flags = np.zeros(len(sub_idx), dtype=bool)
                    for j, bid in enumerate(sub_bid):
                        if pd.isna(bid):
                            continue
                        bid = int(bid)
                        if bid in seen:
                            dup_flags[j] = True
                        else:
                            seen.add(bid)
                            if len(seen) > DEDUP_MAX_SET_SIZE:
                                stop(f"{dataset} dedup set exceeded {DEDUP_MAX_SET_SIZE:,} "
                                     f"entries. Propose the hard-partition fallback "
                                     f"(plan §3.4) to the user.")
                    dup_mask_arr = np.zeros(n, dtype=bool)
                    dup_mask_arr[sub_idx[dup_flags]] = True
                    dup_mask = pd.Series(dup_mask_arr, index=chunk.index)
            n_dropped_dup = int(dup_mask.sum())
            file_n_dropped_dup += n_dropped_dup

            eligible = date.notna() & in_range_mask & ~dup_mask

            home_blank = raw_home.isna()
            fac_blank = raw_fac.isna()
            file_zip_home_na += int(zip_home.isna().sum())
            file_zip_fac_na += int(zip_fac.isna().sum())

            home_counted_mask = eligible & zip_home.notna()
            fac_counted_mask = eligible & zip_fac.notna()

            if home_counted_mask.any():
                idx = pd.MultiIndex.from_arrays(
                    [zip_home[home_counted_mask].to_numpy(), date[home_counted_mask].to_numpy()],
                    names=["zip5", "date"])
                s = pd.Series(1, index=idx).groupby(level=["zip5", "date"]).sum()
                count_chunks.setdefault((dataset, "home"), []).append(s)
            if fac_counted_mask.any():
                idx = pd.MultiIndex.from_arrays(
                    [zip_fac[fac_counted_mask].to_numpy(), date[fac_counted_mask].to_numpy()],
                    names=["zip5", "date"])
                s = pd.Series(1, index=idx).groupby(level=["zip5", "date"]).sum()
                count_chunks.setdefault((dataset, "fac"), []).append(s)

            year_key = date.dt.year.fillna(-1).astype(int).to_numpy()
            bucket_home = make_bucket(n, bad_date_mask.to_numpy(), out_of_range_mask.to_numpy(),
                                       dup_mask.to_numpy(), eligible, home_blank, zip_home.isna())
            bucket_fac = make_bucket(n, bad_date_mask.to_numpy(), out_of_range_mask.to_numpy(),
                                      dup_mask.to_numpy(), eligible, fac_blank, zip_fac.isna())

            dh = pd.Series(1, index=pd.MultiIndex.from_arrays(
                [year_key, bucket_home], names=["year", "bucket"])).groupby(level=["year", "bucket"]).sum()
            dfac = pd.Series(1, index=pd.MultiIndex.from_arrays(
                [year_key, bucket_fac], names=["year", "bucket"])).groupby(level=["year", "bucket"]).sum()
            diag_chunks.setdefault((dataset, "home"), []).append(dh)
            diag_chunks.setdefault((dataset, "fac"), []).append(dfac)

            bill_id_pieces.append(bill_id)

            if i % 10 == 0:
                elapsed = time.time() - t0
                log(f"  chunk {i}: {file_n_rows:,} rows so far ({elapsed/60:.1f} min elapsed)")

        elapsed = time.time() - t0
        log(f"  done: {file_n_rows:,} rows in {elapsed/60:.1f} min")

        # ── within-file Bill ID uniqueness (tripwire §6.2) ──────
        # A collision here would normally invalidate the dedup strategy
        # (plan §3.4/§6.2) and must stop. But an exact-duplicate ROW (same
        # Bill ID *and* same date/zip_home/zip_fac — the only fields this
        # script reads, so identical here means identical in every field we
        # can see) is a different, benign case: a row literally repeated in
        # the source export. User-approved handling (2026-08-21): verify the
        # collision is byte-identical on those fields, then count it once —
        # reclassify the extra occurrence(s) from "counted" into the
        # existing "dropped_as_duplicate" bucket so the accounting identity
        # (§5.3) still reconciles exactly. Any non-identical collision, or
        # one whose date falls inside the cross-file dedup window (where
        # this logic could interact with the `seen` set in a way not
        # verified here), still hard-stops for manual review.
        all_bid = pd.concat(bill_id_pieces, ignore_index=True) if bill_id_pieces else pd.Series([], dtype="Int64")
        non_na_bid = all_bid.dropna()
        n_dupes_within_file = int(non_na_bid.duplicated().sum())
        if n_dupes_within_file > 0:
            dup_ids = sorted(int(x) for x in non_na_bid[non_na_bid.duplicated(keep=False)].unique())
            log(f"  {n_dupes_within_file} duplicate Bill ID value(s) within file: {dup_ids}. "
                f"Re-scanning to verify exact-duplicate rows (plan §6.2, user-approved handling).")

            occurrences = {bid: [] for bid in dup_ids}
            for vchunk in pd.read_csv(path, usecols=[DATE_COL, BILL_ID_COL, ZIP_HOME_COL, ZIP_FAC_COL],
                                       dtype=str, chunksize=CHUNKSIZE, nrows=args.nrows):
                cbid = norm_bill_id(vchunk[BILL_ID_COL])
                mask = cbid.isin(dup_ids)
                if not mask.any():
                    continue
                cdate = norm_date(vchunk.loc[mask, DATE_COL])
                craw_home = vchunk.loc[mask, ZIP_HOME_COL]
                craw_fac = vchunk.loc[mask, ZIP_FAC_COL]
                czh = norm_zip5(craw_home)
                czf = norm_zip5(craw_fac)
                for bid, dt, rh, rf, zh, zf in zip(
                        cbid[mask].astype("int64").tolist(), cdate.tolist(),
                        craw_home.tolist(), craw_fac.tolist(), czh.tolist(), czf.tolist()):
                    occurrences[bid].append((dt, rh, rf, zh, zf))

            def field_eq(a, b):
                a_na, b_na = pd.isna(a), pd.isna(b)
                if a_na or b_na:
                    return a_na and b_na
                return a == b

            def occ_eq(a, b):
                return all(field_eq(x, y) for x, y in zip(a, b))

            for bid, occ in occurrences.items():
                first = occ[0]
                if not all(occ_eq(o, first) for o in occ):
                    stop(f"{name}: Bill ID {bid} appears {len(occ)}x with DIFFERING "
                         f"date/zip values — a real ID collision, not a duplicate row. "
                         f"Invalidates the dedup strategy (plan §3.4/§6.2). Report to user.")
                n_extra = len(occ) - 1
                dt, rh, rf, zh, zf = first
                in_range = pd.notna(dt) and (PANEL_START <= dt <= PANEL_END)
                if in_range and window is not None and window[0] <= dt <= window[1]:
                    stop(f"{name}: exact-duplicate Bill ID {bid} falls inside the {dataset} "
                         f"cross-file dedup window ({window[0].date()}..{window[1].date()}) — "
                         f"auto-correction not verified safe for this case. Report to user.")

                year_key = dt.year if pd.notna(dt) else -1
                for geo, raw, zval in (("home", rh, zh), ("fac", rf, zf)):
                    if in_range and pd.notna(zval):
                        bucket_from, bucket_to = "counted", "dropped_dup"
                        idx = pd.MultiIndex.from_tuples([(zval, dt)], names=["zip5", "date"])
                        count_chunks.setdefault((dataset, geo), []).append(pd.Series([-n_extra], index=idx))
                    elif not in_range:
                        bucket_from = bucket_to = None  # already in out_of_range; nothing to move
                    else:
                        bucket_from = "zip_missing" if pd.isna(raw) else "zip_invalid"
                        bucket_to = "dropped_dup"
                    if bucket_from is not None:
                        didx_from = pd.MultiIndex.from_tuples([(year_key, bucket_from)], names=["year", "bucket"])
                        didx_to = pd.MultiIndex.from_tuples([(year_key, bucket_to)], names=["year", "bucket"])
                        diag_chunks.setdefault((dataset, geo), []).append(pd.Series([-n_extra], index=didx_from))
                        diag_chunks.setdefault((dataset, geo), []).append(pd.Series([n_extra], index=didx_to))
                file_n_dropped_dup += n_extra
                log(f"    Bill ID {bid}: {len(occ)} identical occurrences confirmed exact-duplicate "
                    f"row(s) — counted once, {n_extra} extra moved to dropped_as_duplicate.")
            log(f"  All {len(dup_ids)} duplicate Bill ID(s) confirmed exact-duplicate rows; corrected.")

        # ── exact-match tripwire against §1.1 (§6.8) ────────────
        if not smoke:
            if file_n_rows != exp["n_rows"]:
                stop(f"{name}: observed {file_n_rows:,} rows, expected {exp['n_rows']:,} "
                     f"(plan §1.1). File set changed since 2026-08-20 — report to user.")
            if file_date_min != pd.Timestamp(exp["date_min"]) or file_date_max != pd.Timestamp(exp["date_max"]):
                stop(f"{name}: observed date range {file_date_min}..{file_date_max}, expected "
                     f"{exp['date_min']}..{exp['date_max']} (plan §1.1). Report to user.")

        pct_home_na = 100 * file_zip_home_na / file_n_rows if file_n_rows else 0.0
        pct_fac_na = 100 * file_zip_fac_na / file_n_rows if file_n_rows else 0.0
        profile_rows.append({
            "file": name, "dataset": dataset, "priority": priority,
            "n_rows": file_n_rows,
            "date_min": file_date_min, "date_max": file_date_max,
            "n_bad_dates": file_n_bad_dates,
            "pct_zip_home_missing": round(pct_home_na, 2),
            "pct_zip_fac_missing": round(pct_fac_na, 2),
            "n_bill_id_dupes_within_file": n_dupes_within_file,
            "n_dropped_as_duplicate": file_n_dropped_dup,
        })

    # ── write source_profile.csv ────────────────────────────────
    profile_df = pd.DataFrame(profile_rows)
    profile_df.to_csv(SOURCE_PROFILE, index=False)
    log(f"Wrote {SOURCE_PROFILE} ({len(profile_df)} rows)")

    # ── write diagnostics.csv ────────────────────────────────────
    bucket_cols = ["bad_date", "out_of_range", "dropped_dup", "zip_missing", "zip_invalid", "counted"]
    diag_frames = []
    for (dataset, geo), pieces in diag_chunks.items():
        combined = pd.concat(pieces).groupby(level=["year", "bucket"]).sum()
        d = combined.reset_index()
        d.columns = ["year", "bucket", "count"]
        wide = d.pivot(index="year", columns="bucket", values="count").fillna(0).astype(int)
        for col in bucket_cols:
            if col not in wide.columns:
                wide[col] = 0
        wide = wide.reset_index()
        wide["dataset"] = dataset
        wide["geo"] = geo
        wide["n_rows"] = wide[bucket_cols].sum(axis=1)
        wide = wide.rename(columns={
            "bad_date": "n_bad_date", "out_of_range": "n_date_out_of_panel_range",
            "dropped_dup": "n_dropped_as_duplicate", "zip_missing": "n_zip_missing",
            "zip_invalid": "n_zip_invalid", "counted": "n_counted"})
        wide["year"] = wide["year"].astype(object).where(wide["year"] != -1, "invalid")
        diag_frames.append(wide[["dataset", "geo", "year", "n_rows", "n_bad_date",
                                  "n_date_out_of_panel_range", "n_zip_missing", "n_zip_invalid",
                                  "n_dropped_as_duplicate", "n_counted"]])
    diag_df = pd.concat(diag_frames, ignore_index=True).sort_values(["dataset", "geo", "year"])
    diag_df.to_csv(DIAGNOSTICS_CSV, index=False)
    log(f"Wrote {DIAGNOSTICS_CSV} ({len(diag_df)} rows)")

    # ── write visit_counts_long.parquet ──────────────────────────
    result_frames = []
    for (dataset, geo), pieces in count_chunks.items():
        combined = pd.concat(pieces).groupby(level=["zip5", "date"]).sum()
        d = combined.reset_index()
        d.columns = ["zip5", "date", "n_visits"]
        d["dataset"] = dataset
        d["geo"] = geo
        result_frames.append(d)
    result = pd.concat(result_frames, ignore_index=True)
    assert not result.duplicated(subset=["zip5", "date", "dataset", "geo"]).any(), \
        "counts table not unique on (zip5,date,dataset,geo) — tripwire §6.3 failed"
    result["zip5"] = result["zip5"].astype(str)
    result["date"] = pd.to_datetime(result["date"])
    result["n_visits"] = result["n_visits"].astype("int32")
    result = result[result["n_visits"] > 0].reset_index(drop=True)
    result.to_parquet(COUNTS_PARQUET, index=False)
    log(f"Wrote {COUNTS_PARQUET} ({len(result):,} rows)")

    log("Step 15 complete.")


if __name__ == "__main__":
    main()
