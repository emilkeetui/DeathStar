"""
20_compare_header_detail.py
===========================================================
Step 20: Header vs. detail comparison for professional (SV1)
medical billing, 2018 H1 (Bill Selection Date 2018-01-01 to
2018-06-30). Answers three questions: do the header and detail
files describe the same number of visits (Q1), which is more
accurate at matching ZIP codes (Q2), and which is more accurate
at matching commuting zones (Q3). See PLAN_header_vs_detail.md
for full design; do not re-derive facts documented there without
the tripwires in its §7 failing first.

Two full-file reads only (plan §6.2): Pass A over the detail file
(678 MB, 10 of 53 columns) builds a per-Bill-ID aggregate; Pass B
over the FULL historical header file (5.29 GB, 8 of 23 columns)
retains the 2018-H1 window and, in the same read, locates detail
Bill IDs that fall outside the window anywhere else in the file
(T2d orphan diagnosis). Everything else is in-memory computation
over the two resulting frames.

Inputs:  raw_data/DeathStar health data/Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv (READ ONLY)
         raw_data/DeathStar health data/Professional_Medical_Billing_Services_(SV1)_Detail_Information_-_Historical_jan2018-jun2018.csv (READ ONLY)
         raw_data/DeathStar health data/pudfdictionary2.xlsx (READ ONLY, optional POS labels)
         clean_data/zcta_meta.csv, intermediate_data/health_visits/zip5_to_cz.csv
         intermediate_data/health_visits/visit_counts_long.parquet, clean_data/tx_zcta_daily_panel.parquet
Outputs: intermediate_data/health_compare/hd_profile.csv
         intermediate_data/health_compare/hd_bills_detail.parquet
         intermediate_data/health_compare/hd_header_2018h1.parquet
         intermediate_data/health_compare/hd_daily_counts.csv
         intermediate_data/health_compare/hd_linkage.csv
         intermediate_data/health_compare/hd_geo_matrix.csv
         intermediate_data/health_compare/hd_pos_geo.csv
         intermediate_data/health_compare/hd_service_date_lag.csv
         intermediate_data/health_compare/hd_orphans_sample.csv
         output/health_header_vs_detail_report.md
         output/figures/hd_daily_series.png (only with --figs)
         DeathStar/prism/logs/step20_YYYYMMDD_HHMMSS.log
Author: EK  Date: 2026-08-23
===========================================================
"""

import argparse
import csv
import importlib.util
import io
import re
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

HC = cfg["health_compare"]
OUT = cfg["output_health_compare"]
HEALTH = cfg["health"]

RAW_DIR = Path(HEALTH["raw_dir"])
HEADER_PATH = RAW_DIR / HC["header_file"]
DETAIL_PATH = RAW_DIR / HC["detail_file"]
POS_DICT_PATH = RAW_DIR / "pudfdictionary2.xlsx"
WINDOW_START = pd.Timestamp(HC["window_start"])
WINDOW_END = pd.Timestamp(HC["window_end"])
CHUNKSIZE = HC["chunksize"]

COMPARE_DIR = Path(OUT["compare_dir"])
PROFILE_CSV = Path(OUT["profile_csv"])
BILLS_PARQUET = Path(OUT["bills_parquet"])
HEADER_PARQUET = Path(OUT["header_parquet"])
DAILY_CSV = Path(OUT["daily_csv"])
LINKAGE_CSV = Path(OUT["linkage_csv"])
GEO_MATRIX_CSV = Path(OUT["geo_matrix_csv"])
POS_GEO_CSV = Path(OUT["pos_geo_csv"])
SVC_LAG_CSV = Path(OUT["svc_lag_csv"])
ORPHANS_CSV = Path(OUT["orphans_csv"])
REPORT_MD = Path(OUT["report_md"])
FIG_PNG = REPORT_MD.parent / "figures" / "hd_daily_series.png"

ZCTA_META_CSV = Path(cfg["output_zcta"]["zcta_meta_csv"])
ZIP5_TO_CZ_CSV = Path(cfg["output_cz_health"]["zip5_to_cz_csv"])
VISIT_COUNTS_PARQUET = Path(cfg["output_health"]["counts_parquet"])
ZCTA_PANEL_PARQUET = Path(cfg["output_health"]["panel_parquet"])

LOG_DIR = Path("logs")

# ── import norm_date, norm_zip5, norm_bill_id from Step 15 (plan §6.3) ──
# The leading digit in the module's filename blocks a plain `import`.
_spec = importlib.util.spec_from_file_location(
    "step15_aggregate_health_visits", "15_aggregate_health_visits.py")
_step15 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_step15)
norm_date = _step15.norm_date
norm_zip5 = _step15.norm_zip5
norm_bill_id = _step15.norm_bill_id


def parse_money(s: pd.Series) -> pd.Series:
    """Parse quoted dollar amounts: "$187.35", "$0.00", "-$12.00", "($12.00)" (plan §1.7)."""
    raw = s
    x = raw.fillna("").astype(str).str.strip()
    is_paren = x.str.startswith("(") & x.str.endswith(")")
    x_clean = x.str.replace(r"[\$,()]", "", regex=True)
    val = pd.to_numeric(x_clean, errors="coerce")
    val = val.where(~is_paren, -val.abs())
    val = val.where(raw.notna() & (x != ""), np.nan)
    return val


# ── Tripwires (plan §7) — asserted at import time ───────────
assert norm_zip5(pd.Series(["02116-5066"])).iloc[0] == "02116"
assert norm_zip5(pd.Series(["75216581"])).iloc[0] == "75216"
assert pd.isna(norm_zip5(pd.Series(["00000-0000"])).iloc[0])
assert parse_money(pd.Series(["$187.35"])).iloc[0] == 187.35
assert parse_money(pd.Series(["$0.00"])).iloc[0] == 0.0
assert norm_date(pd.Series(["06/30/2018"])).iloc[0] == pd.Timestamp("2018-06-30")
assert WINDOW_START == pd.Timestamp("2018-01-01") and WINDOW_END == pd.Timestamp("2018-06-30")
assert pd.Timestamp("2010-01-01") <= WINDOW_START and WINDOW_END <= pd.Timestamp("2019-12-31"), \
    "window must fall inside professional-historical coverage 2010-01-01..2019-12-31"

_LOG_FH = None


def stop(msg):
    print(f"\n*** STOP: {msg} ***", file=sys.stderr)
    if _LOG_FH is not None:
        _LOG_FH.write(f"\n*** STOP: {msg} ***\n")
        _LOG_FH.flush()
    sys.exit(1)


def log(msg=""):
    line = f"[{time.strftime('%H:%M:%S')}] {msg}" if msg else ""
    print(line, flush=True)
    if _LOG_FH is not None:
        _LOG_FH.write(line + "\n")
        _LOG_FH.flush()


# ── Expected column sets (plan §1.3, §1.4), as observed in the files ──
HEADER_COLS_EXPECTED = {
    "Bill Selection Date", "Bill ID", "Billing Provider Unique Bill Identification Number",
    "Unique Bill ID Number", "Bill Type", "Employee Mailing Postal Code",
    "Employer Physical Postal Code", "Employee Mailing City", "Employer Physical City",
    "Employee Date of Birth", "Employee Gender Code", "Employee Marital Status Code",
    "Employee Date of Injury", "Total Charge Per Bill", "Total Amount Paid Per Bill",
    "First ICD-9CM or ICD-10CM Diagnosis Code", "Second ICD-9CM or ICD-10CM Diagnosis Code",
    "Third ICD-9CM or ICD-10CM Diagnosis Code", "Fourth ICD-9CM or ICD-10CM Diagnosis Code",
    "Fifth ICD-9CM or ICD-10CM Diagnosis Code", "Facility City", "Facility Postal Code",
    "Employer FEIN",
}
DETAIL_COLS_EXPECTED = {
    "Bill Selection Date", "Bill ID", "Bill Detail ID", "Line Number",
    "HCPCS Line Procedure Billed Code", "First HCPCS Modifier Billed Code",
    "Second HCPCS Modifier Billed Code", "Third HCPCS Modifier Billed Code",
    "Fourth HCPCS Modifier Billed Code", "Procedure Description", "Total Charge Per Line",
    "Days/Units Code", "Days/Units Billed", "Place of Service Line Code",
    "First Diagnosis Pointer", "Second Diagnosis Pointer", "Third Diagnosis Pointer",
    "Fourth Diagnosis Pointer", "CRNA Supervision Indicator", "Provider Agreement Line Code",
    "Service Line From Date", "Service Line To Date", "Contract Line Type Code",
    "Treatment Line Authorization Number", "Total Amount Paid Per Line",
    "HCPCS Line Procedure Paid Code", "First HCPCS Modifier Paid Code",
    "Second HCPCS Modifier Paid Code", "Third HCPCS Modifier Paid Code",
    "Fourth HCPCS Modifier Paid Code", "Days/Units Paid",
    "Rendering Line Provider National Provider ID", "Number of Service Adjustments",
    "Service Adjustment Group Code 1", "Service Adjustment Reason Code 1",
    "Service Adjustment Amount 1", "Service Adjustment Units 1",
    "Service Adjustment Group Code 2", "Service Adjustment Reason Code 2",
    "Service Adjustment Amount 2", "Service Adjustment Units 2",
    "Service Adjustment Group Code 3", "Service Adjustment Reason Code 3",
    "Service Adjustment Amount 3", "Service Adjustment Units 3",
    "Service Adjustment Group Code 4", "Service Adjustment Reason Code 4",
    "Service Adjustment Amount 4", "Service Adjustment Units 4",
    "Service Adjustment Group Code 5", "Service Adjustment Reason Code 5",
    "Service Adjustment Amount 5", "Service Adjustment Units 5",
}
assert len(HEADER_COLS_EXPECTED) == 23 and len(DETAIL_COLS_EXPECTED) == 53

DETAIL_USECOLS = [
    "Bill Selection Date", "Bill ID", "Bill Detail ID", "Line Number",
    "Place of Service Line Code", "Service Line From Date", "Service Line To Date",
    "Rendering Line Provider National Provider ID", "Total Charge Per Line",
    "Total Amount Paid Per Line",
]
HEADER_USECOLS = [
    "Bill Selection Date", "Bill ID", "Employee Mailing Postal Code",
    "Employer Physical Postal Code", "Facility Postal Code", "Unique Bill ID Number",
    "Total Charge Per Bill", "Total Amount Paid Per Bill",
]

GEO_PATTERN = re.compile(r"(?i)zip|postal|city|county|state|address")

TX_ZIP_PREFIXES = ("733",) + tuple(str(p) for p in range(750, 800)) + ("885",)
# Known TDI PO-box/point ZIPs (plan §1, citing PLAN_cz_health_visits.md §3.2) — not exhaustive.
KNOWN_TDI_POBOX = {"75284", "77210", "77555"}

# Standard CMS place-of-service codes (public reference table), used as a fallback
# when pudfdictionary2.xlsx's free-text Details field doesn't spell out a code (plan §4, T4a).
POS_LABELS_STANDARD = {
    "11": "Office", "12": "Home", "20": "Urgent Care Facility",
    "21": "Inpatient Hospital", "22": "On Campus-Outpatient Hospital",
    "23": "Emergency Room - Hospital", "24": "Ambulatory Surgical Center",
    "31": "Skilled Nursing Facility", "32": "Nursing Facility",
    "41": "Ambulance - Land", "49": "Independent Clinic",
    "50": "Federally Qualified Health Center", "53": "Community Mental Health Center",
    "56": "Psychiatric Residential Treatment Center",
    "71": "State or Local Public Health Clinic", "72": "Rural Health Clinic",
    "81": "Independent Laboratory", "99": "Other Place of Service",
}


def last_csv_line(path: Path) -> str:
    """Read the last non-blank line of a large file without loading it fully (plan T0b)."""
    with open(path, "rb") as fh:
        fh.seek(0, io.SEEK_END)
        size = fh.tell()
        step = 8192
        pos = size
        data = b""
        while pos > 0:
            take = min(step, pos)
            pos -= take
            fh.seek(pos)
            data = fh.read(take) + data
            if data.count(b"\n") >= 2:
                break
        lines = [ln for ln in data.splitlines() if ln.strip()]
    return lines[-1].decode("utf-8", errors="replace") if lines else ""


def load_pos_labels() -> dict:
    """Best-effort POS labels from pudfdictionary2.xlsx's free-text Details field,
    layered on the standard CMS table (plan §4, T4a: "where available")."""
    labels = dict(POS_LABELS_STANDARD)
    try:
        df = pd.read_excel(POS_DICT_PATH, sheet_name="SV1 Detail")
        row = df[df["Column Label"] == "Place of Service Line Code"]
        if not row.empty:
            details = str(row.iloc[0]["Details"])
            for m in re.finditer(r"(\d{2})\s*=\s*([^\n\r]+)", details):
                labels[m.group(1)] = m.group(2).strip()
    except Exception as e:
        log(f"  Could not load POS labels from {POS_DICT_PATH.name}: {e}")
    return labels


def compute_ladder(total_n: int, raw_notna_mask: pd.Series, norm_series: pd.Series,
                    zcta510_set: set, zcta_union_set: set, cz_map: dict) -> dict:
    """The six-stage geographic-matchability ladder (plan §4, T3)."""
    raw_notna_mask = raw_notna_mask.fillna(False).astype(bool)
    stage1 = int(total_n)
    stage2 = int(raw_notna_mask.sum())
    stage3 = int(norm_series.notna().sum())
    valid_zip = norm_series.dropna()
    stage4 = int(valid_zip.isin(zcta510_set).sum())
    stage5 = int(valid_zip.isin(zcta_union_set).sum())
    stage6 = int(valid_zip.map(cz_map).notna().sum())
    return dict(stage1_total=stage1, stage2_raw_nonmissing=stage2, stage3_valid_zip5=stage3,
                stage4_zcta510=stage4, stage5_zcta_union=stage5, stage6_cz_resolved=stage6)


def with_suffix(path: Path, suffix: str) -> Path:
    return path.with_name(path.stem + suffix + path.suffix)


def main():
    ap = argparse.ArgumentParser(description="Step 20: compare SV1 header vs. detail, 2018 H1.")
    ap.add_argument("--smoke", action="store_true",
                     help="--nrows 200000 on both files, skip T3f, write hd_*_smoke.* outputs")
    ap.add_argument("--nrows", type=int, default=None, help="cap rows read per file")
    ap.add_argument("--scan-all-prof", action="store_true",
                     help="extend the orphan scan (T2d) to the 2021+ professional headers")
    ap.add_argument("--figs", action="store_true", help="write output/figures/hd_daily_series.png")
    ap.add_argument("--force", action="store_true", help="overwrite existing outputs")
    args = ap.parse_args()

    nrows = args.nrows if args.nrows is not None else (200_000 if args.smoke else None)
    skip_exact_tripwires = nrows is not None
    suffix = "_smoke" if args.smoke else ""

    profile_csv = with_suffix(PROFILE_CSV, suffix)
    bills_parquet = with_suffix(BILLS_PARQUET, suffix)
    header_parquet = with_suffix(HEADER_PARQUET, suffix)
    daily_csv = with_suffix(DAILY_CSV, suffix)
    linkage_csv = with_suffix(LINKAGE_CSV, suffix)
    geo_matrix_csv = with_suffix(GEO_MATRIX_CSV, suffix)
    pos_geo_csv = with_suffix(POS_GEO_CSV, suffix)
    svc_lag_csv = with_suffix(SVC_LAG_CSV, suffix)
    orphans_csv = with_suffix(ORPHANS_CSV, suffix)
    report_md = with_suffix(REPORT_MD, suffix)

    out_paths = [profile_csv, bills_parquet, header_parquet, daily_csv, linkage_csv,
                 geo_matrix_csv, pos_geo_csv, svc_lag_csv, orphans_csv, report_md]
    if not args.force:
        existing = [p for p in out_paths if p.exists()]
        if existing:
            stop(f"{len(existing)} output(s) already exist (e.g. {existing[0]}). Pass --force to overwrite.")

    COMPARE_DIR.mkdir(parents=True, exist_ok=True)
    LOG_DIR.mkdir(parents=True, exist_ok=True)

    global _LOG_FH
    log_path = LOG_DIR / f"step20_{time.strftime('%Y%m%d_%H%M%S')}.log"
    _LOG_FH = open(log_path, "w", encoding="utf-8")

    log("=" * 70)
    log("  Step 20: Header vs. Detail Comparison (SV1, 2018 H1)")
    log("=" * 70)
    if skip_exact_tripwires:
        log(f"SMOKE/CAPPED MODE: nrows={nrows} per file. T0e/T0f exact-count tripwires and "
            f"T3f cross-check skipped.")

    # ══════════════════════════════════════════════════════════
    # T0 — Input integrity and structure
    # ══════════════════════════════════════════════════════════
    log("\n--- T0: Input integrity ---")
    if not HEADER_PATH.exists():
        stop(f"Header file not found: {HEADER_PATH}")
    if not DETAIL_PATH.exists():
        stop(f"Detail file not found: {DETAIL_PATH}")
    h_stat, d_stat = HEADER_PATH.stat(), DETAIL_PATH.stat()
    log(f"T0a: header {HEADER_PATH.name} — {h_stat.st_size/1e9:.2f} GB, mtime {time.ctime(h_stat.st_mtime)}")
    log(f"T0a: detail {DETAIL_PATH.name} — {d_stat.st_size/1e6:.1f} MB, mtime {time.ctime(d_stat.st_mtime)}")

    log("T0b: checking detail file is stable (not still being written)...")
    size1 = DETAIL_PATH.stat().st_size
    time.sleep(60)
    size2 = DETAIL_PATH.stat().st_size
    if size1 != size2:
        stop(f"T0b FAILED: detail file size changed {size1:,} -> {size2:,} bytes across 60s — "
             f"file is still being written (plan §8 item 1).")
    last_line = last_csv_line(DETAIL_PATH)
    n_fields = len(next(csv.reader([last_line]))) if last_line else 0
    if n_fields != 53:
        stop(f"T0b FAILED: detail file's last line has {n_fields} fields, expected 53 — "
             f"file may be truncated or still writing.")
    log(f"T0b OK: size stable at {size2:,} bytes across 60s; last line has 53 fields.")

    header_cols_actual = list(pd.read_csv(HEADER_PATH, nrows=0).columns)
    detail_cols_actual = list(pd.read_csv(DETAIL_PATH, nrows=0).columns)
    if set(header_cols_actual) != HEADER_COLS_EXPECTED:
        stop(f"T0c FAILED: header columns differ from plan §1.4 (plan §8 item 2). "
             f"Got: {header_cols_actual}")
    if set(detail_cols_actual) != DETAIL_COLS_EXPECTED:
        stop(f"T0c FAILED: detail columns differ from plan §1.3 (plan §8 item 2). "
             f"Got: {detail_cols_actual}")
    log("T0c OK: header has the expected 23 columns; detail has the expected 53 columns.")

    geo_hits = [c for c in detail_cols_actual if GEO_PATTERN.search(c)]
    if geo_hits:
        stop(f"T0d FAILED: detail file has geographic-looking column(s): {geo_hits}. "
             f"Plan §1.3's central premise is wrong — report to user immediately (plan §8 item 3).")
    log("T0d OK: no geographic column name found in the detail file.")

    geo_files_ok = (ZCTA_META_CSV.exists() and ZIP5_TO_CZ_CSV.exists()
                     and VISIT_COUNTS_PARQUET.exists() and ZCTA_PANEL_PARQUET.exists())
    if geo_files_ok:
        log("T0h OK: all geo reference files present.")
    else:
        log("T0h: one or more geo reference files missing — T3f cross-check will be skipped.")

    # ══════════════════════════════════════════════════════════
    # Pass A — detail file
    # ══════════════════════════════════════════════════════════
    log("\n--- Pass A: detail file ---")
    t0 = time.time()
    detail_pieces = []
    n_detail_total = 0
    n_bad_date = 0
    n_out_of_window = 0
    date_min_seen = date_max_seen = None

    reader = pd.read_csv(DETAIL_PATH, usecols=DETAIL_USECOLS, dtype=str,
                          chunksize=CHUNKSIZE, nrows=nrows)
    for i, chunk in enumerate(reader):
        n = len(chunk)
        n_detail_total += n

        date = norm_date(chunk["Bill Selection Date"])
        bill_id = norm_bill_id(chunk["Bill ID"])
        bill_detail_id = pd.to_numeric(chunk["Bill Detail ID"], errors="coerce").astype("Int64")
        line_number = pd.to_numeric(chunk["Line Number"], errors="coerce").astype("Int64")
        pos = chunk["Place of Service Line Code"]
        svc_from = norm_date(chunk["Service Line From Date"])
        svc_to = norm_date(chunk["Service Line To Date"])
        npi_raw = chunk["Rendering Line Provider National Provider ID"]
        npi = npi_raw.where(npi_raw.notna() & (npi_raw.str.strip() != ""))
        charge_line = parse_money(chunk["Total Charge Per Line"])
        paid_line = parse_money(chunk["Total Amount Paid Per Line"])

        valid_dates = date.dropna()
        n_bad_date += n - len(valid_dates)
        if len(valid_dates):
            cmin, cmax = valid_dates.min(), valid_dates.max()
            date_min_seen = cmin if date_min_seen is None else min(date_min_seen, cmin)
            date_max_seen = cmax if date_max_seen is None else max(date_max_seen, cmax)

        in_window = date.notna() & (date >= WINDOW_START) & (date <= WINDOW_END)
        n_out_of_window += int((~in_window).sum())

        piece = pd.DataFrame({
            "bill_id": bill_id, "bill_detail_id": bill_detail_id, "line_number": line_number,
            "date": date, "pos": pos, "svc_from": svc_from, "svc_to": svc_to, "npi": npi,
            "charge_line": charge_line, "paid_line": paid_line,
        })[in_window.to_numpy()]
        detail_pieces.append(piece)

        if i % 2 == 0:
            log(f"  Pass A chunk {i}: {n_detail_total:,} rows so far ({(time.time()-t0)/60:.1f} min)")

    dl = pd.concat(detail_pieces, ignore_index=True)
    del detail_pieces
    log(f"Pass A done: {n_detail_total:,} detail rows read in {(time.time()-t0)/60:.1f} min "
        f"({len(dl):,} in window)")

    if not skip_exact_tripwires and n_detail_total != 3_295_844:
        stop(f"T0e FAILED: CSV-aware detail record count is {n_detail_total:,}, expected 3,295,844 "
             f"(plan §1.6, §8 item 4). Embedded newlines or a changed file — report to user.")
    log(f"T0e: CSV-aware detail record count = {n_detail_total:,}"
        + ("" if skip_exact_tripwires else " (matches plan §1.1 exactly)"))

    if n_bad_date > 0:
        stop(f"T0f FAILED: {n_bad_date} unparseable Bill Selection Date value(s) in detail file.")
    if not skip_exact_tripwires and (date_min_seen != WINDOW_START or date_max_seen != WINDOW_END):
        stop(f"T0f FAILED: detail date range {date_min_seen}..{date_max_seen}, expected "
             f"{WINDOW_START.date()}..{WINDOW_END.date()}.")
    log(f"T0f OK: detail Bill Selection Date range {date_min_seen}..{date_max_seen}, 0 unparseable.")

    if n_out_of_window > 0:
        log(f"*** T0g: {n_out_of_window:,} detail row(s) fall OUTSIDE the window and are excluded "
            f"from all window-scoped counts below. This contradicts §1.5's read of the file. ***")
    else:
        log("T0g OK: 0 detail rows removed by the window filter.")

    n_detail_lines_in_window = len(dl)

    # ── bill-level aggregate (hd_bills_detail.parquet) ──────────
    dl_valid_bid = dl.dropna(subset=["bill_id"]).copy()
    dl_valid_bid["bill_id"] = dl_valid_bid["bill_id"].astype("int64")
    n_bad_bill_id = len(dl) - len(dl_valid_bid)
    if n_bad_bill_id:
        log(f"  {n_bad_bill_id} detail line(s) have unparseable Bill ID — excluded from bill aggregation.")

    g = dl_valid_bid.groupby("bill_id")
    pos_counts = (dl_valid_bid.dropna(subset=["pos"]).groupby(["bill_id", "pos"]).size()
                  .rename("n").reset_index())
    pos_counts_sorted = pos_counts.sort_values(["bill_id", "n"], ascending=[True, False])
    pos_modal = (pos_counts_sorted.drop_duplicates(subset="bill_id", keep="first")
                 .set_index("bill_id")["pos"].rename("pos_modal"))
    n_distinct_pos = pos_counts.groupby("bill_id").size().rename("n_distinct_pos")

    npi_pairs = dl_valid_bid.dropna(subset=["npi"])[["bill_id", "npi"]].drop_duplicates()
    n_distinct_npi = npi_pairs.groupby("bill_id").size().rename("n_distinct_npi")

    bills = pd.concat([
        g.size().rename("n_lines"),
        n_distinct_pos, pos_modal,
        g["svc_from"].min().rename("svc_from_min"),
        g["svc_from"].max().rename("svc_from_max"),
        g["charge_line"].sum().rename("charge_line_sum"),
        g["paid_line"].sum().rename("paid_line_sum"),
        g["npi"].count().rename("n_lines_with_npi"),
        n_distinct_npi,
    ], axis=1).reset_index()
    bills["n_distinct_pos"] = bills["n_distinct_pos"].fillna(0).astype("int64")
    bills["n_distinct_npi"] = bills["n_distinct_npi"].fillna(0).astype("int64")
    bills = bills[["bill_id", "n_lines", "n_distinct_pos", "pos_modal", "svc_from_min",
                   "svc_from_max", "charge_line_sum", "paid_line_sum", "n_lines_with_npi",
                   "n_distinct_npi"]]

    bills_parquet.parent.mkdir(parents=True, exist_ok=True)
    bills.to_parquet(bills_parquet, index=False)
    log(f"Wrote {bills_parquet} ({len(bills):,} rows)")

    n_detail_bills = len(bills)

    # T2a — uniqueness within detail (plan §4, not a stop condition — report and continue)
    n_dup_bill_detail_id = int(dl["bill_detail_id"].dropna().duplicated().sum())
    n_dup_bill_line = int(dl.dropna(subset=["bill_id", "line_number"])
                           [["bill_id", "line_number"]].duplicated().sum())
    dup_cols = ["bill_id", "bill_detail_id", "line_number", "date", "pos", "svc_from", "svc_to",
                "npi", "charge_line", "paid_line"]
    n_exact_dup_rows = int(dl.duplicated(subset=dup_cols).sum())
    log(f"T2a: {n_dup_bill_detail_id} duplicate Bill Detail ID(s), {n_dup_bill_line} duplicate "
        f"(Bill ID, Line Number) pair(s), {n_exact_dup_rows} exact-duplicate row(s) — not deduped.")

    # ══════════════════════════════════════════════════════════
    # Pass B — header file (full historical file, all 26.8M rows)
    # ══════════════════════════════════════════════════════════
    log("\n--- Pass B: header file (full file, for T2d orphan scan) ---")
    t0 = time.time()
    detail_bid_set = set(int(x) for x in bills["bill_id"].tolist())

    header_pieces = []
    orphan_pieces = []
    n_header_total = 0
    n_header_bad_date = 0
    h_date_min_seen = h_date_max_seen = None
    n_zip_home_raw_notna_all = n_zip_fac_raw_notna_all = n_zip_employer_raw_notna_all = 0

    reader = pd.read_csv(HEADER_PATH, usecols=HEADER_USECOLS, dtype=str,
                          chunksize=CHUNKSIZE, nrows=nrows)
    for i, chunk in enumerate(reader):
        n = len(chunk)
        n_header_total += n

        date = norm_date(chunk["Bill Selection Date"])
        bill_id = norm_bill_id(chunk["Bill ID"])
        raw_home = chunk["Employee Mailing Postal Code"]
        raw_employer = chunk["Employer Physical Postal Code"]
        raw_fac = chunk["Facility Postal Code"]
        zip_home = norm_zip5(raw_home)
        zip_employer = norm_zip5(raw_employer)
        zip_fac = norm_zip5(raw_fac)
        unique_bill_id = chunk["Unique Bill ID Number"]
        charge_bill = parse_money(chunk["Total Charge Per Bill"])
        paid_bill = parse_money(chunk["Total Amount Paid Per Bill"])

        valid_dates = date.dropna()
        n_header_bad_date += n - len(valid_dates)
        if len(valid_dates):
            cmin, cmax = valid_dates.min(), valid_dates.max()
            h_date_min_seen = cmin if h_date_min_seen is None else min(h_date_min_seen, cmin)
            h_date_max_seen = cmax if h_date_max_seen is None else max(h_date_max_seen, cmax)

        in_window = (date.notna() & (date >= WINDOW_START) & (date <= WINDOW_END)).to_numpy()

        n_zip_home_raw_notna_all += int(raw_home.notna().sum())
        n_zip_employer_raw_notna_all += int(raw_employer.notna().sum())
        n_zip_fac_raw_notna_all += int(raw_fac.notna().sum())

        if in_window.any():
            piece = pd.DataFrame({
                "bill_id": bill_id, "date": date,
                "zip_home": zip_home, "zip_home_raw_notna": raw_home.notna(),
                "zip_fac": zip_fac, "zip_fac_raw_notna": raw_fac.notna(),
                "zip_employer": zip_employer, "zip_employer_raw_notna": raw_employer.notna(),
                "charge_bill": charge_bill, "paid_bill": paid_bill,
                "unique_bill_id": unique_bill_id,
            })[in_window]
            header_pieces.append(piece)

        out_mask = ~in_window
        if out_mask.any():
            bid_out = bill_id[out_mask]
            hit = bid_out.notna() & bid_out.isin(detail_bid_set)
            if hit.any():
                orphan_pieces.append(pd.DataFrame({
                    "bill_id": bid_out[hit].astype("int64"),
                    "found_date": date[out_mask][hit],
                }))

        if i % 10 == 0:
            log(f"  Pass B chunk {i}: {n_header_total:,} rows so far ({(time.time()-t0)/60:.1f} min)")

    if header_pieces:
        header_win = pd.concat(header_pieces, ignore_index=True)
    else:
        # No chunk produced an in-window row (can happen under --nrows: the header
        # file is not date-sorted, unlike detail — plan §1.5). Build an empty frame
        # with the same dtypes a non-empty concat would have, so downstream .dt/.str
        # accessors don't crash on a plain object-dtype empty DataFrame.
        header_win = pd.DataFrame({
            "bill_id": pd.array([], dtype="Int64"),
            "date": pd.array([], dtype="datetime64[ns]"),
            "zip_home": pd.array([], dtype="object"),
            "zip_home_raw_notna": pd.array([], dtype="bool"),
            "zip_fac": pd.array([], dtype="object"),
            "zip_fac_raw_notna": pd.array([], dtype="bool"),
            "zip_employer": pd.array([], dtype="object"),
            "zip_employer_raw_notna": pd.array([], dtype="bool"),
            "charge_bill": pd.array([], dtype="float64"),
            "paid_bill": pd.array([], dtype="float64"),
            "unique_bill_id": pd.array([], dtype="object"),
        })
    del header_pieces
    log(f"Pass B done: {n_header_total:,} header rows read in {(time.time()-t0)/60:.1f} min "
        f"({len(header_win):,} in window)")

    for col in ["zip_home", "zip_fac", "zip_employer"]:
        vals = header_win[col].dropna()
        assert (vals.str.len() == 5).all(), f"{col} contains non-5-digit values (tripwire §7)"

    n_header_bills = len(header_win)
    n_dup_header_bid = int(header_win["bill_id"].dropna().duplicated().sum())
    log(f"T2a: {n_dup_header_bid} duplicate Bill ID(s) within the header window.")

    header_out_paths_ready = header_win[["bill_id", "date", "zip_home", "zip_fac", "zip_employer",
                                          "charge_bill", "paid_bill", "unique_bill_id"]]
    header_parquet.parent.mkdir(parents=True, exist_ok=True)
    header_out_paths_ready.to_parquet(header_parquet, index=False)
    log(f"Wrote {header_parquet} ({len(header_out_paths_ready):,} rows)")

    # ══════════════════════════════════════════════════════════
    # T1 — Volume (Q1)
    # ══════════════════════════════════════════════════════════
    log("\n--- T1: Volume ---")
    lines_per_bill_stats = bills["n_lines"].describe(percentiles=[.5, .9, .99])

    all_dates = pd.date_range(WINDOW_START, WINDOW_END, freq="D")
    daily_header_bills = (header_win.groupby(header_win["date"].dt.normalize()).size()
                           .reindex(all_dates, fill_value=0))
    daily_detail_bills = (dl_valid_bid.groupby(dl_valid_bid["date"].dt.normalize())["bill_id"]
                           .nunique().reindex(all_dates, fill_value=0))
    daily_detail_lines = (dl.groupby(dl["date"].dt.normalize()).size()
                           .reindex(all_dates, fill_value=0))
    svc_in_win_mask = (dl["svc_from"] >= WINDOW_START) & (dl["svc_from"] <= WINDOW_END)
    daily_detail_lines_svc = (dl.loc[svc_in_win_mask].groupby(
        dl.loc[svc_in_win_mask, "svc_from"].dt.normalize()).size().reindex(all_dates, fill_value=0))

    daily_counts = pd.DataFrame({
        "date": all_dates,
        "n_header_bills": daily_header_bills.to_numpy(),
        "n_detail_bills": daily_detail_bills.to_numpy(),
        "n_detail_lines": daily_detail_lines.to_numpy(),
        "n_detail_lines_by_svcdate": daily_detail_lines_svc.to_numpy(),
    })
    daily_csv.parent.mkdir(parents=True, exist_ok=True)
    daily_counts.to_csv(daily_csv, index=False)
    log(f"Wrote {daily_csv} ({len(daily_counts)} rows)")

    corr_pearson = daily_counts["n_header_bills"].corr(daily_counts["n_detail_bills"], method="pearson")
    corr_spearman = daily_counts["n_header_bills"].corr(daily_counts["n_detail_bills"], method="spearman")
    ratio = daily_counts["n_detail_bills"] / daily_counts["n_header_bills"].replace(0, np.nan)
    days_header_only = int(((daily_counts["n_header_bills"] > 0) & (daily_counts["n_detail_bills"] == 0)).sum())
    days_detail_only = int(((daily_counts["n_header_bills"] == 0) & (daily_counts["n_detail_bills"] > 0)).sum())

    t1h = 100 * abs(n_header_bills - n_detail_bills) / n_header_bills if n_header_bills else np.nan
    log(f"T1a n_header_bills={n_header_bills:,}  T1b n_detail_lines={n_detail_lines_in_window:,}  "
        f"T1c n_detail_bills={n_detail_bills:,}")
    log(f"T1d lines_per_bill mean={n_detail_lines_in_window/n_detail_bills if n_detail_bills else np.nan:.3f}  "
        f"median={lines_per_bill_stats['50%']:.1f}  p90={lines_per_bill_stats['90%']:.1f}  "
        f"p99={lines_per_bill_stats['99%']:.1f}  max={lines_per_bill_stats['max']:.0f}")
    log(f"T1f pearson={corr_pearson:.4f}  spearman={corr_spearman:.4f}  "
        f"ratio mean={ratio.mean():.3f} min={ratio.min():.3f} max={ratio.max():.3f}")
    log(f"T1g days_header_only_nonzero={days_header_only}  days_detail_only_nonzero={days_detail_only}")
    log(f"T1h bill-count parity = {t1h:.3f}%")

    # ══════════════════════════════════════════════════════════
    # T2 — Linkage (gates Q2/Q3)
    # ══════════════════════════════════════════════════════════
    log("\n--- T2: Linkage ---")
    header_bid_set = set(int(x) for x in header_win["bill_id"].dropna().tolist())
    detail_bids_matched_mask = bills["bill_id"].isin(header_bid_set)
    n_detail_bills_matched = int(detail_bids_matched_mask.sum())
    join_rate_bills = n_detail_bills_matched / n_detail_bills if n_detail_bills else 0.0
    lines_on_matched_bills = int(bills.loc[detail_bids_matched_mask, "n_lines"].sum())
    join_rate_lines = lines_on_matched_bills / n_detail_lines_in_window if n_detail_lines_in_window else 0.0

    if join_rate_bills < 0.95:
        if skip_exact_tripwires:
            log(f"*** T2b: join rate is {100*join_rate_bills:.2f}% (< 95%), but this is a "
                f"capped/smoke run — the header file is not date-sorted (plan §1.5), so a row-capped "
                f"sample is not expected to overlap the detail window. NOT stopping; this check is "
                f"only enforced on a full run. ***")
        else:
            stop(f"T2b FAILED: detail->header join rate is {100*join_rate_bills:.2f}% (< 95%). "
                 f"The two extracts are not the same cohort (plan §8 item 5).")
    log(f"T2b: join rate = {100*join_rate_bills:.3f}% of bills, {100*join_rate_lines:.3f}% of lines"
        + (" (>= 99% expected)" if join_rate_bills >= 0.99 else " (below 99% expectation)"))

    bill_ids_in_detail = set(bills["bill_id"].tolist())
    header_win_has_detail = header_win["bill_id"].isin(bill_ids_in_detail)
    reverse_coverage = header_win_has_detail.mean() if len(header_win) else np.nan
    log(f"T2c: reverse coverage — {100*reverse_coverage:.3f}% of header-window bills have >=1 detail line.")

    orphan_ids = bills.loc[~detail_bids_matched_mask, "bill_id"]
    orphans_found_df = (pd.concat(orphan_pieces, ignore_index=True) if orphan_pieces else
                         pd.DataFrame(columns=["bill_id", "found_date"]))
    orphans_found_df = orphans_found_df.drop_duplicates(subset="bill_id")
    orphan_report = orphan_ids.to_frame("bill_id").merge(orphans_found_df, on="bill_id", how="left")
    orphan_report["found_elsewhere"] = orphan_report["found_date"].notna()
    n_orphan_found_elsewhere = int(orphan_report["found_elsewhere"].sum())
    n_orphan_absent_everywhere = len(orphan_report) - n_orphan_found_elsewhere
    pct_orphan_absent = 100 * n_orphan_absent_everywhere / n_detail_bills if n_detail_bills else 0.0

    if pct_orphan_absent >= 0.5:
        log(f"T2d: {pct_orphan_absent:.3f}% of detail bills ({n_orphan_absent_everywhere:,}) are "
            f"orphaned even after scanning the full historical header.")
        if args.scan_all_prof:
            log("--scan-all-prof: extending scan to 2021+ professional headers...")
            still_missing = set(orphan_report.loc[~orphan_report["found_elsewhere"], "bill_id"].tolist())
            extra_files = [fc["name"] for fc in HEALTH["files"]
                           if fc["dataset"] == "prof" and fc["name"] != HC["header_file"]]
            for fname in extra_files:
                fpath = RAW_DIR / fname
                if not fpath.exists() or not still_missing:
                    continue
                for chunk in pd.read_csv(fpath, usecols=["Bill Selection Date", "Bill ID"],
                                          dtype=str, chunksize=CHUNKSIZE):
                    bid = norm_bill_id(chunk["Bill ID"])
                    date_c = norm_date(chunk["Bill Selection Date"])
                    hit = bid.isin(still_missing)
                    if hit.any():
                        for b, d in zip(bid[hit].astype("int64"), date_c[hit]):
                            mask = orphan_report["bill_id"] == b
                            orphan_report.loc[mask, "found_date"] = d
                            orphan_report.loc[mask, "found_elsewhere"] = True
                            still_missing.discard(b)
                    if not still_missing:
                        break
                log(f"  scanned {fname}: {len(still_missing)} bill(s) still unresolved")
            n_orphan_found_elsewhere = int(orphan_report["found_elsewhere"].sum())
            n_orphan_absent_everywhere = len(orphan_report) - n_orphan_found_elsewhere
        else:
            log("  Pass --scan-all-prof to check the 2021+ professional headers.")
    else:
        log(f"T2d OK: only {pct_orphan_absent:.3f}% of detail bills orphaned everywhere in the header.")

    orphans_csv.parent.mkdir(parents=True, exist_ok=True)
    orphan_report.sort_values("bill_id").head(1000).to_csv(orphans_csv, index=False)
    log(f"Wrote {orphans_csv} ({min(1000, len(orphan_report))} of {len(orphan_report)} orphan rows)")

    recon = (bills.loc[detail_bids_matched_mask, ["bill_id", "charge_line_sum", "paid_line_sum"]]
             .merge(header_win[["bill_id", "charge_bill", "paid_bill"]], on="bill_id", how="left"))
    recon["diff_charge"] = recon["charge_line_sum"] - recon["charge_bill"]
    recon["diff_paid"] = recon["paid_line_sum"] - recon["paid_bill"]

    def reconcile_stats(diff: pd.Series) -> dict:
        diff = diff.dropna()
        return dict(
            exact_pct=100 * (diff.abs() < 0.005).mean() if len(diff) else np.nan,
            within_cent_pct=100 * (diff.abs() <= 0.01).mean() if len(diff) else np.nan,
            median_abs_diff=diff.abs().median() if len(diff) else np.nan,
            p95_abs_diff=diff.abs().quantile(0.95) if len(diff) else np.nan,
            truncated_pct=100 * (diff < -0.01).mean() if len(diff) else np.nan,
        )

    recon_charge_stats = reconcile_stats(recon["diff_charge"])
    recon_paid_stats = reconcile_stats(recon["diff_paid"])
    log(f"T2e charge: exact={recon_charge_stats['exact_pct']:.2f}%  "
        f"within_cent={recon_charge_stats['within_cent_pct']:.2f}%  "
        f"median|diff|={recon_charge_stats['median_abs_diff']:.4f}  "
        f"truncated={recon_charge_stats['truncated_pct']:.2f}%")
    log(f"T2e paid:   exact={recon_paid_stats['exact_pct']:.2f}%  "
        f"within_cent={recon_paid_stats['within_cent_pct']:.2f}%  "
        f"median|diff|={recon_paid_stats['median_abs_diff']:.4f}  "
        f"truncated={recon_paid_stats['truncated_pct']:.2f}%")

    ubid_per_bid = header_win.groupby("bill_id")["unique_bill_id"].nunique()
    bid_per_ubid = header_win.groupby("unique_bill_id")["bill_id"].nunique()
    max_ubid_per_bid = int(ubid_per_bid.max()) if len(ubid_per_bid) else 0
    max_bid_per_ubid = int(bid_per_ubid.max()) if len(bid_per_ubid) else 0
    t2f_is_1to1 = max_ubid_per_bid <= 1 and max_bid_per_ubid <= 1
    log(f"T2f: Unique Bill ID Number <-> Bill ID is {'1:1' if t2f_is_1to1 else 'NOT 1:1'} "
        f"(max Unique-per-Bill={max_ubid_per_bid}, max Bill-per-Unique={max_bid_per_ubid})")

    linkage_rows = [
        {"metric": "n_header_bills", "value": n_header_bills},
        {"metric": "n_detail_bills", "value": n_detail_bills},
        {"metric": "n_detail_lines", "value": n_detail_lines_in_window},
        {"metric": "n_dup_bill_detail_id", "value": n_dup_bill_detail_id},
        {"metric": "n_dup_bill_line_number", "value": n_dup_bill_line},
        {"metric": "n_exact_dup_detail_rows", "value": n_exact_dup_rows},
        {"metric": "n_dup_header_bill_id_in_window", "value": n_dup_header_bid},
        {"metric": "join_rate_bills_pct", "value": 100 * join_rate_bills},
        {"metric": "join_rate_lines_pct", "value": 100 * join_rate_lines},
        {"metric": "reverse_coverage_pct", "value": 100 * reverse_coverage},
        {"metric": "n_orphan_bills", "value": len(orphan_report)},
        {"metric": "n_orphan_found_elsewhere_in_header", "value": n_orphan_found_elsewhere},
        {"metric": "n_orphan_absent_everywhere", "value": n_orphan_absent_everywhere},
        {"metric": "pct_orphan_absent_of_detail_bills", "value": pct_orphan_absent},
        {"metric": "recon_charge_exact_pct", "value": recon_charge_stats["exact_pct"]},
        {"metric": "recon_charge_within_cent_pct", "value": recon_charge_stats["within_cent_pct"]},
        {"metric": "recon_charge_median_abs_diff", "value": recon_charge_stats["median_abs_diff"]},
        {"metric": "recon_charge_p95_abs_diff", "value": recon_charge_stats["p95_abs_diff"]},
        {"metric": "recon_charge_truncated_pct", "value": recon_charge_stats["truncated_pct"]},
        {"metric": "recon_paid_exact_pct", "value": recon_paid_stats["exact_pct"]},
        {"metric": "recon_paid_within_cent_pct", "value": recon_paid_stats["within_cent_pct"]},
        {"metric": "recon_paid_median_abs_diff", "value": recon_paid_stats["median_abs_diff"]},
        {"metric": "recon_paid_p95_abs_diff", "value": recon_paid_stats["p95_abs_diff"]},
        {"metric": "recon_paid_truncated_pct", "value": recon_paid_stats["truncated_pct"]},
        {"metric": "unique_bill_id_is_1to1_with_bill_id", "value": t2f_is_1to1},
        {"metric": "max_unique_bill_id_per_bill_id", "value": max_ubid_per_bid},
        {"metric": "max_bill_id_per_unique_bill_id", "value": max_bid_per_ubid},
    ]
    linkage_csv.parent.mkdir(parents=True, exist_ok=True)
    pd.DataFrame(linkage_rows).to_csv(linkage_csv, index=False)
    log(f"Wrote {linkage_csv} ({len(linkage_rows)} rows)")

    # ══════════════════════════════════════════════════════════
    # T3 — Geographic matchability (Q2, Q3)
    # ══════════════════════════════════════════════════════════
    log("\n--- T3: Geographic matchability ---")
    if geo_files_ok:
        zcta_meta_df = pd.read_csv(ZCTA_META_CSV, dtype={"zcta5": str, "cz_id": str})
        zip5_to_cz_df = pd.read_csv(ZIP5_TO_CZ_CSV, dtype={"zip5": str, "cz_id": str})
        zcta510_set = set(zcta_meta_df.loc[zcta_meta_df["zcta_vintage"] == "zcta510", "zcta5"])
        zcta520_set = set(zcta_meta_df.loc[zcta_meta_df["zcta_vintage"] == "zcta520", "zcta5"])
        zcta_union_set = zcta510_set | zcta520_set
        cz_map = dict(zip(zip5_to_cz_df["zip5"], zip5_to_cz_df["cz_id"]))
    else:
        zcta510_set = zcta_union_set = set()
        cz_map = {}

    geo_rows = []
    for test, geo in [("T3a", "zip_home"), ("T3b", "zip_fac"), ("T3g", "zip_employer")]:
        ladder = compute_ladder(len(header_win), header_win[f"{geo}_raw_notna"], header_win[geo],
                                 zcta510_set, zcta_union_set, cz_map)
        geo_rows.append({"test": test, "path": "P1_header_direct", "geo": geo,
                          "unit": "header_bill", **ladder})

    line_join = dl[["bill_id"]].merge(
        header_win[["bill_id", "zip_home", "zip_home_raw_notna", "zip_fac", "zip_fac_raw_notna"]],
        on="bill_id", how="left")
    for geo in ["zip_home", "zip_fac"]:
        ladder = compute_ladder(len(line_join), line_join[f"{geo}_raw_notna"], line_join[geo],
                                 zcta510_set, zcta_union_set, cz_map)
        geo_rows.append({"test": "T3c", "path": "P2_detail_via_join", "geo": geo,
                          "unit": "detail_line", **ladder})

    geo_matrix = pd.DataFrame(geo_rows)
    stage_cols = ["stage1_total", "stage2_raw_nonmissing", "stage3_valid_zip5", "stage4_zcta510",
                  "stage5_zcta_union", "stage6_cz_resolved"]
    for i, col in enumerate(stage_cols):
        geo_matrix[f"{col}_pct_of_total"] = 100 * geo_matrix[col] / geo_matrix["stage1_total"]
        if i > 0:
            prev = stage_cols[i - 1]
            geo_matrix[f"{col}_pct_of_prev"] = 100 * geo_matrix[col] / geo_matrix[prev].replace(0, np.nan)

    if geo_files_ok:
        broken = geo_matrix[geo_matrix["stage6_cz_resolved"] < geo_matrix["stage4_zcta510"]]
        if not broken.empty:
            stop(f"§5/§8 item 7: CZ-resolved count is LOWER than era-strict ZCTA count for "
                 f"{broken[['test','geo']].to_dict('records')} — the crosswalk join is broken.")
        log("Confirmed: CZ match rate >= era-strict ZCTA match rate in every row of the geo matrix.")

    geo_matrix_csv.parent.mkdir(parents=True, exist_ok=True)
    geo_matrix.to_csv(geo_matrix_csv, index=False)
    log(f"Wrote {geo_matrix_csv} ({len(geo_matrix)} rows)")

    # T3d — line-weighting test
    t3d_rows = []
    for geo in ["zip_home", "zip_fac"]:
        bill_row = geo_matrix[(geo_matrix["test"].isin(["T3a", "T3b"])) & (geo_matrix["geo"] == geo)].iloc[0]
        line_row = geo_matrix[(geo_matrix["test"] == "T3c") & (geo_matrix["geo"] == geo)].iloc[0]
        for stage in ["stage4_zcta510", "stage6_cz_resolved"]:
            bill_rate = 100 * bill_row[stage] / bill_row["stage1_total"]
            line_rate = 100 * line_row[stage] / line_row["stage1_total"]
            diff = line_rate - bill_rate
            t3d_rows.append({"geo": geo, "stage": stage, "bill_weighted_pct": bill_rate,
                              "line_weighted_pct": line_rate, "diff_pp": diff,
                              "material_gte_0.5pp": abs(diff) >= 0.5})
    t3d_df = pd.DataFrame(t3d_rows)
    log("T3d line-weighting:\n" + t3d_df.to_string(index=False))

    matched_bill_ids_home = set(header_win.loc[header_win["zip_home"].isin(zcta510_set), "bill_id"])
    bills["_zcta_matched_home"] = bills["bill_id"].isin(matched_bill_ids_home)
    lines_per_bill_by_match = bills.groupby("_zcta_matched_home")["n_lines"].mean()
    log(f"T3d: mean lines/bill — ZCTA-matched(home)="
        f"{lines_per_bill_by_match.get(True, np.nan):.3f}, "
        f"unmatched={lines_per_bill_by_match.get(False, np.nan):.3f}")

    # T3e — top unmatched ZIPs
    def annotate_top(vc: pd.Series, n=25) -> pd.DataFrame:
        d = vc.head(n).rename("n").reset_index().rename(columns={"index": "zip5"})
        if "zip5" not in d.columns:
            d = d.rename(columns={d.columns[0]: "zip5"})
        d["known_tdi_pobox"] = d["zip5"].isin(KNOWN_TDI_POBOX)
        d["out_of_state"] = ~d["zip5"].astype(str).str.startswith(TX_ZIP_PREFIXES)
        return d

    top_unmatched_p1_home = annotate_top(
        header_win.loc[header_win["zip_home"].notna() & ~header_win["zip_home"].isin(zcta510_set),
                        "zip_home"].value_counts())
    top_unmatched_p1_fac = annotate_top(
        header_win.loc[header_win["zip_fac"].notna() & ~header_win["zip_fac"].isin(zcta510_set),
                        "zip_fac"].value_counts())
    top_unmatched_p2_home = annotate_top(
        line_join.loc[line_join["zip_home"].notna() & ~line_join["zip_home"].isin(zcta510_set),
                       "zip_home"].value_counts())
    top_unmatched_p2_fac = annotate_top(
        line_join.loc[line_join["zip_fac"].notna() & ~line_join["zip_fac"].isin(zcta510_set),
                       "zip_fac"].value_counts())

    # T3f — cross-check against tx_zcta_daily_panel.parquet
    t3f_home_match = t3f_fac_match = None
    panel_home_sum = panel_fac_sum = None
    if geo_files_ok and not skip_exact_tripwires:
        zcta_panel = pd.read_parquet(ZCTA_PANEL_PARQUET,
                                      columns=["zcta5", "date", "visits_prof_home", "visits_prof_fac"])
        zcta_panel["date"] = pd.to_datetime(zcta_panel["date"])
        win_mask = (zcta_panel["date"] >= WINDOW_START) & (zcta_panel["date"] <= WINDOW_END)
        panel_home_sum = int(zcta_panel.loc[win_mask, "visits_prof_home"].sum(skipna=True))
        panel_fac_sum = int(zcta_panel.loc[win_mask, "visits_prof_fac"].sum(skipna=True))
        stage4_home = int(geo_matrix.loc[geo_matrix["test"] == "T3a", "stage4_zcta510"].iloc[0])
        stage4_fac = int(geo_matrix.loc[geo_matrix["test"] == "T3b", "stage4_zcta510"].iloc[0])
        t3f_home_match = panel_home_sum == stage4_home
        t3f_fac_match = panel_fac_sum == stage4_fac
        if not (t3f_home_match and t3f_fac_match):
            stop(f"T3f FAILED (plan §8 item 6): panel sums (home={panel_home_sum:,}, "
                 f"fac={panel_fac_sum:,}) do not match T3a/T3b stage-4 counts "
                 f"(home={stage4_home:,}, fac={stage4_fac:,}). New code or Step 15 is wrong.")
        log(f"T3f OK: panel_home_sum={panel_home_sum:,} == stage4_home={stage4_home:,}; "
            f"panel_fac_sum={panel_fac_sum:,} == stage4_fac={stage4_fac:,}.")
    else:
        log("T3f SKIPPED (geo files missing or capped-rows mode).")

    # ══════════════════════════════════════════════════════════
    # T4 — Place of service
    # ══════════════════════════════════════════════════════════
    log("\n--- T4: Place of service ---")
    pos_labels = load_pos_labels()
    pos_dist_lines = dl["pos"].value_counts(dropna=False)
    pos_dist_bills = bills["pos_modal"].value_counts(dropna=False)
    pct_multi_pos = 100 * (bills["n_distinct_pos"] > 1).mean()
    log(f"T4b: {pct_multi_pos:.2f}% of bills have lines spanning >1 distinct POS.")

    bill_geo = (header_win[["bill_id", "zip_home", "zip_fac"]]
                .merge(bills[["bill_id", "pos_modal", "n_lines"]], on="bill_id", how="inner"))
    bill_geo["agree"] = (bill_geo["zip_home"] == bill_geo["zip_fac"]) & bill_geo["zip_home"].notna()
    bill_geo["zip_fac_matched"] = bill_geo["zip_fac"].isin(zcta510_set)

    pos_geo = (bill_geo.groupby("pos_modal")
               .agg(n_bills=("bill_id", "size"),
                    agreement_rate_zip_home_eq_fac_pct=("agree", lambda s: 100 * s.mean()),
                    zip_fac_stage4_match_rate_pct=("zip_fac_matched", lambda s: 100 * s.mean()))
               .reset_index())
    pos_geo["pct_of_bills"] = 100 * pos_geo["n_bills"] / pos_geo["n_bills"].sum()
    pos_geo["label"] = pos_geo["pos_modal"].map(pos_labels)
    pos_geo = pos_geo[["pos_modal", "label", "n_bills", "pct_of_bills",
                        "agreement_rate_zip_home_eq_fac_pct", "zip_fac_stage4_match_rate_pct"]]
    pos_geo = pos_geo.sort_values("n_bills", ascending=False)

    pos_geo_csv.parent.mkdir(parents=True, exist_ok=True)
    pos_geo.to_csv(pos_geo_csv, index=False)
    log(f"Wrote {pos_geo_csv} ({len(pos_geo)} rows)")
    log("T4c/T4d by modal POS:\n" + pos_geo.to_string(index=False))

    pct_lines_with_npi = 100 * dl["npi"].notna().mean()
    n_distinct_npi_total = int(dl["npi"].nunique(dropna=True))
    pct_bills_single_npi = 100 * (bills["n_distinct_npi"] <= 1).mean()
    log(f"T4e: {pct_lines_with_npi:.2f}% of lines have an NPI, {n_distinct_npi_total:,} distinct NPIs, "
        f"{pct_bills_single_npi:.2f}% of bills have a single NPI across all lines.")

    # ══════════════════════════════════════════════════════════
    # T5 — Date semantics
    # ══════════════════════════════════════════════════════════
    log("\n--- T5: Date semantics ---")
    dl["lag_days"] = (dl["svc_from"] - dl["date"]).dt.days
    lag = dl["lag_days"].dropna()
    lag_stats = {
        "min": lag.min(), "p1": lag.quantile(0.01), "p25": lag.quantile(0.25),
        "median": lag.quantile(0.5), "p75": lag.quantile(0.75), "p99": lag.quantile(0.99),
        "max": lag.max(), "pct_negative": 100 * (lag < 0).mean(),
        "pct_gt_365": 100 * (lag > 365).mean(), "pct_gt_1000": 100 * (lag > 1000).mean(),
    }
    log(f"T5a lag(days): min={lag_stats['min']:.0f} p1={lag_stats['p1']:.0f} "
        f"p25={lag_stats['p25']:.0f} median={lag_stats['median']:.0f} p75={lag_stats['p75']:.0f} "
        f"p99={lag_stats['p99']:.0f} max={lag_stats['max']:.0f}  "
        f"neg={lag_stats['pct_negative']:.3f}%  >365d={lag_stats['pct_gt_365']:.3f}%  "
        f">1000d={lag_stats['pct_gt_1000']:.3f}%")

    span_days = (bills["svc_from_max"] - bills["svc_from_min"]).dt.days
    pct_single_svc_date = 100 * (span_days == 0).mean()
    span_stats = span_days.describe(percentiles=[.25, .5, .75, .9, .99])
    log(f"T5b: {pct_single_svc_date:.2f}% of bills have all lines on one service date. "
        f"Span(days): median={span_stats['50%']:.0f} p90={span_stats['90%']:.0f} "
        f"p99={span_stats['99%']:.0f} max={span_stats['max']:.0f}")

    both_svc = dl.dropna(subset=["svc_from", "svc_to"])
    violation_rate = 100 * (both_svc["svc_to"] < both_svc["svc_from"]).mean() if len(both_svc) else np.nan
    log(f"T5c: Service Line To Date < From Date violation rate = {violation_rate:.4f}%")

    daily_by_sel = daily_counts.set_index("date")["n_detail_lines"]
    daily_by_svc = daily_counts.set_index("date")["n_detail_lines_by_svcdate"]
    mean_abs_daily_diff = (daily_by_sel - daily_by_svc).abs().mean()
    corr_sel_svc = daily_by_sel.corr(daily_by_svc)
    pct_svc_outside_window = 100 * (~svc_in_win_mask).mean()
    log(f"T5d: corr(selection-date series, service-date series)={corr_sel_svc:.4f}  "
        f"mean|daily diff|={mean_abs_daily_diff:.1f}  "
        f"{pct_svc_outside_window:.2f}% of the selection-date cohort has a service date outside the window.")

    dow_sel = dl["date"].dt.dayofweek.value_counts().sort_index()
    dow_svc = dl.loc[svc_in_win_mask, "svc_from"].dt.dayofweek.value_counts().sort_index()
    dow_names = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
    dow_tbl = pd.DataFrame({"day": dow_names,
                             "n_by_selection_date": dow_sel.reindex(range(7), fill_value=0).to_numpy(),
                             "n_by_service_date": dow_svc.reindex(range(7), fill_value=0).to_numpy()})
    log("T5e day-of-week profile:\n" + dow_tbl.to_string(index=False))

    svc_lag_rows = [{"metric": k, "value": v} for k, v in lag_stats.items()]
    svc_lag_rows += [
        {"metric": "pct_bills_single_svc_date", "value": pct_single_svc_date},
        {"metric": "span_median_days", "value": span_stats["50%"]},
        {"metric": "span_p90_days", "value": span_stats["90%"]},
        {"metric": "span_p99_days", "value": span_stats["99%"]},
        {"metric": "span_max_days", "value": span_stats["max"]},
        {"metric": "svc_to_before_from_violation_pct", "value": violation_rate},
        {"metric": "corr_selection_vs_service_daily", "value": corr_sel_svc},
        {"metric": "mean_abs_daily_diff_selection_vs_service", "value": mean_abs_daily_diff},
        {"metric": "pct_selection_cohort_with_svc_outside_window", "value": pct_svc_outside_window},
    ]
    svc_lag_csv.parent.mkdir(parents=True, exist_ok=True)
    pd.DataFrame(svc_lag_rows).to_csv(svc_lag_csv, index=False)
    log(f"Wrote {svc_lag_csv} ({len(svc_lag_rows)} rows)")

    # ══════════════════════════════════════════════════════════
    # Figures
    # ══════════════════════════════════════════════════════════
    if args.figs:
        try:
            import matplotlib
            matplotlib.use("Agg")
            import matplotlib.pyplot as plt

            fig, ax = plt.subplots(figsize=(11, 5))
            ax.plot(daily_counts["date"], daily_counts["n_header_bills"], label="header bills (selection date)")
            ax.plot(daily_counts["date"], daily_counts["n_detail_bills"], label="detail bills (selection date)")
            ax.plot(daily_counts["date"], daily_counts["n_detail_lines_by_svcdate"],
                    label="detail lines (service date)", alpha=0.6)
            ax.set_xlabel("date")
            ax.set_ylabel("count")
            ax.set_title("Header vs. detail daily counts, 2018 H1 professional billing")
            ax.legend()
            fig.tight_layout()
            FIG_PNG.parent.mkdir(parents=True, exist_ok=True)
            fig.savefig(FIG_PNG, dpi=150)
            plt.close(fig)
            log(f"Wrote {FIG_PNG}")
        except Exception as e:
            log(f"--figs requested but figure could not be written: {e}")

    # ══════════════════════════════════════════════════════════
    # hd_profile.csv
    # ══════════════════════════════════════════════════════════
    profile_rows = [
        {"file": HEADER_PATH.name, "role": "header", "n_records": n_header_total,
         "date_min": h_date_min_seen, "date_max": h_date_max_seen, "n_bad_dates": n_header_bad_date,
         "n_cols": len(header_cols_actual),
         "pct_zip_home_missing": 100 * (1 - n_zip_home_raw_notna_all / n_header_total) if n_header_total else np.nan,
         "pct_zip_fac_missing": 100 * (1 - n_zip_fac_raw_notna_all / n_header_total) if n_header_total else np.nan,
         "pct_zip_employer_missing": 100 * (1 - n_zip_employer_raw_notna_all / n_header_total) if n_header_total else np.nan},
        {"file": DETAIL_PATH.name, "role": "detail", "n_records": n_detail_total,
         "date_min": date_min_seen, "date_max": date_max_seen, "n_bad_dates": n_bad_date,
         "n_cols": len(detail_cols_actual),
         "pct_pos_missing": 100 * dl["pos"].isna().mean() if len(dl) else np.nan,
         "pct_npi_missing": 100 * dl["npi"].isna().mean() if len(dl) else np.nan,
         "pct_svc_from_missing": 100 * dl["svc_from"].isna().mean() if len(dl) else np.nan},
    ]
    profile_csv.parent.mkdir(parents=True, exist_ok=True)
    pd.DataFrame(profile_rows).to_csv(profile_csv, index=False)
    log(f"Wrote {profile_csv} ({len(profile_rows)} rows)")

    # ══════════════════════════════════════════════════════════
    # T6 — Report
    # ══════════════════════════════════════════════════════════
    log("\n--- Writing report ---")
    lines_per_bill_mean = n_detail_lines_in_window / n_detail_bills if n_detail_bills else np.nan

    if t1h < 1 and 100 * join_rate_bills >= 99:
        q1_answer = (f"**Yes.** Both files describe the same ~{n_header_bills:,} bills over 2018 H1 "
                     f"(bill-count parity {t1h:.2f}%, join rate {100*join_rate_bills:.2f}%). The "
                     f"detail file's {n_detail_lines_in_window:,} rows are service lines, "
                     f"~{lines_per_bill_mean:.2f} per bill, not extra visits.")
    elif t1h >= 5 or 100 * join_rate_bills < 95:
        q1_answer = (f"**No — these look like different cohorts** (bill-count parity {t1h:.2f}%, "
                     f"join rate {100*join_rate_bills:.2f}%). See the T2d orphan diagnosis "
                     f"({n_orphan_absent_everywhere:,} bills absent everywhere in the historical "
                     f"header). Do not treat the T3 ZIP comparison below as authoritative.")
    else:
        q1_answer = (f"**Materially the same, with a documented gap.** Bill-count parity is "
                     f"{t1h:.2f}% ({n_header_bills:,} header bills vs. {n_detail_bills:,} detail "
                     f"bills), join rate {100*join_rate_bills:.2f}%. The detail file's "
                     f"{n_detail_lines_in_window:,} rows are ~{lines_per_bill_mean:.2f} service "
                     f"lines per bill, not extra visits.")

    stage4_home_bill = geo_matrix.loc[geo_matrix["test"] == "T3a", "stage4_zcta510_pct_of_total"].iloc[0]
    stage4_home_line = geo_matrix.loc[(geo_matrix["test"] == "T3c") & (geo_matrix["geo"] == "zip_home"),
                                       "stage4_zcta510_pct_of_total"].iloc[0]
    detail_effective_home = (join_rate_bills * stage4_home_bill / 100) * 100 if not np.isnan(stage4_home_bill) else np.nan
    home_diff_row = t3d_df[(t3d_df["geo"] == "zip_home") & (t3d_df["stage"] == "stage4_zcta510")].iloc[0]
    q2_answer = (f"The header is the only file with a ZIP at all (T0d — the detail file has zero "
                 f"geographic columns). Header (P1) matches {stage4_home_bill:.2f}% of bills to an "
                 f"era-strict ZCTA on `zip_home`; the detail file's effective rate through the join "
                 f"(join rate x header rate) is ~{detail_effective_home:.2f}%, vs. its measured "
                 f"line-weighted rate of {stage4_home_line:.2f}%. Line-weighting changes the match "
                 f"rate by {home_diff_row['diff_pp']:.2f} pp — "
                 f"{'a material shift' if home_diff_row['material_gte_0.5pp'] else 'geographically equivalent; choose the file on other grounds'}.")

    stage6_home_bill = geo_matrix.loc[geo_matrix["test"] == "T3a", "stage6_cz_resolved_pct_of_total"].iloc[0]
    q3_answer = (f"Same structure at stage 6 (CZ resolution): header `zip_home` resolves "
                 f"{stage6_home_bill:.2f}% of bills to a CZ, {'higher than' if stage6_home_bill >= stage4_home_bill else 'LOWER than (crosswalk problem)'} "
                 f"the era-strict ZCTA rate of {stage4_home_bill:.2f}%, consistent with the "
                 f"vintage-union crosswalk being a strict superset of the era-strict match.")

    md = []
    md.append("# Header vs. Detail Comparison — Professional (SV1) Billing, 2018 H1\n")
    md.append(f"*Generated {time.strftime('%Y-%m-%d %H:%M:%S')} by `20_compare_header_detail.py`*\n")
    md.append("## Answers\n")
    md.append(f"**Q1 — Same number of visits?** {q1_answer}\n")
    md.append(f"**Q2 — Which is more accurate at matching ZIP codes?** {q2_answer}\n")
    md.append(f"**Q3 — Which is more accurate at matching commuting zones?** {q3_answer}\n")

    md.append("## Run metadata\n")
    md.append(f"- Window: {WINDOW_START.date()} .. {WINDOW_END.date()}\n"
               f"- Header file: `{HEADER_PATH.name}` ({h_stat.st_size/1e9:.2f} GB, "
               f"mtime {time.ctime(h_stat.st_mtime)})\n"
               f"- Detail file: `{DETAIL_PATH.name}` ({d_stat.st_size/1e6:.1f} MB, "
               f"mtime {time.ctime(d_stat.st_mtime)})\n"
               f"- Header rows read: {n_header_total:,}; detail rows read: {n_detail_total:,}\n"
               f"- Mode: {'SMOKE/CAPPED (nrows=' + str(nrows) + ')' if skip_exact_tripwires else 'FULL'}\n")

    md.append("## T1 — Volume\n")
    md.append(f"- n_header_bills = {n_header_bills:,}\n"
               f"- n_detail_lines = {n_detail_lines_in_window:,}\n"
               f"- n_detail_bills = {n_detail_bills:,}\n"
               f"- lines_per_bill: mean={lines_per_bill_mean:.3f}, median={lines_per_bill_stats['50%']:.1f}, "
               f"p90={lines_per_bill_stats['90%']:.1f}, p99={lines_per_bill_stats['99%']:.1f}, "
               f"max={lines_per_bill_stats['max']:.0f}\n"
               f"- Daily correlation (header bills vs. detail bills): pearson={corr_pearson:.4f}, "
               f"spearman={corr_spearman:.4f}\n"
               f"- Daily ratio (detail/header bills): mean={ratio.mean():.3f}, min={ratio.min():.3f}, "
               f"max={ratio.max():.3f}\n"
               f"- Days with header>0 but detail=0: {days_header_only}; "
               f"days with detail>0 but header=0: {days_detail_only}\n"
               f"- T1h bill-count parity: {t1h:.3f}%\n\n"
               f"The header is one row per **bill**; the detail is one row per **service line**. "
               f"The detail file has ~{lines_per_bill_mean:.1f}x more rows than the header over the "
               f"same period, and this is **not** more visits — it is the same bills decomposed into "
               f"procedures.\n")

    monthly = daily_counts.copy()
    monthly["month"] = monthly["date"].dt.to_period("M").astype(str)
    monthly_tbl = monthly.groupby("month")[
        ["n_header_bills", "n_detail_bills", "n_detail_lines", "n_detail_lines_by_svcdate"]].sum()
    md.append("### Monthly volume\n")
    md.append("```\n" + monthly_tbl.to_string() + "\n```\n")

    md.append("## T2 — Linkage\n")
    md.append(f"- Join rate: {100*join_rate_bills:.3f}% of bills, {100*join_rate_lines:.3f}% of lines\n"
               f"- Reverse coverage: {100*reverse_coverage:.3f}% of header-window bills have >=1 detail line\n"
               f"- Duplicates: {n_dup_bill_detail_id} dup Bill Detail ID, {n_dup_bill_line} dup "
               f"(Bill ID, Line Number), {n_exact_dup_rows} exact-duplicate detail rows, "
               f"{n_dup_header_bid} dup header Bill ID in window\n"
               f"- Orphans: {len(orphan_report):,} detail bills not in header window; "
               f"{n_orphan_found_elsewhere:,} found elsewhere in the historical header; "
               f"{n_orphan_absent_everywhere:,} ({pct_orphan_absent:.3f}%) absent everywhere"
               + (" (see `--scan-all-prof`)" if pct_orphan_absent >= 0.5 and not args.scan_all_prof else "") + "\n"
               f"- Amount reconciliation (charge): exact={recon_charge_stats['exact_pct']:.2f}%, "
               f"within $0.01={recon_charge_stats['within_cent_pct']:.2f}%, "
               f"median|diff|=${recon_charge_stats['median_abs_diff']:.4f}, "
               f"p95|diff|=${recon_charge_stats['p95_abs_diff']:.4f}, "
               f"truncated={recon_charge_stats['truncated_pct']:.2f}%\n"
               f"- Amount reconciliation (paid): exact={recon_paid_stats['exact_pct']:.2f}%, "
               f"within $0.01={recon_paid_stats['within_cent_pct']:.2f}%, "
               f"median|diff|=${recon_paid_stats['median_abs_diff']:.4f}, "
               f"p95|diff|=${recon_paid_stats['p95_abs_diff']:.4f}, "
               f"truncated={recon_paid_stats['truncated_pct']:.2f}%\n"
               f"- Unique Bill ID Number <-> Bill ID: {'1:1' if t2f_is_1to1 else 'NOT 1:1 — see plan §4 T2f caveat'}\n")

    md.append("## T3 — Geographic matchability (the core deliverable)\n")
    md.append("### The ladder, every path x geo\n")
    md.append("```\n" + geo_matrix[["test", "path", "geo", "unit"] + stage_cols].to_string(index=False) + "\n```\n")
    md.append("### T3d — line-weighting result\n")
    md.append("```\n" + t3d_df.to_string(index=False) + "\n```\n")
    md.append(f"Mean lines/bill — ZCTA-matched(home)={lines_per_bill_by_match.get(True, np.nan):.3f}, "
               f"unmatched={lines_per_bill_by_match.get(False, np.nan):.3f}\n")
    md.append("### T3e — top 25 unmatched ZIPs by path\n")
    for name, tbl in [("P1 header zip_home", top_unmatched_p1_home),
                       ("P1 header zip_fac", top_unmatched_p1_fac),
                       ("P2 detail-via-join zip_home", top_unmatched_p2_home),
                       ("P2 detail-via-join zip_fac", top_unmatched_p2_fac)]:
        md.append(f"**{name}**\n\n```\n{tbl.to_string(index=False)}\n```\n")
    md.append("### T3f — cross-check against tx_zcta_daily_panel.parquet\n")
    if t3f_home_match is not None:
        md.append(f"panel_home_sum={panel_home_sum:,} vs stage4_home — "
                   f"{'MATCH' if t3f_home_match else 'MISMATCH'}; "
                   f"panel_fac_sum={panel_fac_sum:,} vs stage4_fac — "
                   f"{'MATCH' if t3f_fac_match else 'MISMATCH'}\n")
    else:
        md.append("Skipped (geo reference files missing, or run in smoke/capped-rows mode).\n")

    md.append("## T4 — Place of service\n")
    md.append(f"- {pct_multi_pos:.2f}% of bills have lines spanning more than one distinct POS code\n"
               f"- {pct_lines_with_npi:.2f}% of detail lines carry an NPI, {n_distinct_npi_total:,} "
               f"distinct NPIs, {pct_bills_single_npi:.2f}% of bills use a single NPI across all lines "
               f"(NPI->location requires an NPPES crosswalk, not adopted — plan §1.8)\n")
    md.append("### POS distribution (lines)\n```\n" + pos_dist_lines.to_string() + "\n```\n")
    md.append("### POS distribution (modal per bill)\n```\n" + pos_dist_bills.to_string() + "\n```\n")
    md.append("### T4c/T4d — agreement and facility-ZIP match rate by modal POS\n")
    md.append("```\n" + pos_geo.to_string(index=False) + "\n```\n")

    md.append("## T5 — Date semantics\n")
    md.append(f"- Service-date lag (days, svc_from - selection date): "
               f"min={lag_stats['min']:.0f}, p1={lag_stats['p1']:.0f}, p25={lag_stats['p25']:.0f}, "
               f"median={lag_stats['median']:.0f}, p75={lag_stats['p75']:.0f}, p99={lag_stats['p99']:.0f}, "
               f"max={lag_stats['max']:.0f}; negative={lag_stats['pct_negative']:.3f}%, "
               f">365d={lag_stats['pct_gt_365']:.3f}%, >1000d={lag_stats['pct_gt_1000']:.3f}%\n"
               f"- {pct_single_svc_date:.2f}% of bills have all lines on one service date; "
               f"span median={span_stats['50%']:.0f}d, p90={span_stats['90%']:.0f}d, "
               f"p99={span_stats['99%']:.0f}d, max={span_stats['max']:.0f}d\n"
               f"- Service-line date-order violation rate (To < From): {violation_rate:.4f}%\n"
               f"- Re-counted by service date vs. selection date: corr={corr_sel_svc:.4f}, "
               f"mean|daily diff|={mean_abs_daily_diff:.1f}, "
               f"{pct_svc_outside_window:.2f}% of the selection-date cohort has a service date "
               f"outside the window\n")
    md.append("### Day-of-week profile\n```\n" + dow_tbl.to_string(index=False) + "\n```\n")
    if corr_sel_svc < 0.9 or (dow_tbl["n_by_selection_date"].idxmax() != dow_tbl["n_by_service_date"].idxmax()):
        md.append("A visible difference between the two day-of-week profiles is direct evidence that "
                   "`Bill Selection Date` is a noisy proxy for the actual date of care.\n")

    md.append("## Limitations\n")
    md.append("- This comparison covers 6 months of professional (SV1) data only.\n"
               "- Institutional (SV2) has no detail file in the raw-data folder and was not tested; "
               "do not assume this result generalizes to SV2.\n"
               "- NPI->location (P3) was not attempted — it requires an NPPES crosswalk, which plan "
               "§1.8 does not authorize adopting without user approval.\n"
               "- No external ZIP->ZCTA, ZIP->county, or NPI->address crosswalk was downloaded or "
               "invented.\n")

    md.append("## Recommendation\n")
    md.append("Keep the **header** as the geography source for the panel, and treat the **detail** "
               "file as the source for (a) real service dates (T5d/T5e), (b) place-of-service (T4), "
               "and (c) procedure/HCPCS-based visit typing — none of which the header can provide. "
               "This recommendation stands unless a test above contradicts it.\n")

    report_md.parent.mkdir(parents=True, exist_ok=True)
    with open(report_md, "w", encoding="utf-8") as fh:
        fh.write("\n".join(md))
    log(f"Wrote {report_md}")

    log("\n" + "=" * 70)
    log("  Step 20 complete.")
    log("=" * 70)
    _LOG_FH.close()


if __name__ == "__main__":
    main()
