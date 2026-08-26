"""
21_download_clip_prism800_ppt.py
===========================================================
Step 21: Download PRISM 800m daily `ppt` CONUS grids and
immediately clip to Texas, deleting the CONUS download. Standalone
sibling of 10_download_clip_prism800.py (PLAN_zcta_ppt.md §2.3 —
scripts 10-19 are not edited, since they produced a validated
11.6M-row panel).

Reads the separate `prism800_ppt` config block, not `prism800`
(plan §2.1 — folding ppt into prism800.variables would make steps
12-14 rebuild/overwrite tx_zcta_daily_weather.*).

The one substantive change from step 10: MIN_ZIP_BYTES comes from
config (`prism800_ppt.min_zip_mb`, default 4 MB), not a hardcoded
30 MB. Precipitation zips vary enormously by day — a dry CONUS day
is ~8 MB, vs. temperature's near-constant ~40 MB (plan §1.2/§1.3).
Reusing the 30 MB temperature floor here would silently reject
every dry day as "undersized," burning ~8.5 min/day in retries and
producing a wet-day-biased dataset that still looks "mostly
complete." Do not raise this constant back toward 30 MB.

Per-grid-day procedure: skip if valid clipped raster already
exists; download {base_url}/ppt/{YYYYMMDD} -> scratch zip; verify
HTTP 200, size > min_zip_mb, valid zip; extract single .tif to
scratch; windowed read (tx_bbox) -> never load full CONUS array;
write clipped GeoTIFF (deflate, predictor=3, tiled, float32,
nodata=-9999); delete scratch immediately; sleep(request_sleep_sec).

Rate-limit handling: never re-request a date in the same run; sleep
>= 2s between requests; exponential backoff on non-200 responses
(30/60/120/300s, max 4 retries) then log to failures CSV and
continue; concurrency capped at 2.

Inputs:  config.yaml (prism800_ppt block)
Outputs: prism_raw_800m_tx/ppt/{year}/prism_ppt_tx_30s_{YYYYMMDD}.tif
         logs/download_failures_800m_ppt.csv
Author: EK  Date: 2026-08-25
===========================================================
"""

import io
import time
import zipfile
import tempfile
import argparse
import csv
from datetime import datetime, timedelta
from pathlib import Path
from concurrent.futures import ThreadPoolExecutor, as_completed

import requests
import rasterio
from rasterio.windows import from_bounds
import yaml

# ── 0. Config ─────────────────────────────────────────────
with open("config.yaml") as f:
    cfg = yaml.safe_load(f)

PPT_CFG    = cfg["prism800_ppt"]
BASE_URL   = PPT_CFG["base_url"]
CLIP_DIR   = Path(PPT_CFG["clip_dir"])
VARIABLES  = PPT_CFG["variables"]  # [ppt]
START_DATE = datetime.strptime(PPT_CFG["start_date"], "%Y-%m-%d")
END_DATE   = datetime.strptime(PPT_CFG["end_date"], "%Y-%m-%d")
TX_BBOX    = PPT_CFG["tx_bbox"]  # [xmin, ymin, xmax, ymax]
SLEEP_SEC  = PPT_CFG["request_sleep_sec"]

EXPECTED_WIDTH_MIN, EXPECTED_HEIGHT_MIN = 1000, 1200  # sanity floor for TX clip
MIN_ZIP_BYTES = PPT_CFG["min_zip_mb"] * 1024 * 1024  # plan §1.3 — dry CONUS ppt days are ~8MB
MAX_RETRIES = 4
BACKOFF_SEC = [30, 60, 120, 300]
MAX_CONCURRENCY = 2

LOG_DIR = Path("logs")
LOG_DIR.mkdir(parents=True, exist_ok=True)
FAILURES_CSV = LOG_DIR / "download_failures_800m_ppt.csv"


def all_dates(start: datetime, end: datetime):
    d = start
    while d <= end:
        yield d
        d += timedelta(days=1)


def output_path(var: str, dt: datetime) -> Path:
    return CLIP_DIR / var / str(dt.year) / f"prism_{var}_tx_30s_{dt:%Y%m%d}.tif"


def is_valid_existing(path: Path) -> bool:
    """Resume check: file exists AND opens AND has plausible TX-clip shape."""
    if not path.exists() or path.stat().st_size == 0:
        return False
    try:
        with rasterio.open(path) as src:
            return src.width >= EXPECTED_WIDTH_MIN and src.height >= EXPECTED_HEIGHT_MIN
    except Exception:
        return False


def log_failure(var: str, dt: datetime, http_code, message: str):
    is_new = not FAILURES_CSV.exists()
    with open(FAILURES_CSV, "a", newline="") as f:
        writer = csv.writer(f)
        if is_new:
            writer.writerow(["var", "date", "http_code", "message"])
        writer.writerow([var, dt.strftime("%Y-%m-%d"), http_code, message])


def download_and_clip_one(var: str, dt: datetime) -> tuple:
    """Returns (status, clip_size_bytes) where status is 'skipped' | 'ok' | 'failed'."""
    out_path = output_path(var, dt)

    if is_valid_existing(out_path):
        return "skipped", None

    out_path.parent.mkdir(parents=True, exist_ok=True)
    date_str = dt.strftime("%Y%m%d")
    url = f"{BASE_URL}/{var}/{date_str}"

    last_error = None
    for attempt in range(MAX_RETRIES + 1):
        try:
            resp = requests.get(url, timeout=120)
            if resp.status_code != 200:
                last_error = f"HTTP {resp.status_code}"
                if attempt < MAX_RETRIES:
                    time.sleep(BACKOFF_SEC[attempt])
                    continue
                log_failure(var, dt, resp.status_code, last_error)
                return "failed", None

            content = resp.content
            if len(content) < MIN_ZIP_BYTES:
                last_error = f"undersized response ({len(content)} bytes)"
                if attempt < MAX_RETRIES:
                    time.sleep(BACKOFF_SEC[attempt])
                    continue
                log_failure(var, dt, resp.status_code, last_error)
                return "failed", None

            with tempfile.TemporaryDirectory() as scratch:
                scratch = Path(scratch)
                try:
                    with zipfile.ZipFile(io.BytesIO(content)) as zf:
                        tif_names = [n for n in zf.namelist() if n.lower().endswith(".tif")]
                        if not tif_names:
                            raise ValueError("no .tif in zip")
                        zf.extract(tif_names[0], scratch)
                        tif_path = scratch / tif_names[0]
                except zipfile.BadZipFile as e:
                    last_error = f"bad zip: {e}"
                    if attempt < MAX_RETRIES:
                        time.sleep(BACKOFF_SEC[attempt])
                        continue
                    log_failure(var, dt, resp.status_code, last_error)
                    return "failed", None

                # Windowed read — never load the full CONUS array
                with rasterio.open(tif_path) as src:
                    window = from_bounds(*TX_BBOX, transform=src.transform)
                    data = src.read(1, window=window)
                    win_transform = src.window_transform(window)
                    profile = src.profile.copy()

                profile.update(
                    height=data.shape[0],
                    width=data.shape[1],
                    transform=win_transform,
                    compress="deflate",
                    predictor=3,
                    tiled=True,
                    blockxsize=256,
                    blockysize=256,
                    dtype="float32",
                    nodata=-9999,
                )

                tmp_out = out_path.with_suffix(".tif.tmp")
                with rasterio.open(tmp_out, "w", **profile) as dst:
                    dst.write(data.astype("float32"), 1)
                tmp_out.replace(out_path)

            return "ok", out_path.stat().st_size

        except requests.RequestException as e:
            last_error = str(e)
            if attempt < MAX_RETRIES:
                time.sleep(BACKOFF_SEC[attempt])
                continue
            log_failure(var, dt, "exception", last_error)
            return "failed", None

    log_failure(var, dt, "exception", last_error or "unknown")
    return "failed", None


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--concurrency", type=int, default=1,
                         help=f"Parallel requests, capped at {MAX_CONCURRENCY}")
    parser.add_argument("--retry-failures-only", action="store_true",
                         help="Only (re)download dates listed in logs/download_failures_800m_ppt.csv")
    parser.add_argument("--smoke-test", action="store_true",
                         help="Plan §3.1: run only the first 30 days and report clip-size stats")
    parser.add_argument("--limit-days", type=int, default=None,
                         help="Restrict to the first N days of the configured range")
    args = parser.parse_args()
    concurrency = min(args.concurrency, MAX_CONCURRENCY)

    limit_days = args.limit_days
    if args.smoke_test:
        limit_days = 30

    print("=" * 55)
    print("  Step 21: Download + Clip PRISM 800m ppt -> Texas")
    print("=" * 55)
    print(f"  Variables   : {', '.join(VARIABLES)}")
    print(f"  Date range  : {START_DATE.date()} -> {END_DATE.date()}")
    print(f"  Clip dir    : {CLIP_DIR}")
    print(f"  Concurrency : {concurrency}")
    print(f"  min_zip_mb  : {PPT_CFG['min_zip_mb']} (plan §1.3)")
    if limit_days:
        print(f"  LIMITED RUN : first {limit_days} days only")

    if args.retry_failures_only:
        if not FAILURES_CSV.exists():
            print("  No failures file found; nothing to retry.")
            return
        import pandas as pd
        prior = pd.read_csv(FAILURES_CSV)
        jobs = [(row["var"], datetime.strptime(row["date"], "%Y-%m-%d")) for _, row in prior.iterrows()]
        FAILURES_CSV.unlink()  # rebuilt fresh from this retry pass
    else:
        dates = list(all_dates(START_DATE, END_DATE))
        if limit_days:
            dates = dates[:limit_days]
        jobs = [(var, dt) for var in VARIABLES for dt in dates]

    total = len(jobs)
    print(f"  Total grid-days to check: {total:,}\n")

    n_ok = n_skip = n_fail = 0
    clip_sizes = []
    t0 = time.time()

    with ThreadPoolExecutor(max_workers=concurrency) as pool:
        futures = {}
        for var, dt in jobs:
            futures[pool.submit(download_and_clip_one, var, dt)] = (var, dt)

        for i, fut in enumerate(as_completed(futures), 1):
            var, dt = futures[fut]
            try:
                result, size_bytes = fut.result()
            except Exception as e:
                log_failure(var, dt, "exception", str(e))
                result, size_bytes = "failed", None

            if result == "ok":
                n_ok += 1
                if size_bytes is not None:
                    clip_sizes.append(size_bytes)
                time.sleep(SLEEP_SEC)
            elif result == "skipped":
                n_skip += 1
            else:
                n_fail += 1

            if i % 200 == 0 or i == total:
                elapsed = time.time() - t0
                print(f"  [{i:,}/{total:,}] ok={n_ok:,} skipped={n_skip:,} "
                      f"failed={n_fail:,}  elapsed={elapsed/3600:.1f}h")

    print("\n" + "=" * 55)
    print(f"  Done. ok={n_ok:,} skipped={n_skip:,} failed={n_fail:,}")
    if n_fail:
        print(f"  Failures logged to {FAILURES_CSV} — re-run with --retry-failures-only")

    if args.smoke_test:
        print("\n  Smoke-test checks (plan §3.1):")
        n_failures_logged = 0
        if FAILURES_CSV.exists():
            import pandas as pd
            n_failures_logged = len(pd.read_csv(FAILURES_CSV))
        print(f"    [{'PASS' if n_fail == 0 and n_failures_logged == 0 else 'FAIL'}] "
              f"all days succeeded (failed={n_fail}, failures CSV rows={n_failures_logged})")
        if clip_sizes:
            min_mb = min(clip_sizes) / 1e6
            max_mb = max(clip_sizes) / 1e6
            print(f"    Clip sizes: min={min_mb:.2f} MB, max={max_mb:.2f} MB, n={len(clip_sizes)}")
            print(f"    [{'PASS' if min_mb < 1.0 else 'FAIL'}] at least one clip < 1 MB "
                  f"(proof a dry day survived the min_zip_mb guard)")
        else:
            print("    [SKIP] no newly-downloaded clips this run (all were already valid on disk) "
                  "— delete a few files under the smoke window and re-run to exercise the guard")
    print("=" * 55)


if __name__ == "__main__":
    main()
