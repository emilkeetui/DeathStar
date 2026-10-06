"""
10_download_clip_prism800.py
===========================================================
Step 10: Download PRISM 800m daily CONUS grids and immediately
clip to Texas, deleting the CONUS download. This is the long
pole of the ZCTA pipeline (~26 h serial, ~13-15 h at concurrency
2) and the highest-risk step (PRISM rate limits, plan §1.4).

Interruptible and resumable by design: every grid-day is checked
against a valid-raster-on-disk test before requesting it again
(plan §3.2). NOT run automatically by this session — per plan
§9.4 / project CLAUDE.md, the cost estimate (plan §3.4) must be
reported and approved before this script is launched.

All five PRISM variables (ppt, tmax, tmin, tmean, tdmean) are
downloaded here in one pass — ppt is not a separate pipeline.

Per-grid-day procedure (plan §3.2):
    skip if valid clipped raster already exists
    download {base_url}/{var}/{YYYYMMDD} -> scratch zip
    verify HTTP 200, size > min_zip_mb[var], valid zip
    extract single .tif to scratch
    windowed read (tx_bbox) -> never load full CONUS array
    write clipped GeoTIFF (deflate, predictor=3, tiled, float32, nodata=-9999)
    delete scratch immediately
    sleep(request_sleep_sec)

Rate-limit handling (plan §3.3): never re-request a date+var in
the same run; sleep >= 2s between requests; exponential backoff
on 429/403/non-200 (30/60/120/300s, max 4 retries) then log to
failures CSV and continue; concurrency capped at 2.

The undersized-response floor is PER VARIABLE (prism800.min_zip_mb):
30 MB for the temperature variables, 4 MB for ppt. Temperature zips
are a near-constant ~40 MB, but a dry CONUS ppt day is ~8 MB and can
fall under 1 MB. Applying the 30 MB floor to ppt would silently
reject every dry day as "undersized", burn ~8.5 min/day in backoff
retries, and produce a wet-day-biased series that still looks
"mostly complete". Do not raise the ppt entry back toward 30 MB.

Inputs:  config.yaml (prism800 block)
Outputs: prism_raw_800m_tx/{var}/{year}/prism_{var}_tx_30s_{YYYYMMDD}.tif
         logs/download_failures_800m.csv
Author: EK  Date: 2026-08-12  (ppt folded in 2026-08-28)
===========================================================
"""

import io
import sys
import time
import shutil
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
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_config  # noqa: E402  fills {raw_dir} etc. from config/paths.yaml

cfg = load_config()

BASE_URL   = cfg["prism800"]["base_url"]
CLIP_DIR   = Path(cfg["prism800"]["clip_dir"])
VARIABLES  = cfg["prism800"]["variables"]
START_DATE = datetime.strptime(cfg["prism800"]["start_date"], "%Y-%m-%d")
END_DATE   = datetime.strptime(cfg["prism800"]["end_date"], "%Y-%m-%d")
TX_BBOX    = cfg["prism800"]["tx_bbox"]  # [xmin, ymin, xmax, ymax]
SLEEP_SEC  = cfg["prism800"]["request_sleep_sec"]

EXPECTED_WIDTH_MIN, EXPECTED_HEIGHT_MIN = 1000, 1200  # sanity floor for TX clip
MIN_ZIP_MB    = cfg["prism800"]["min_zip_mb"]   # per-variable; see module docstring
MAX_RETRIES = 4
BACKOFF_SEC = [30, 60, 120, 300]
MAX_CONCURRENCY = 2

LOG_DIR = Path("logs")
LOG_DIR.mkdir(parents=True, exist_ok=True)
FAILURES_CSV = LOG_DIR / "download_failures_800m.csv"


def min_zip_bytes(var: str) -> int:
    """Per-variable undersized-response floor. ppt's is far lower than the
    temperature variables' — see the module docstring."""
    return int(MIN_ZIP_MB.get(var, MIN_ZIP_MB["default"]) * 1024 * 1024)


def all_dates(start: datetime, end: datetime):
    d = start
    while d <= end:
        yield d
        d += timedelta(days=1)


def output_path(var: str, dt: datetime) -> Path:
    return CLIP_DIR / var / str(dt.year) / f"prism_{var}_tx_30s_{dt:%Y%m%d}.tif"


def is_valid_existing(path: Path) -> bool:
    """Resume check: file exists AND opens AND has plausible TX-clip shape (plan §3.2)."""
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
            if len(content) < min_zip_bytes(var):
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

                # Windowed read — never load the full CONUS array (plan §3.2)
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
                         help=f"Parallel requests, capped at {MAX_CONCURRENCY} (plan §3.3)")
    parser.add_argument("--retry-failures-only", action="store_true",
                         help="Only (re)download dates listed in logs/download_failures_800m.csv")
    parser.add_argument("--smoke-test", action="store_true",
                         help="Run only the first 30 days of each variable and report "
                              "clip-size stats — proves the per-variable min_zip_mb floor "
                              "lets a dry ppt day through. Run this before a full pass.")
    parser.add_argument("--limit-days", type=int, default=None,
                         help="Restrict to the first N days of the configured range")
    args = parser.parse_args()
    concurrency = min(args.concurrency, MAX_CONCURRENCY)
    limit_days = 30 if args.smoke_test else args.limit_days

    print("=" * 55)
    print("  Step 10: Download + Clip PRISM 800m -> Texas")
    print("=" * 55)
    print(f"  Variables   : {', '.join(VARIABLES)}")
    print(f"  Date range  : {START_DATE.date()} -> {END_DATE.date()}")
    print(f"  Clip dir    : {CLIP_DIR}")
    print(f"  Concurrency : {concurrency}")
    print(f"  min_zip_mb  : " + ", ".join(f"{k}={v}" for k, v in MIN_ZIP_MB.items()))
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
    clip_sizes = {}          # var -> [bytes, ...], for the smoke-test report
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
                    clip_sizes.setdefault(var, []).append(size_bytes)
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
    print("=" * 55)

    if args.smoke_test:
        print("\n  Smoke-test checks:")
        n_failures_logged = 0
        if FAILURES_CSV.exists():
            import pandas as pd
            n_failures_logged = len(pd.read_csv(FAILURES_CSV))
        print(f"    [{'PASS' if n_fail == 0 and n_failures_logged == 0 else 'FAIL'}] "
              f"all days succeeded (failed={n_fail}, failures CSV rows={n_failures_logged})")
        for var, sizes in sorted(clip_sizes.items()):
            print(f"    {var:7s}: clip sizes min={min(sizes)/1e6:.2f} MB, "
                  f"max={max(sizes)/1e6:.2f} MB, n={len(sizes)}")
        if "ppt" in clip_sizes:
            min_mb = min(clip_sizes["ppt"]) / 1e6
            print(f"    [{'PASS' if min_mb < 1.0 else 'FAIL'}] at least one ppt clip < 1 MB "
                  f"(proof a dry day survived the min_zip_mb floor)")
        else:
            print("    [SKIP] no ppt clips newly downloaded this run (all already valid on "
                  "disk) — delete a few ppt files inside the smoke window and re-run to "
                  "exercise the floor")


if __name__ == "__main__":
    main()
