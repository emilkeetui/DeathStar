# PLAN — Texas ZCTA × Day Precipitation Panel (PRISM 800m, 2010–2026)

**Status: SUPERSEDED (2026-08-28).** This plan's bolt-on design — a separate
download/extract/build/merge chain (scripts 21-25) writing
`tx_zcta_daily_panel_ppt.parquet` — has been folded into the main ZCTA
pipeline. `ppt` is now one of `prism800.variables`, so steps 10/12/13/14
handle it in the same sweep as temperature and step 16 writes a single
deliverable, `tx_zcta_daily_panel.parquet`. Scripts 21-25 and
`run_zcta_ppt_pipeline.sh` are deleted. Keep this document for the
verified-against-PRISM facts in §1 — especially §1.3, the per-variable
zip-size floor, which survives as `prism800.min_zip_mb` — but read
`PLAN_zcta_panel.md` and the scripts themselves for the current design.

**Original status:** Ready to implement. Written for execution by a Sonnet model.
**Author:** EK  **Date:** 2026-08-24
**Scope:** Download PRISM **800m daily `ppt`** for Texas, build a standalone
`zcta5 × date × ppt` panel, and merge that one column onto the existing
ZCTA weather + health-visit panel.

> **Read this whole document before writing code.** §1 records facts verified
> live against the PRISM server and against the files on disk on 2026-08-24.
> §1.3 in particular describes a failure mode that will silently wreck this
> pipeline if you reuse the existing download script unchanged.

---

## 0. TL;DR of the design

| Decision | Choice | Why |
|---|---|---|
| Rebuild the ZCTA weather panel? | **No** | It is built, validated, and cost ~26 h. Do not touch it. |
| New config key | `prism800_ppt` (**not** `prism800.variables`) | §2.1 — adding `ppt` to `prism800.variables` silently re-triggers steps 12–14 |
| New scripts | `21`–`24`, standalone | Steps 10–17 have already run; editing them invalidates a validated 11.6M-row panel |
| Clipped rasters | Same `clip_dir`, new `ppt/` subfolder | Keeps raster storage in one place |
| Undersize guard | **Lower to 4 MB and make it configurable** | §1.3 — a dry CONUS day is an 8 MB zip; the current 30 MB floor rejects it |
| Zonal statistic | `exact_extract(..., ["mean"])`, area-weighted | `ppt` is a per-unit-area depth (mm) → mean, never sum |
| Merge target | `clean_data/tx_zcta_daily_panel.parquet` | The weather + health-visit panel |
| Merge output | **New file**, `tx_zcta_daily_panel_ppt.parquet` | `.claude/CLAUDE.md`: never overwrite `clean_data/` without asking |

Final ppt panel = **11,574,020 rows**, exactly matching the existing panel's
`(zcta5, date)` key set (§1.4). Total cost ≈ **5–9 h**, ~6–10 GB disk (§7).

---

## 1. Verified facts — do not re-litigate these

Each was checked live on 2026-08-24. Re-verify only if a step fails.

### 1.1 `ppt` exists at 800m and is the same product generation

```
GET https://services.nacse.org/prism/data/get/releaseDate/us/800m/ppt/20150819?json=true
-> ["2015-08-19", "2024-12-17", "ppt", "8", ".../us/800m/ppt/20150819"]
```
Identical release date and stability code (`"8"`) to `tmax` for the same day.
The data endpoint `https://services.nacse.org/prism/data/get/us/800m/ppt/<YYYYMMDD>`
returns HTTP 200 with a zip containing `prism_ppt_us_30s_<YYYYMMDD>.tif`.

The CONUS grid is **byte-for-byte the same geometry as the temperature grids**:
`7025 × 3105`, `EPSG:4269`, `float32`, nodata `-9999`, 0.008333° — so the
existing `tx_bbox` windowed read produces the identical `(1302, 1602)` TX clip.
No CRS or alignment work is needed.

### 1.2 Measured download and clip sizes (three sampled days)

| Date | CONUS zip | TX clip | % zero px | max mm |
|---|---|---|---|---|
| 2015-08-19 (wet) | 31.24 MB | 1.81 MB | 61.8% | 87.23 |
| 2011-01-15 (mixed) | 21.60 MB | 1.42 MB | 68.0% | 38.04 |
| 2024-01-01 (dry) | **8.00 MB** | 0.18 MB | 97.1% | 75.15 |

Compare `tmax`: 5,920 clips = 16.6 GB total, mean 2.81 MB, with almost no
day-to-day variance. **Precipitation compresses far better and far more
variably**, because most of CONUS is dry on most days.

### 1.3 ⚠ The 30 MB undersize guard will reject most `ppt` days

`10_download_clip_prism800.py:67` hardcodes:
```python
MIN_ZIP_BYTES = 30 * 1024 * 1024  # 30 MB, per plan §3.2
```
That floor was calibrated on temperature grids, which are ~40 MB every day.
Per §1.2, a dry `ppt` day is **8 MB**. If you reuse this script unchanged for
`ppt`, every dry day will be treated as an `undersized response`, retried four
times with 30/60/120/300 s backoff (**8.5 minutes wasted per day**), then
logged as failed. You would burn many hours and end up with a `ppt` dataset
containing only the wettest days — a bias that would be very easy to miss,
because the panel would still look "mostly complete."

**Required:** the new download script (§3) sets the floor from config, default
**4 MB**, which is comfortably below the 8 MB dry-day observation while still
catching a genuine truncation or an HTML error page.

### 1.4 The target panel's exact shape

`clean_data/tx_zcta_daily_panel.parquet` — 613.2 MB, **11,574,020 rows**,
29 columns, unique on `(zcta5, date)`:
```
zcta5, date, year, month, day, doy, week, quarter,
tmax, tmin, tmean, tdmean, rh_mean, vpd_mean,
zcta_vintage, county_fips, county_name, cz_id, cz_name,
area_km2, centroid_lon, centroid_lat, prism_stability,
visits_inst_home, visits_inst_fac, visits_prof_home, visits_prof_fac,
inst_covered, prof_covered
```
`zcta5` is dtype **object (string)**; `date` is `datetime64[ns]`; the weather
columns are `float64`.

Its era decomposition, confirmed against `zcta_meta.csv`:

| Era | ZCTAs | Days | Rows |
|---|---|---|---|
| `zcta510` | 1,934 | 3,652 (2010-01-01…2019-12-31) | 7,062,968 |
| `zcta520` | 1,989 | 2,268 (2020-01-01…2026-03-17) | 4,511,052 |
| **Total** | | 5,920 | **11,574,020** |

`tmax` is **100.0000%** non-NA across the whole panel — the 800m download
completed with no gaps. Hold `ppt` to the same standard (§6.5).

### 1.5 The existing weather panel has no `ppt`, by design

`prism800.variables` is `[tmax, tmin, tmean, tdmean]`. `PLAN_cz_health_visits.md`
§1.1 already records this asymmetry against the CZ panel, which *does* carry
`ppt` (from the 4km pipeline). This plan closes that gap at ZCTA level.

### 1.6 Disk and environment

`Z:` has **216 GB free of 2,749 GB**. Existing clips: 4 vars × 5,920 = 23,680
tifs. Extracted CSVs: 195 per variable (120 `zcta510` months + 75 `zcta520`),
~0.42 GB per variable.

Python is the project virtualenv (there is no system Python on PATH):
```
"Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe"
```

---

## 2. What NOT to do

### 2.1 ⚠ Do not add `ppt` to `prism800.variables`

This is the single most tempting shortcut and it is wrong. Three existing
scripts read that key as their variable list:

- `12_extract_zcta_weather.py:47` → would extract `ppt` into the shared
  `extracted_zcta/` directory
- `13_build_zcta_panel.py:39` → would **rebuild and overwrite**
  `tx_zcta_daily_weather.{csv,parquet}` with a `ppt` column
- `14_validate_zcta_panel.py:39` → would apply temperature-shaped checks to it

The user's instruction is explicit: **do not rebuild the panel.** Adding one
line to `prism800.variables` rebuilds it. Use the separate `prism800_ppt`
block in §2.2 instead.

### 2.2 Config additions (`config.yaml`)

Append a new top-level block. **Modify no existing key.**

```yaml
# ============================================================
# ZCTA x day precipitation (PLAN_zcta_ppt.md) — additive.
# Deliberately NOT folded into prism800.variables: steps 12-14
# read that key and would rebuild tx_zcta_daily_weather.* (plan §2.1).
# ============================================================

prism800_ppt:
  base_url:   "https://services.nacse.org/prism/data/get/us/800m"
  clip_dir:   "Z:/ek559/DeathStar/prism_raw_800m_tx"   # same store, ppt/ subfolder
  variables:  [ppt]
  start_date: "2010-01-01"
  end_date:   "2026-03-17"
  tx_bbox:    [-106.75, 25.75, -93.4, 36.6]
  request_sleep_sec: 2
  min_zip_mb: 4          # plan §1.3 — dry CONUS days are ~8 MB, not ~40 MB

output_zcta_ppt:
  extracted_ppt_dir:  "Z:/ek559/DeathStar/intermediate_data/extracted_zcta_ppt"
  ppt_panel_parquet:  "Z:/ek559/DeathStar/clean_data/tx_zcta_daily_ppt.parquet"
  ppt_panel_csv:      "Z:/ek559/DeathStar/clean_data/tx_zcta_daily_ppt.csv"
  merged_parquet:     "Z:/ek559/DeathStar/clean_data/tx_zcta_daily_panel_ppt.parquet"
  merged_csv:         "Z:/ek559/DeathStar/clean_data/tx_zcta_daily_panel_ppt.csv"
  rollup_check_csv:   "Z:/ek559/DeathStar/intermediate_data/extracted_zcta_ppt/ppt_cz_rollup_check.csv"
```

Note `extracted_ppt_dir` is a **separate directory** from `extracted_zcta/`.
Keeping ppt's month CSVs out of the shared folder means a future re-run of
`13_build_zcta_panel.py` cannot accidentally pick them up.

### 2.3 Do not edit scripts 10–19

They have all been run and their outputs validated. Duplicating ~150 lines
into new scripts is much cheaper than re-establishing the provenance of an
11.6M-row panel. Rejected alternative: adding `--vars` / `--min-zip-mb` flags
to `10_download_clip_prism800.py`. It would be backwards-compatible in
principle, but it edits the script that produced the current raster store, and
the §1.3 constant is exactly the kind of thing a later reader would
mis-attribute to the temperature run.

---

## 3. Step 21 — Download + clip `ppt` (`21_download_clip_prism800_ppt.py`)

Model on `10_download_clip_prism800.py`. Copy its structure — resume check,
backoff ladder, failures CSV, windowed read, immediate scratch deletion — and
change exactly these things:

1. Read config from `prism800_ppt`, not `prism800`.
2. `MIN_ZIP_BYTES = cfg["prism800_ppt"]["min_zip_mb"] * 1024 * 1024` (§1.3).
   Add a comment citing the 8 MB dry-day measurement so nobody "fixes" it back.
3. Failures log → `logs/download_failures_800m_ppt.csv` (separate file, so
   `--retry-failures-only` cannot collide with the temperature run's log).
4. Keep `is_valid_existing()` unchanged — the `width >= 1000, height >= 1200`
   floor is correct for the `(1302, 1602)` ppt clip.

Output path (identical convention to the temperature clips):
```
{clip_dir}/ppt/{year}/prism_ppt_tx_30s_{YYYYMMDD}.tif
```

**Rate limits are real** (`PLAN_zcta_panel.md` §1.4, and the project has been
IP-limited once before). Sleep ≥ 2 s between requests, concurrency capped at
2, never re-request a date within a run, log failures and continue rather
than aborting.

### 3.1 Smoke test before the full run — mandatory

Run a 30-day slice first (add `--limit-days N` or a date-range override) and
confirm:
- all 30 days return HTTP 200 and produce a readable `(1302, 1602)` clip
- **at least one clip is < 1 MB** — proof that a dry day survived the §1.3
  guard rather than being rejected
- `logs/download_failures_800m_ppt.csv` does not exist or is empty

If any dry day lands in the failures log, the `min_zip_mb` change did not take
effect. Stop and fix before committing to the multi-hour run.

---

## 4. Step 22 — Zonal extraction (`22_extract_zcta_ppt.py`)

Model on `12_extract_zcta_weather.py`, near-verbatim. The month-stacking
approach (`PLAN_zcta_panel.md` §1.6 — 16× faster, because `exact_extract`'s
cost is dominated by rasterizing the ~1,989 polygons once per call) applies
unchanged.

Changes from step 12:
1. Config from `prism800_ppt` / `output_zcta_ppt`.
2. Output → `{extracted_ppt_dir}/ppt_{era}_{YYYYMM}.csv`.
3. Nothing else. `FNAME_RE` (`prism_(\w+)_tx_30s_(\d{8})\.tif$`) already
   matches ppt filenames, and `find_month_files()` already keys off
   `{clip_dir}/{var}/{year}`.

Reuse the era polygons already on disk — `{zcta.shp_dir}/tx_zcta510.gpkg` and
`tx_zcta520.gpkg`. **Do not re-run `11_get_zctas.py`;** regenerating the
polygons risks a different ZCTA set and would break the key-identity assertion
in §6.2.

### 4.1 The statistic is `mean`, not `sum`

`exact_extract(..., ["mean"])` gives the pixel-coverage-weighted mean, which
is the correct ZCTA-level daily precipitation *depth* in mm. `PLAN_county_cz_panels.md`
§372 makes the same argument for the CZ panel: ppt is a per-unit-area depth,
so it area-averages like temperature. Summing would produce a quantity that
scales with ZCTA size and is not mm of rain.

### 4.2 Dates from filenames

Same rule as step 12 §5.2: build `bands = [(date, path), …]`, map result
column *i* back to `bands[i][0]`, and assert
`len(band_cols) == len(bands)`. Never infer dates from band order alone.

---

## 5. Step 23 — Build the standalone ppt panel (`23_build_zcta_ppt_panel.py`)

Produces `clean_data/tx_zcta_daily_ppt.parquet` — a narrow, three-column
panel that stands on its own and is the merge input for step 24.

### 5.1 Structure

Reuse `13_build_zcta_panel.py`'s per-era skeleton logic (its §6.1 rule):
build `era_zctas × era_dates` **per era**, then concatenate. Do **not** cross
the full ZCTA union with the full date range — that fabricates rows for ZCTAs
that did not exist under a given delineation, and it would break the 1:1 merge
in §6.

```
for era in eras:
    load ppt_{era}_*.csv from extracted_ppt_dir
    era_zctas = zcta_meta[zcta_meta.zcta_vintage == era].zcta5
    skeleton  = era_zctas × date_range(era.start, era.end)
    left-join the extracted values onto the skeleton
concat eras
```

### 5.2 Columns

```
zcta5 (str) | date (datetime64[ns]) | ppt (float64)
```
Plus `zcta_vintage` for auditability. Nothing else — the merge target already
carries every metadata and temporal column, and duplicating them would create
`_x`/`_y` collisions in step 24.

### 5.3 Plausibility

Reuse the county panel's range (`04b_build_county_panel.py:215`):
```python
"ppt": (-0.1, 800)   # mm/day; ~30 in/day covers extreme TX events
```
Out-of-range → `NaN` with a printed count, matching the existing convention.

### 5.4 ⚠ Zero is data, not missing

61.8–97.1% of Texas pixels are exactly `0.0` on a given day (§1.2). A dry day
is a real observation of zero rainfall.

- **Never** `fillna(0)` on `ppt`.
- **Never** treat `ppt == 0` as absent when computing coverage statistics.
- The skeleton left-join produces `NaN` only where a raster-day genuinely
  failed to download. Per §1.4 that should be **zero rows**; if it is not,
  cross-check `logs/download_failures_800m_ppt.csv` and report before merging.

### 5.5 Expected size

11,574,020 rows × 3–4 narrow columns ≈ **60–90 MB parquet**. Write the CSV
only behind a `--csv` flag (it would be ~400 MB; `.claude/CLAUDE.md` asks for
large outputs to be flagged).

---

## 6. Step 24 — Merge onto the health-visit panel (`24_merge_ppt_into_panel.py`)

The deliverable. Reads `tx_zcta_daily_panel.parquet` and
`tx_zcta_daily_ppt.parquet`, emits `tx_zcta_daily_panel_ppt.parquet`.

### 6.1 Output policy — do not overwrite

Default: write the **new** path `merged_parquet` from §2.2. Never overwrite
`tx_zcta_daily_panel.parquet` implicitly — `.claude/CLAUDE.md` requires
explicit confirmation before replacing anything in `clean_data/`.

Provide `--in-place` for the user to opt into overwriting later, and have it
refuse unless `--force` is also passed. Follow `16_build_zcta_health_panel.py`'s
existing pattern: `stop()` if the output exists and `--force` was not given.

### 6.2 Key-identity assertion — the core correctness check

Before merging, assert the two key sets are **identical**, not merely
overlapping:
```python
assert len(ppt) == len(panel) == 11_574_020
assert not ppt.duplicated(subset=["zcta5", "date"]).any()
left  = set(zip(panel["zcta5"], panel["date"]))
right = set(zip(ppt["zcta5"],   ppt["date"]))
assert left == right, f"{len(left - right)} panel-only, {len(right - left)} ppt-only keys"
```
If this fails, the era skeletons diverged (§5.1) — stop and report rather than
merging with `how="left"` and quietly accepting NaNs. Note that `zcta5` must be
`str` on both sides; a dtype mismatch here is exactly the bug fixed in commit
`e5a1f5c` for the ZCTA panel.

### 6.3 Merge and row-count tripwire

```python
before = len(panel)
panel = panel.merge(ppt[["zcta5", "date", "ppt"]], on=["zcta5", "date"], how="left")
assert len(panel) == before, "join blow-up"
assert panel["ppt"].notna().mean() >= 0.9999
```
Mirror the `stop()`-on-failure style of `16_build_zcta_health_panel.py` §6.4.

### 6.4 Column placement

Insert `ppt` immediately **before** `tmax`, so the ZCTA panel's weather block
matches the CZ panel's existing order (`…quarter, ppt, tmax, tmin, tmean,
tdmean, rh_mean, vpd_mean, …`). Preserve every other column's position:
```python
cols = list(orig_cols)
cols.insert(cols.index("tmax"), "ppt")
panel = panel[cols]
```

### 6.5 Expected output

11,574,020 rows × 30 columns, ~640 MB parquet. CSV behind `--csv` only
(~3.3 GB — flag it, per `.claude/CLAUDE.md`).

### 6.6 Memory note

`16_build_zcta_health_panel.py` already loads this panel into pandas
successfully, so the approach is proven — but 11.6M rows × 30 columns with
five object-dtype columns is roughly 10 GB resident. If memory is tight, read
with `pyarrow` and cast `zcta5`, `county_name`, `cz_name`, `zcta_vintage`,
`prism_stability` to `category` before merging, then cast `zcta5` back to
`str` on write so the column's dtype contract is unchanged.

---

## 7. Cost estimate — report and get approval before running step 21

Per `.claude/CLAUDE.md`, surface this to the user before launching anything.

| Step | Work | Wall time | Disk |
|---|---|---|---|
| 21 download+clip | 5,920 requests | **~7.5 h serial, ~4 h at concurrency 2** | +6–10 GB |
| 22 extraction | 195 era-months | ~20–40 min at 4 workers | +0.3 GB |
| 23 build ppt panel | 11.6M rows | ~5–10 min | +0.1 GB |
| 24 merge | 11.6M × 30 | ~5–15 min | +0.65 GB |
| **Total** | | **~5–9 h** | **~7–11 GB** |

Disk: 216 GB free → ~205–209 GB after. Transient CONUS download is ~110 GB
cumulative but never stored (deleted per-day immediately).

Derivation of the download estimate: the temperature run was 23,680 requests
(4 vars) in ~26 h serial. One variable is 5,920 requests at ~2.5 s download +
2 s sleep ≈ 7.4 h. Precipitation zips are *smaller* than temperature zips
(§1.2), so this is a conservative upper bound.

Step 21 must be run **detached/backgrounded** and is resumable — safe to
interrupt and restart.

---

## 8. Validation (fold into step 24, or a separate `25_validate_zcta_ppt.py`)

Exit non-zero on any failure, matching `14_validate_zcta_panel.py`'s
`check(name, condition, detail)` idiom.

1. **Shape** — 11,574,020 rows; no duplicate `(zcta5, date)`; per-era ZCTA
   counts are 1,934 / 1,989 and per-era day counts 3,652 / 2,268 (§1.4).
2. **Vintage tripwire** — no `zcta510` row after 2019-12-31, no `zcta520` row
   before 2020-01-01.
3. **Physical** — `ppt >= 0` everywhere; `ppt <= 800`; a nonzero share of
   exact zeros (if `(ppt == 0).mean()` is ~0, the extraction is wrong).
4. **Coverage** — `ppt` non-NA ≥ 99.99% overall and by year, matching `tmax`'s
   measured 100.0000% (§1.4). Any year below that means download gaps.
5. **★ Cross-panel rollup against the CZ panel** — the highest-value check
   available here, and unique to `ppt`: the CZ panel already carries `ppt`
   from the independent 4km pipeline. Roll ZCTA `ppt` up to CZ-day using
   `zcta_meta.cz_id` and `area_km2` weights, and compare against
   `tx_cz_daily_weather.ppt`.

   These are different geographies (ZCTA vs county-derived CZ) at different
   resolutions (800m vs 4km), so **flag, do not assert equality**. Report
   correlation, mean absolute difference, and the share of CZ-days with
   `|Δ| > 2 mm`. Expect high correlation (> 0.95); investigate if not. Write
   the per-CZ summary to `rollup_check_csv`.
6. **Spot check** — print ZCTA `77002` (Houston) for **2017-08-25…2017-08-30**
   (Hurricane Harvey) and eyeball it: Harvey dropped 500+ mm on Houston over
   those days, so this is an unmissable signal that the units, dates, and
   geography all line up. A flat or near-zero series here means something is
   fundamentally wrong.

---

## 9. Execution order

```bash
cd Z:/ek559/DeathStar/DeathStar/prism
PY="Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe"

"$PY" 21_download_clip_prism800_ppt.py --smoke-test      # ~3 min, MANDATORY (§3.1)
"$PY" 21_download_clip_prism800_ppt.py --concurrency 2   # ~4 h, detached, resumable
"$PY" 22_extract_zcta_ppt.py --workers 4                 # ~30 min
"$PY" 23_build_zcta_ppt_panel.py                         # ~10 min
"$PY" 24_merge_ppt_into_panel.py                         # ~15 min
"$PY" 25_validate_zcta_ppt.py                            # ~10 min
```

Add `run_zcta_ppt_pipeline.sh` following `run_zcta_pipeline.sh`'s structure:
numbered steps, timestamped log in `logs/`, resume-from-step argument.

---

## 10. Rules for the implementing model

1. **Do not touch `raw_data/`.** New outputs go to `prism_raw_800m_tx/ppt/`,
   `intermediate_data/`, or `clean_data/`.
2. **Do not modify scripts `01`–`19` or any existing `config.yaml` key.**
   This is an additive pipeline; only *append* the §2.2 blocks.
3. **Do not add `ppt` to `prism800.variables`** (§2.1). This is the one
   mistake that would rebuild the panel the user asked you not to rebuild.
4. **Do not re-run `11_get_zctas.py`** — reuse the existing era `.gpkg` files
   (§4).
5. **Do not overwrite `tx_zcta_daily_panel.parquet`** or
   `tx_zcta_daily_weather.parquet`. Write new files (§6.1).
6. **Report the §7 cost estimate and get approval before launching step 21.**
   It exceeds both the 10-minute and 500 MB gates in `.claude/CLAUDE.md`.
7. **Run the §3.1 smoke test first.** The §1.3 undersize guard is the highest
   -probability failure in this plan and the smoke test catches it in 3 minutes
   instead of 4 hours.
8. **Resume support is mandatory** in steps 21 and 22 — check for valid
   existing output and skip. Validate that the raster opens with the expected
   shape, not merely that the file exists (`PLAN_zcta_panel.md` §3.2 documents
   a real incident where stub files poisoned every re-run).
9. **Every script gets the standard header block** (Script / Purpose / Inputs /
   Outputs / Author / Date) and uses `snake_case`.
10. **`git status` is dirty right now** (modified `config.yaml`, untracked
    `20_compare_header_detail.py`, `PLAN_header_vs_detail.md`, and report
    files, on branch `cz-health-panel`). Flag this and ask whether to commit
    before starting; suggest a branch such as `zcta-ppt-panel`.
11. If a verified fact in §1 turns out to be wrong at runtime, **stop and
    report it** rather than working around it silently.

---

## 11. Open question for the user

The CZ panel gets its `ppt` from the **4km** pipeline; this plan gives the
ZCTA panel `ppt` from the **800m** grids. Both are correct for their own
geography, but a reader comparing the two panels will see small differences
attributable to resolution rather than to geography. §8 check 5 quantifies
that gap. If it matters for the analysis, the follow-up would be to rebuild
the CZ `ppt` column by aggregating the 800m ZCTA values — a separate,
user-approved task, explicitly **out of scope** here.
