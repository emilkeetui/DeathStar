# PLAN — Add Health-Visit Counts to the Texas ZCTA × Day Panel

**Author:** EK (plan drafted 2026-08-20; to be implemented by a Sonnet model)
**Status:** ready to implement

---

## 0. TL;DR of the design

Add **four daily visit-count variables** to the existing ZCTA × day weather
panel, producing a new analysis-ready file. Do **not** modify
`clean_data/tx_zcta_daily_weather.*`.

| New column | Dataset | Geography used |
|---|---|---|
| `visits_inst_home` | Institutional (SV2) | `Employee Mailing Postal Code` |
| `visits_inst_fac`  | Institutional (SV2) | `Facility Postal Code` |
| `visits_prof_home` | Professional (SV1)  | `Employee Mailing Postal Code` |
| `visits_prof_fac`  | Professional (SV1)  | `Facility Postal Code` |

Date of a row = **`Bill Selection Date`** (user-specified; see §1.6 caveat).
Grain of the output = **`zcta5` × `date`**, with exactly the same row set as
the existing weather panel. Three new scripts, all run from
`DeathStar/prism/`:

```
15_aggregate_health_visits.py    raw CSVs      -> zip5 x date x dataset x geo counts
16_build_zcta_health_panel.py    counts+panel  -> clean_data/tx_zcta_daily_panel.parquet
17_validate_zcta_health_panel.py               -> pass/fail gate + report
```

---

## 1. Verified facts — do not re-litigate these

Everything below was checked directly against the files on 2026-08-20. Do not
re-derive it; do re-assert it with the tripwires in §6.

### 1.1 The five source files

All in `Z:/ek559/DeathStar/raw_data/DeathStar health data/` (READ ONLY — see
`DeathStar/.claude/CLAUDE.md`; never write into `raw_data/`).

| File | Dataset | Size | Rows | `Bill Selection Date` range |
|---|---|---|---|---|
| `Institutional_..._(SV2)_..._-_Historical_20260317.csv` | inst | 1.85 GB | 2,558,035 | 2010-01-01 → 2020-12-31 |
| `Institutional_..._(SV2)_..._20260317.csv` | inst | 0.68 GB | 919,429 | 2021-01-01 → 2026-02-20 |
| `Professional_..._(SV1)_..._-_Historical_20260317.csv` | prof | 5.29 GB | 26,866,844 | 2010-01-01 → 2019-12-31 |
| `Professional_..._(SV1)_..._20260317.csv` | prof | 1.59 GB | 7,977,541 | 2021-01-01 → 2024-06-30 |
| `Professional_..._(SV1)_..._20260616.csv` | prof | 3.28 GB | 4,400,373 | 2024-05-31 → 2026-05-31 |

Total 12.7 GB, **42,722,222 rows** (inst 3,477,464; prof 39,244,758). Row
counts and date ranges above are from a full scan of the date field on
2026-08-20 — Step 15a must reproduce them exactly (§6.8).
`pudfdictionary2.xlsx` in the same folder is the TDI PUDF data dictionary —
consult it if a code needs interpreting; it is not an input.

Rows per year, for sanity-checking Step 15 (`Bill Selection Date`):

| Year | inst | prof |
|---|---|---|
| 2010 | 220,404 | 2,839,954 |
| 2011 | 240,009 | 2,823,138 |
| 2012 | 240,698 | 2,818,038 |
| 2013 | 237,090 | 2,744,187 |
| 2014 | 243,328 | 2,731,771 |
| 2015 | 241,033 | 2,676,107 |
| 2016 | 240,017 | 2,607,825 |
| 2017 | 234,982 | 2,502,807 |
| 2018 | 241,487 | 2,549,057 |
| 2019 | 237,039 | 2,573,960 |
| 2020 | 181,948 | **0 — no data** |
| 2021 | 183,148 | 2,163,426 |
| 2022 | 188,328 | 2,226,210 |
| 2023 | 188,951 | 2,380,714 |
| 2024 | 187,405 | 2,582,232 (1,207,191 + 1,375,041, pre-dedup) |
| 2025 | 164,265 | 2,292,509 |
| 2026 | 7,332 | 732,823 |

The 2024 professional figure is the sum across the two overlapping pulls
*before* deduplication (§3.4), so the post-dedup total will be lower.

### 1.2 Coverage is NOT one continuous window per dataset — there is a 2020 hole

- **inst** covers 2010-01-01 → 2026-02-20 continuously (historical ends
  2020-12-31, the current pull begins 2021-01-01).
- **prof** covers 2010-01-01 → 2019-12-31 and 2021-01-01 → 2026-05-31.
  **Calendar year 2020 is absent from the professional data** (zero rows —
  the historical pull stops 2019-12-31 and the next pull starts 2021-01-01).

This is the single most important design consequence in the plan: a `0` for
`visits_prof_home` on a 2020 date would be a fabricated zero. Coverage must be
modeled as a **union of per-file date intervals per dataset**, and anything
outside it must be `<NA>`, never `0` (§4.3). Re-derive the intervals in Step
15a rather than hard-coding them, then assert the 2020 prof gap exists — if it
does not, the file set has changed and the implementer should stop and report.

### 1.3 Column names are stable across all five files

Every file has, with these exact names:
`"Bill Selection Date"`, `"Bill ID"`, `"Employee Mailing Postal Code"`,
`"Facility Postal Code"`. The files differ enormously in *width* (23 columns
for prof-historical, 24 for prof-20260317, 103 for prof-20260616, 80 for both
institutional files) and in column *order*. Read with `usecols=[...]` by name;
never rely on positional indexing.

### 1.4 Field formats

- `Bill Selection Date` — `MM/DD/YYYY`, quoted, zero missing in samples.
- Postal codes — ZIP+4 as `"75204-4193"` (10 chars); a small share appear as
  9 digits with no dash (`"75216581"`). Read as `str` — never numeric, which
  would destroy the leading zero on out-of-state ZIPs like `02116`. Normalize
  by stripping non-digits, taking the first 5 characters, and requiring
  exactly 5 digits and not `00000`; otherwise NA.
- `Bill ID` — integer-like string, unique within each file in 200k-row probes
  of both datasets. Assert per file (§6.2).

### 1.5 Facility ZIP is heavily missing in the institutional data

In a 200k-row probe of `Institutional_..._20260317.csv`, **`Facility Postal
Code` is missing on 54.2% of rows** (`Employee Mailing Postal Code`: 0.0%
missing). This is a first-order caveat for `visits_inst_fac`. Step 15 must
report missingness **by dataset × geo × year** so the user can judge whether
that series is usable at all. Do not silently drop those rows — count them.

### 1.6 `Bill Selection Date` is an administrative date

The user specified it, so use it. But note in the run report: it is the date
the bill entered the TDI selection, not the date of care. The institutional
files and the 20260616 professional file also carry `Service Bill From Date`
and `Admission Date` (in the institutional probe `Bill Selection Date` equals
`Service Bill From Date` on most rows); the professional-historical file has
neither, which is likely why `Bill Selection Date` is the only date available
across all five. Keep the aggregation parameterized on a single `DATE_COL`
constant so a service-date variant is a one-line change.

### 1.7 A row is a bill header, not strictly a distinct encounter

The user's framing (one row = one visit) is what we implement: counts are row
counts after Bill ID deduplication. State plainly in the header docstring and
the run report that these are **bill counts**, and that multiple bills can
arise from a single encounter.

### 1.8 The existing ZCTA panel

`clean_data/tx_zcta_daily_weather.parquet` — 600 MB, ~11.6M rows, keyed
`zcta5` (5-char string) × `date`. Columns:
`zcta5, date, year, month, day, doy, week, quarter, tmax, tmin, tmean,
tdmean, rh_mean, vpd_mean, zcta_vintage, county_fips, county_name, cz_id,
cz_name, area_km2, centroid_lon, centroid_lat, prism_stability`.

It is **era-partitioned** (see `13_build_zcta_panel.py`): rows for 2010-01-01
→ 2019-12-31 use the `zcta510` ZCTA set (`zcta_vintage='zcta510'`), rows for
2020-01-01 → 2026-03-17 use `zcta520`. `clean_data/zcta_meta.csv` has 3,924
rows = both eras stacked (~1,962 ZCTAs each). **The panel ends 2026-03-17** —
health rows after that date (professional data runs to 2026-05-31) have no
weather row and must be reported as out-of-range, not dropped silently.

### 1.9 ZIP codes are not ZCTAs

The panel keys on **ZCTA**; the health data carries **USPS ZIP**. We join
5-digit to 5-digit directly. PO-box-only and point ZIPs have no ZCTA and will
not match; out-of-state ZIPs are present (e.g. `19103`, `02116`, `72716`) and
are correctly excluded, since the panel is Texas-only. **Do not** invent or
download a crosswalk. Report the unmatched share (§4.4); if it exceeds 5% of
Texas-ZIP rows for any dataset × geo, **stop and report** rather than
proceeding — adopting a UDS/HUD ZIP→ZCTA crosswalk would be a separate,
user-approved task.

### 1.10 Python environment

No system Python on `Z:`. Always:

```
"Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe" script.py
```

Available: pandas 2.2.3, pyarrow 23.0.1, numpy, pyyaml. **duckdb and polars
are NOT installed** — write chunked pandas, do not add dependencies.

### 1.11 Measured I/O throughput

Sequential read off `Z:` benchmarked at **~44 MB/s**. 12.7 GB → ~5 minutes of
pure I/O, plus CSV parsing of 55M rows. Budget **~40–70 minutes** for Step 15.
That exceeds the 10-minute threshold in `.claude/CLAUDE.md`, so **report the
estimate and get approval before the first full run** (§7).

---

## 2. Outputs

| Path | What |
|---|---|
| `intermediate_data/health_visits/source_profile.csv` | per-file rows, date range, coverage interval, ZIP missingness |
| `intermediate_data/health_visits/visit_counts_long.parquet` | `zip5, date, dataset, geo, n_visits` |
| `intermediate_data/health_visits/diagnostics.csv` | per dataset × geo × year: total, missing/invalid ZIP, matched, unmatched, out-of-range, deduped |
| `intermediate_data/health_visits/unmatched_zips.csv` | visits whose ZIP never joins the panel, with reason |
| `clean_data/tx_zcta_daily_panel.parquet` | **the deliverable** — weather panel + 4 count columns |
| `clean_data/tx_zcta_daily_panel.csv` | same, only when `--csv` is passed (≈3.2 GB — §4.6) |
| `DeathStar/prism/logs/health_panel_YYYYMMDD_HHMMSS.log` | run log |

### 2.1 `config.yaml` additions

Additive only — do not touch any existing key.

```yaml
health:
  raw_dir: "Z:/ek559/DeathStar/raw_data/DeathStar health data"
  date_col:     "Bill Selection Date"
  bill_id_col:  "Bill ID"
  zip_home_col: "Employee Mailing Postal Code"
  zip_fac_col:  "Facility Postal Code"
  chunksize: 1000000
  # Processed in (dataset, priority) order; on a Bill ID collision the
  # earlier (newer-pull) entry wins — see §3.4.
  files:
    - {dataset: inst, priority: 1, name: "Institutional_Medical_Billing_Services_(SV2)_Header_Information_20260317.csv"}
    - {dataset: inst, priority: 2, name: "Institutional_Medical_Billing_Services_(SV2)_Header_Information_-_Historical_20260317.csv"}
    - {dataset: prof, priority: 1, name: "Professional_Medical_Billing_Services_(SV1)_Header_Information_20260616.csv"}
    - {dataset: prof, priority: 2, name: "Professional_Medical_Billing_Services_(SV1)_Header_Information_20260317.csv"}
    - {dataset: prof, priority: 3, name: "Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv"}

output_health:
  health_dir:      "Z:/ek559/DeathStar/intermediate_data/health_visits"
  counts_parquet:  "Z:/ek559/DeathStar/intermediate_data/health_visits/visit_counts_long.parquet"
  source_profile:  "Z:/ek559/DeathStar/intermediate_data/health_visits/source_profile.csv"
  diagnostics_csv: "Z:/ek559/DeathStar/intermediate_data/health_visits/diagnostics.csv"
  unmatched_csv:   "Z:/ek559/DeathStar/intermediate_data/health_visits/unmatched_zips.csv"
  panel_parquet:   "Z:/ek559/DeathStar/clean_data/tx_zcta_daily_panel.parquet"
  panel_csv:       "Z:/ek559/DeathStar/clean_data/tx_zcta_daily_panel.csv"
```

### 2.2 Why `prism/` and not `build/`

These scripts extend the ZCTA panel and reuse `config.yaml`, which every
prism script loads by the relative path `"config.yaml"`. All three new scripts
must therefore be **run from `DeathStar/prism/`**. Numbering continues the
existing scheme (10–14 are the ZCTA weather steps).

---

## 3. Step 15 — `15_aggregate_health_visits.py`

Reduces 12.7 GB of raw CSV to a small long-format count table.

### 3.1 Structure

```
for each file in cfg['health']['files'], in (dataset, priority) order:
    for chunk in pd.read_csv(path, usecols=FOUR_COLS, dtype=str,
                             chunksize=cfg['health']['chunksize']):
        normalize date, zip_home, zip_fac, bill_id      (§3.2)
        apply dedup mask                                 (§3.4)
        tally diagnostics counters                       (§3.5)
        accumulate groupby counts for home and for fac
```

Accumulate into `dict[(dataset, geo)] -> pd.Series` indexed by `(zip5, date)`;
per chunk compute `chunk.groupby(["zip5","date"]).size()` and combine with
`.add(existing, fill_value=0)`. Cardinality is bounded by ~2k TX ZIPs ×
5,920 days, so this stays small. Never hold raw rows across chunks.

Add CLI flags: `--nrows N` (cap rows read per file, for smoke tests),
`--files inst|prof|all`, `--force`.

### 3.2 Normalization — three small, separately testable functions

```python
def norm_date(s):        # Series[str] -> datetime64
    return pd.to_datetime(s, format="%m/%d/%Y", errors="coerce")

def norm_zip5(s):        # Series[str] -> Series[str], NA when invalid
    z = s.fillna("").str.replace(r"\D", "", regex=True).str.slice(0, 5)
    return z.where(z.str.fullmatch(r"\d{5}") & (z != "00000"))

def norm_bill_id(s):
    return pd.to_numeric(s, errors="coerce").astype("Int64")
```

A ZIP that fails validation is *missing*, not zero. Assert the §6.1 cases at
import time.

### 3.3 Step 15a — the profile

Emit `source_profile.csv`, one row per file: `file, dataset, priority, n_rows,
date_min, date_max, n_bad_dates, pct_zip_home_missing, pct_zip_fac_missing,
n_bill_id_dupes_within_file, n_dropped_as_duplicate`.

Accumulate these counters **during** the counting pass and write the profile
at the end — a separate profiling pass would double the I/O. The one thing
needed *before* the counting pass is each file's date range, for the dedup
window (§3.4); get it with a cheap first-field-only prescan
(`usecols=[date_col]`, which is fast because only one column is materialized)
or hard-code from §1.1 and assert against the profile afterwards.

Derive and write, per dataset, the **coverage intervals** — the union of its
files' `[date_min, date_max]` (for prof: two intervals, with 2020 excluded,
§1.2). Step 16 consumes these. Assert the prof gap exists.

### 3.4 Deduplication (professional only, but code it generically)

Within a dataset, a `Bill ID` must be counted once. Files are processed in
priority order; the first file to claim a Bill ID wins (newest pull wins).

A Python set of ~50M bill IDs is too heavy. Duplication is only possible
inside the **date window where two files of the same dataset overlap**:

1. Compute each file's `[date_min, date_max]` (§3.3).
2. For a dataset, the dedup window is the union of pairwise intersections of
   its files' ranges — for `prof`, expected ≈ 2024-05-31 → 2024-06-30; for
   `inst`, empty (2010–2020 vs 2021–2026 do not overlap).
3. While processing that dataset's files: rows whose date falls inside the
   dedup window are checked against a per-dataset `set` — drop if present,
   else add. Rows outside the window bypass the set entirely.
4. Log `n_dropped_as_duplicate` per file.

If a dedup window exceeds ~90 days, or the set would exceed ~20M entries,
**stop and report** instead of trying to hold it. The fallback — a hard date
partition where each file owns a disjoint date range and the newest pull owns
the boundary — should be proposed to the user, not applied unilaterally.

Also assert Bill ID uniqueness *within* each file; a violation invalidates the
strategy, so stop and report.

### 3.5 Diagnostics counters (per file, per geo)

`n_rows`, `n_bad_date`, `n_date_out_of_panel_range` (date < 2010-01-01 or
> 2026-03-17), `n_zip_missing`, `n_zip_invalid`, `n_dropped_as_duplicate`,
`n_counted`. These feed the §5.3 accounting identity, so they must be exact.
Break the diagnostics CSV out by dataset × geo × year.

### 3.6 Output shape

`visit_counts_long.parquet`: `zip5` (str), `date` (datetime64), `dataset`
(`inst`/`prof`), `geo` (`home`/`fac`), `n_visits` (int32). Only rows with
`n_visits > 0`.

---

## 4. Step 16 — `16_build_zcta_health_panel.py`

### 4.1 Load

Read `clean_data/tx_zcta_daily_weather.parquet` (`zcta5` as str, `date` as
datetime64). ~11.6M rows, ~3–4 GB in memory with all columns. Prefer the
simple full read; if memory is tight, read `["zcta5","date"]`, build the count
columns, then re-attach the weather columns by position after asserting the
key order is unchanged.

### 4.2 Pivot and join

Pivot `visit_counts_long` to wide on `(zip5, date)` with the four columns
named per §0. Left-join onto the panel on `["zcta5","date"]`.

The join is naturally era-correct: each panel row already carries its era's
`zcta5`, so a ZIP that exists only in `zcta510` finds no partner in `zcta520`
rows and vice versa.

**Assert the panel row count is unchanged by the join.** A many-to-many
blow-up here is the most likely silent bug — assert the counts table is unique
on `(zip5, date)` *before* pivoting.

### 4.3 Zero vs missing — get this right

A `NaN` after the join means "no bills recorded", which is a true **zero**
only *inside that dataset's coverage intervals* (§3.3). Therefore, per dataset
independently:

- date inside a coverage interval → fill `NaN` with `0`
- date outside every coverage interval → leave `<NA>`

inst and prof have different coverage; in particular **all 2020 dates must
leave `visits_prof_home` / `visits_prof_fac` as `<NA>`, not 0** (§1.2). Do not
apply a single window to all four columns.

Store as pandas nullable `Int32` so out-of-coverage rows stay `<NA>` rather
than becoming `0.0` floats. Add two boolean helper columns, `inst_covered` and
`prof_covered`, so downstream analysis never re-derives the windows.

### 4.4 Unmatched-ZIP accounting

Anti-join the counts table against the panel's `(zcta5, date)` universe and
write `unmatched_zips.csv` with `zip5, dataset, geo, n_visits_total, reason`
where reason ∈ {`out_of_state`, `tx_zip_no_zcta`, `date_out_of_panel_range`,
`date_out_of_coverage`}. Label `out_of_state` by ZIP prefix (Texas = 733,
750–799, 885); this label is diagnostic only, nothing downstream depends on it.

Compute and print `pct_unmatched_tx = tx_zip_no_zcta / (matched +
tx_zip_no_zcta)` per dataset × geo. **If any exceeds 5%, stop and report**
(§1.9).

### 4.5 Column order

Preserve the weather panel's existing column order exactly, then append:
`visits_inst_home, visits_inst_fac, visits_prof_home, visits_prof_fac,
inst_covered, prof_covered`.

### 4.6 Write

Always write parquet (expect ~650–700 MB). Write CSV **only** with `--csv`:
the weather CSV alone is 2.9 GB, so the joined CSV is ≈3.2 GB, and
`.claude/CLAUDE.md` requires flagging any output >1 GB.

Never overwrite `tx_zcta_daily_weather.*`. If `tx_zcta_daily_panel.parquet`
already exists, refuse to overwrite unless `--force` is passed, and say so.

---

## 5. Step 17 — `17_validate_zcta_health_panel.py`

Mirror `14_validate_zcta_panel.py`: a `check(name, cond, detail)` helper that
prints `[PASS]`/`[FAIL]`, and `sys.exit(1)` if anything failed, so the script
works as a CI-style gate.

1. **Shape** — row count exactly equals `tx_zcta_daily_weather`; no duplicate
   `(zcta5, date)`; column count = weather columns + 6.
2. **Weather untouched** — every weather value column is identical to the
   source panel after sorting on the key.
3. **Accounting identity** (the important one) — for each dataset × geo:
   `sum(panel column, skipna) + unmatched_visits + n_zip_missing +
   n_zip_invalid + n_bad_date + n_date_out_of_panel_range +
   n_dropped_as_duplicate == n_rows in that dataset's sources`.
   Must reconcile to the row against the Step 15 diagnostics.
4. **Zero/missing semantics** — no `NaN` inside a coverage interval; every
   value outside coverage is `<NA>`; no negatives; dtype is `Int32`. Assert
   specifically that all 2020 rows have `<NA>` for both prof columns.
5. **Era tripwire** — every row's `zcta5` belongs to its `zcta_vintage`'s ZCTA
   set in `zcta_meta.csv` (cheap; re-assert).
6. **Plausibility spot checks** — print for `visits_prof_home`: (a) annual
   totals; (b) mean weekday vs weekend count; (c) top 10 ZCTAs by total visits
   (expect Houston / DFW / San Antonio urban ZCTAs); (d) the ZCTA-77002 series
   for 2011-08-01 → 08-07. These are for eyeballing, except the
   weekday/weekend ratio, asserted as a soft check at > 1.2 — bills should
   drop sharply on weekends, and if they do not, the date column is not
   behaving as assumed.

---

## 6. Tripwires to code in

1. `norm_zip5("02116-5066") == "02116"`, `norm_zip5("75216581") == "75216"`,
   `norm_zip5("00000-0000")` is NA — asserted at import time.
2. `Bill ID` unique within each file.
3. Counts table unique on `(zip5, date, dataset, geo)` before pivoting.
4. Panel row count invariant across the join.
5. Accounting identity (§5.3) reconciles exactly.
6. Professional coverage has a 2020 gap; prof columns are `<NA>` for all 2020
   dates.
7. No write of any kind under `raw_data/`.
8. Step 15a's per-file row counts and date ranges match §1.1 exactly. A
   mismatch means the file set changed since 2026-08-20 — stop and report,
   because the coverage intervals and the dedup window are derived from it.

---

## 7. Execution order and cost gates

```
1. git status; if dirty, ask before proceeding. Then:
   git checkout -b health-visit-panel
2. Add the config.yaml blocks (§2.1).
3. Write scripts 15/16/17 with the standard header block
   (Script / Purpose / Inputs / Outputs / Author / Date).
4. SMOKE TEST FIRST: run 15 with --nrows 500000 across all five files
   (<2 min). Inspect source_profile.csv and diagnostics.csv, then run
   16 and 17 on those partial counts and confirm all three run clean.
5. REPORT THE COST ESTIMATE AND WAIT FOR APPROVAL before the full Step 15
   run: ~40-70 min, ~12.7 GB read, <100 MB of output.
   (.claude/CLAUDE.md requires approval for >10 min or >500 MB.)
6. Full run: 15, then 16, then 17, tee'd to logs/.
7. Report back: the diagnostics table, the four unmatched percentages, the
   institutional facility-ZIP missingness by year (§1.5), the prof 2020 gap,
   and the §5.6 spot-check output.
```

---

## 8. Rules for the implementing model

- `raw_data/` is strictly read-only. Never write, move, or delete there.
- Do not modify or overwrite `clean_data/tx_zcta_daily_weather.*`, and do not
  change any existing `config.yaml` key. Everything here is additive.
- snake_case names; every script gets the header block required by
  `.claude/CLAUDE.md`; `date` is class Date, `YYYY-MM-DD`.
- Use the full path to the project virtualenv python (§1.10). No new
  dependencies — pandas / pyarrow / numpy / pyyaml only.
- Print progress per file and every ~10 chunks. A silent 40-minute script is
  unreviewable.
- When a §6 tripwire fires or an unmatched rate exceeds its threshold, **stop
  and report to the user** — do not paper over it with a fallback.
- These caveats must appear in the final run report, not just in code
  comments: institutional facility-ZIP missingness (§1.5), `Bill Selection
  Date` is administrative not clinical (§1.6), counts are bill counts (§1.7),
  ZIP ≠ ZCTA (§1.9), professional data has no 2020 (§1.2), and health data
  extends past the panel's 2026-03-17 end.
