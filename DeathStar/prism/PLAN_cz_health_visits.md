# PLAN — Commuting-Zone × Day Health-Visit Panel

**Author:** EK (plan drafted 2026-08-22; to be implemented by a Sonnet model)
**Status:** ready to implement
**Companion plan:** `PLAN_zcta_health_visits.md` (the ZCTA version — read §1 of it
for the source-data facts, which are NOT repeated here)

---

## 0. TL;DR of the design

Produce a **commuting zone × day** panel: one row per `cz_id` × `date`, carrying
the CZ weather variables plus the **same four daily visit-count variables** as
the ZCTA panel, aggregated to CZ.

| Column | Dataset | Geography field on the claim |
|---|---|---|
| `visits_inst_home` | Institutional (SV2) | `Employee Mailing Postal Code` |
| `visits_inst_fac`  | Institutional (SV2) | `Facility Postal Code` |
| `visits_prof_home` | Professional (SV1)  | `Employee Mailing Postal Code` |
| `visits_prof_fac`  | Professional (SV1)  | `Facility Postal Code` |

Weather comes from the **existing** `clean_data/tx_cz_daily_weather.parquet`
(49 CZs × 5,920 days = 290,080 rows). Counts come from the **existing**
`intermediate_data/health_visits/visit_counts_long.parquet` produced by
`15_aggregate_health_visits.py`. **Step 15 is NOT re-run** — the expensive
12.7 GB pass is already done and its output is reused as-is.

Two new scripts, both run from `DeathStar/prism/`:

```
18_build_cz_health_panel.py     counts + zip5->cz crosswalk + cz weather
                                  -> clean_data/tx_cz_daily_panel.parquet
19_validate_cz_health_panel.py  -> pass/fail gate + report
```

This is a **small, cheap job**: ~290k output rows, a few minutes of runtime,
<150 MB of output. It does **not** cross the `.claude/CLAUDE.md` cost-approval
thresholds (>10 min or >500 MB), so no pre-run approval gate is needed — just
report the result.

---

## 1. Verified facts — do not re-litigate these

Checked directly against the files on 2026-08-22.

### 1.1 The CZ weather panel already exists and is the weather source

`clean_data/tx_cz_daily_weather.parquet` — 17.6 MB, **290,080 rows** =
49 CZs × 5,920 days, 2010-01-01 → 2026-03-17, unique on `(cz_id, date)`.
22 columns, in this exact order:

```
cz_id, cz_name, date, year, month, day, doy, week, quarter,
ppt, tmax, tmin, tmean, tdmean, rh_mean, vpd_mean,
n_counties, area_km2, centroid_lon, centroid_lat, geo_vintage, prism_stability
```

`cz_id` is dtype **object (string)**, e.g. `"481"`, `"219"`. `date` is
`datetime64[ns]`.

Two things to note versus the ZCTA weather panel:

- It **has `ppt`** (the ZCTA panel does not — the 800 m pipeline only pulls
  `tmax/tmin/tmean/tdmean`). Precipitation is available at CZ level and should
  be carried through.
- It uses **fixed geography for the whole 2010–2026 window** (`cb_2024`
  counties, `czone_2020` CZ definitions). There is **no era partition** —
  unlike the ZCTA panel, which switches ZCTA vintage at 2020-01-01. This is
  the central design difference and drives §3.2.

Do **not** modify or overwrite `tx_cz_daily_weather.*`.

### 1.2 The Step-15 count table already exists and is the count source

`intermediate_data/health_visits/visit_counts_long.parquet` — **12,367,343
rows**, columns `zip5` (str), `date` (datetime64), `n_visits` (int32),
`dataset` (`inst`/`prof`), `geo` (`home`/`fac`). Date range is already clipped
to 2010-01-01 → 2026-03-17 (Step 15 tallies anything outside as
`n_date_out_of_panel_range` rather than emitting it). Totals:

| dataset | geo | total visits in counts table |
|---|---|---|
| inst | home | 3,477,347 |
| inst | fac  | 1,322,717 |
| prof | home | 38,753,875 |
| prof | fac  | 38,752,407 |

Assert these four totals on load. A mismatch means Step 15 was re-run with
different inputs and the reconciliation targets in §5 are stale — stop and
report.

Also present and required as inputs:
`source_profile.csv` (coverage intervals), `diagnostics.csv` (accounting
identity).

### 1.3 There is no ZIP→CZ crosswalk in the repo — build one from `zcta_meta.csv`

`clean_data/zcta_meta.csv` — **3,923 rows**, columns
`zcta5, zcta_vintage, area_km2, centroid_lon, centroid_lat, county_fips,
county_name, cz_id, cz_name`. It is the two ZCTA vintages stacked
(`zcta510`: 1,934 rows; `zcta520`: 1,989 rows), covering **1,999 distinct
ZCTAs**. `cz_id` was assigned in `11_get_zctas.py` by **largest-area overlap**
of the ZCTA polygon with a Texas county, then county → CZ.

Verified properties:

- All **49** CZs in `cz_meta.csv` appear in `zcta_meta.csv`, in **both**
  vintages. No CZ is left without ZCTAs.
- No `cz_id` appears in `zcta_meta.csv` that is absent from `cz_meta.csv`.
- **12 ZCTAs are assigned different `cz_id` in the two vintages** — boundary
  shifts on ZCTAs that straddle a CZ line. §3.3 specifies the tie-break.

**Do not** download or invent a UDS/HUD ZIP→ZCTA or ZIP→county crosswalk.
Same rule as the ZCTA plan §1.9: adopting an external crosswalk is a separate,
user-approved task.

### 1.4 Coverage windows are identical to the ZCTA panel

The 2020 professional-data gap (`PLAN_zcta_health_visits.md` §1.2) applies
unchanged: `visits_prof_home` / `visits_prof_fac` must be `<NA>`, never `0`,
for every 2020 date. Institutional coverage is continuous 2010-01-01 →
2026-02-20. Derive the intervals from `source_profile.csv` using the **same**
`coverage_intervals()` / `in_any_interval()` helpers already in
`16_build_zcta_health_panel.py` — copy them, do not re-derive the logic.

### 1.5 The existing ZCTA health panel is the reconciliation target

`clean_data/tx_zcta_daily_panel.parquet` — 613 MB, 11,574,020 rows, 29 cols,
built and validated 2026-08-21. It is **not an input to the build** (§3.1
builds from `visit_counts_long` directly), but Step 19 reads it for the
cross-panel reconciliation in §5.4. That check is the single most valuable
validation in this plan — do not skip it to save memory.

Its own caveats live in `CAVEATS_zcta_health_visits.md` and all carry over.

### 1.6 Python environment

No system Python on `Z:`. Always:

```
"Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe" script.py
```

pandas 2.2.3, pyarrow 23.0.1, numpy, pyyaml. **No duckdb, no polars.** Do not
add dependencies. `geopandas` is available but is **not needed** — no spatial
operation is performed here; the crosswalk comes out of `zcta_meta.csv`.

### 1.7 Known dtype trap

`cz_id` is a string everywhere it is written (`"481"`, not `481`), but
`pd.read_csv` will happily parse it as int64 and silently break every join.
A dtype mismatch of exactly this kind was already fixed once in this repo
(commit `e5a1f5c`). **Read `cz_id` with `dtype={"cz_id": str}` from every CSV
and `.astype(str)` after every parquet read**, and assert on both sides of
each merge that `cz_id` is object dtype before merging.

---

## 2. Outputs

| Path | What |
|---|---|
| `intermediate_data/health_visits/zip5_to_cz.csv` | the crosswalk: `zip5, cz_id, cz_name, source_vintage, vintage_conflict` |
| `intermediate_data/health_visits/cz_unmatched_zips.csv` | visits whose ZIP never maps to a CZ, with reason |
| `intermediate_data/health_visits/cz_vs_zcta_reconciliation.csv` | per dataset × geo × year: CZ total, ZCTA-panel total, union-recovered, residual |
| `clean_data/tx_cz_daily_panel.parquet` | **the deliverable** |
| `clean_data/tx_cz_daily_panel.csv` | same, always written (≈80 MB, well under the 1 GB flag) |
| `DeathStar/prism/logs/step18_YYYYMMDD_HHMMSS.log`, `step19_*.log` | run logs |

### 2.1 `config.yaml` additions

Additive only — a new top-level block. **Do not touch any existing key**,
including the `output_health` block.

```yaml
# ============================================================
# CZ x day health-visit panel (PLAN_cz_health_visits.md) —
# additive, reuses the Step-15 counts and the CZ weather panel.
# ============================================================

output_cz_health:
  zip5_to_cz_csv:      "Z:/ek559/DeathStar/intermediate_data/health_visits/zip5_to_cz.csv"
  cz_unmatched_csv:    "Z:/ek559/DeathStar/intermediate_data/health_visits/cz_unmatched_zips.csv"
  reconciliation_csv:  "Z:/ek559/DeathStar/intermediate_data/health_visits/cz_vs_zcta_reconciliation.csv"
  cz_panel_parquet:    "Z:/ek559/DeathStar/clean_data/tx_cz_daily_panel.parquet"
  cz_panel_csv:        "Z:/ek559/DeathStar/clean_data/tx_cz_daily_panel.csv"
```

Everything else is read through existing keys: `output["panel_parquet"]`
(CZ weather), `output["cz_meta_csv"]`, `output_zcta["zcta_meta_csv"]`,
`output_zcta["zcta_panel_parquet"]`, and the whole `output_health` block.

---

## 3. Step 18 — `18_build_cz_health_panel.py`

### 3.1 Build from the counts table, not by summing the ZCTA panel

Two routes exist. Take the first:

- **(A) Chosen: re-map `visit_counts_long` → CZ directly.** Join a ZIP5 → CZ
  crosswalk onto the counts table, group to `(cz_id, date, dataset, geo)`,
  pivot, join onto the CZ weather panel.
- (B) Rejected: `groupby(cz_id, date).sum()` on `tx_zcta_daily_panel.parquet`.

Route B looks simpler but is wrong for this panel: the ZCTA panel is
era-partitioned, so a visit in a ZIP that is a ZCTA in only one vintage is
already dropped before aggregation. The CZ panel has **fixed** geography
(§1.1), so it can and should recover those visits. Route A also avoids loading
a 613 MB file to produce a 290k-row output.

Route B is not discarded, though — it is computed inside **Step 19** as the
reconciliation baseline (§5.4), which is exactly where the difference between
the two routes becomes an auditable number rather than a silent choice.

### 3.2 The ZIP5 → CZ crosswalk (the one real design decision)

Build one **vintage-union, fixed** crosswalk covering all 1,999 ZCTAs, applied
uniformly across 2010–2026 — matching how the CZ weather panel treats
geography as fixed (§1.1).

```
priority 1: zcta520 assignment (2020 vintage)   -> source_vintage = "zcta520"
priority 2: zcta510 assignment, for ZCTAs absent from zcta520
                                                -> source_vintage = "zcta510"
```

`zcta520` wins because the CZ definitions are `czone_2020` and the county
layer is `cb_2024` — the 2020 vintage is the closest match to the geography
the weather panel is built on. For the **12 conflicting ZCTAs** (§1.3) set
`vintage_conflict = True`, print them with their two `cz_id` values and their
total visit volume across all four series, and carry that volume into the run
report. If the conflicting ZCTAs account for **>0.5% of total visits in any
dataset × geo**, stop and report — that would make the tie-break material
rather than incidental, and the user should choose it.

Write the crosswalk to `zip5_to_cz.csv` before doing anything else with it.
Assert: 1,999 rows, unique on `zip5`, no missing `cz_id`, all 49 CZs present,
every `cz_id` present in `cz_meta.csv`.

### 3.3 Aggregate

```python
counts = counts.merge(xw[["zip5", "cz_id"]], on="zip5", how="left")
matched = counts[counts["cz_id"].notna()]
agg = (matched.groupby(["cz_id", "date", "dataset", "geo"], as_index=False)
              ["n_visits"].sum())
```

Counts are **summed** across the ZIPs in a CZ — they are extensive counts, not
intensive averages. This is deliberately different from the weather variables
in `04c_build_cz_panel.py`, which are area-weighted *means*. Say so in a
comment; a future reader will wonder.

Assert `agg` is unique on `(cz_id, date, dataset, geo)` before pivoting
(tripwire §6.3), then pivot to the four wide columns named per §0.

### 3.4 Unmatched accounting

Anti-join: ZIPs in the counts table with no `cz_id`. Write
`cz_unmatched_zips.csv` with `zip5, dataset, geo, n_visits_total, reason`,
reason ∈ {`out_of_state`, `tx_zip_no_zcta`}. Label `out_of_state` by ZIP
prefix (Texas = `733`, `750`–`799`, `885`) — diagnostic only, same as the ZCTA
plan §4.4.

Compute `pct_unmatched_tx = tx_zip_no_zcta / (matched + tx_zip_no_zcta)` per
dataset × geo and print it **next to the ZCTA panel's published rate** from
`CAVEATS_zcta_health_visits.md` §5 (inst/home 1.95%, inst/fac 5.08%,
prof/home 6.25%, prof/fac 8.23%).

**Expected result:** every CZ rate should be *lower* than its ZCTA
counterpart, because the union crosswalk recovers the vintage-artifact share
(~10–20% of ZCTA unmatched volume). If any CZ rate comes out **higher** than
the ZCTA rate, the crosswalk is broken — **stop and report**. That inequality
is the cheapest possible sanity check on §3.2 and it must be coded as an
assertion, not just printed.

The residual unmatched is the non-geographic PO-Box / unique-ZIP share
(`75284`, `77210`, `77555`, …) which no crosswalk resolves. Do not apply the
5% hard stop from the ZCTA plan here — it was already adjudicated as non-fatal
and approved on 2026-08-21. Report the rates; warn; proceed.

### 3.5 Join, then zero-vs-missing

Left-join the four pivoted columns onto the CZ weather panel on
`["cz_id", "date"]`. **Assert the row count stays exactly 290,080** after each
merge (tripwire §6.4).

Then apply the zero-vs-missing rule **per dataset independently**, reusing the
logic in `16_build_zcta_health_panel.py` §6 verbatim:

- date inside that dataset's coverage intervals → fill `NaN` with `0`
- date outside every coverage interval → leave `<NA>`
- before the NA-fill, assert no matched non-null value falls outside its own
  dataset's coverage (the "leaked" check in `16_…py` lines 253–259) — copy it

Store as pandas nullable **`Int32`**. Add `inst_covered` / `prof_covered`
booleans. Assert all 2020 rows are `<NA>` for both prof columns.

`Int32` is sufficient headroom: the largest plausible CZ-day value is the
Houston CZ on a peak professional-billing weekday, on the order of 10⁴.

### 3.6 Column order and write

Preserve the weather panel's 22 columns in their existing order, then append:

```
visits_inst_home, visits_inst_fac, visits_prof_home, visits_prof_fac,
inst_covered, prof_covered
```

→ 28 columns, 290,080 rows. Sort `["cz_id", "date"]`.

Write **both** parquet and CSV unconditionally (expect ~20 MB and ~80 MB) —
unlike the ZCTA panel, there is no size reason to gate the CSV. Refuse to
overwrite an existing `tx_cz_daily_panel.parquet` without `--force`, and say
so. Never touch `tx_cz_daily_weather.*` or `tx_zcta_daily_panel.*`.

CLI flags: `--force`, `--no-csv`.

---

## 4. Step 19 — `19_validate_cz_health_panel.py`

Mirror `17_validate_zcta_health_panel.py` exactly in structure: a
`check(name, cond, detail)` helper printing `[PASS]`/`[FAIL]`, collecting
failures, and `sys.exit(1)` at the end if any failed.

### 4.1 Shape

Row count == 290,080 == `len(tx_cz_daily_weather)`; unique on `(cz_id, date)`;
49 distinct `cz_id`, all present in `cz_meta.csv`; 5,920 distinct dates,
2010-01-01 → 2026-03-17; column count == 22 + 6.

### 4.2 Weather untouched

Every weather column identical to `tx_cz_daily_weather.parquet` after sorting
on `(cz_id, date)` — `np.allclose(..., equal_nan=True)` for numerics, string
comparison otherwise. Include `ppt`.

### 4.3 Zero/missing semantics

Per dataset × geo: dtype is `Int32`; no `NaN` inside coverage; all `<NA>`
outside coverage; no negatives. All 2020 rows `<NA>` for both prof columns.

### 4.4 Cross-panel reconciliation — the important check

This is the check that makes the CZ panel trustworthy. For each
dataset × geo × year:

```
cz_total(y)  ==  zcta_panel_total(y)  +  union_recovered(y)
```

where:

- `cz_total(y)` = sum of the CZ panel column over year `y` (skipna)
- `zcta_panel_total(y)` = the same column summed over
  `tx_zcta_daily_panel.parquet` for year `y`
- `union_recovered(y)` = visits in `visit_counts_long` for year `y` whose
  `zip5` maps to a CZ via the union crosswalk but whose `zip5` is **not** in
  the ZCTA set of the vintage that owns that date (`zcta510` for dates
  ≤ 2019-12-31, `zcta520` for dates ≥ 2020-01-01)

The union crosswalk's matched set is a strict **superset** of the era-strict
match, so `union_recovered ≥ 0` and this identity must hold **exactly**, to
the visit. Assert equality, not approximate equality. Write the full table to
`cz_vs_zcta_reconciliation.csv` with a `residual` column that must be all
zeros.

If it does not reconcile, the crosswalk or the aggregation is wrong — stop and
report; do not adjust a tolerance to make it pass.

### 4.5 Accounting identity against Step 15

Same shape as `17_…py` §3, with the CZ unmatched file substituted:

```
sum(CZ panel column, skipna) + cz_unmatched_visits + n_zip_missing
  + n_zip_invalid + n_bad_date + n_date_out_of_panel_range
  + n_dropped_as_duplicate  ==  n_rows in that dataset's sources
```

using `diagnostics.csv` for the right-hand terms. Must reconcile exactly, per
dataset × geo.

### 4.6 Plausibility spot checks

Printed for eyeballing, except the one asserted item:

1. Annual totals for all four columns.
2. **Weekday vs weekend mean for `visits_prof_home` — asserted at ratio > 1.2.**
   Bills should drop sharply on weekends; if they do not, the date column is
   not behaving as assumed.
3. Top 10 CZs by total `visits_prof_home`. Expect Houston (`481`), Dallas,
   San Antonio, Austin, Fort Worth at the top. Print `cz_name`, not just
   `cz_id`.
4. The Houston CZ series for 2011-08-01 → 2011-08-07 (the 2011 Texas heat
   wave), with `tmax` alongside the four count columns.
5. Number of CZ-days with a `0` count inside coverage, by CZ — a large rural
   CZ with many structural zeros is expected and fine; the Houston CZ having
   any zero on a covered weekday is not, and should be printed loudly if it
   occurs.

---

## 5. Tripwires to code in

1. `visit_counts_long.parquet` totals match §1.2 exactly (all four).
2. Crosswalk: 1,999 rows, unique on `zip5`, 49 CZs, no missing `cz_id`.
3. `agg` unique on `(cz_id, date, dataset, geo)` before pivoting.
4. Panel row count is exactly 290,080 after every merge.
5. Every CZ `pct_unmatched_tx` is **lower** than its ZCTA counterpart (§3.4).
6. Vintage-conflict ZCTAs carry <0.5% of any series' visits (§3.2).
7. `cz_id` is object dtype on both sides of every merge (§1.7).
8. All 2020 rows are `<NA>` for both prof columns.
9. Cross-panel reconciliation residual is exactly zero (§4.4).
10. No write of any kind under `raw_data/`; no write to
    `tx_cz_daily_weather.*`, `tx_zcta_daily_weather.*`, or
    `tx_zcta_daily_panel.*`.

---

## 6. Execution order

```
1. git status; if dirty, ask before proceeding. Then branch off the current
   health-visit-panel branch:  git checkout -b cz-health-panel
2. Add the config.yaml block (§2.1).
3. Write 18 and 19 with the standard header block
   (Script / Purpose / Inputs / Outputs / Author / Date).
4. Run 18, then 19, tee'd to logs/. Both are fast (minutes) — no cost-approval
   gate is required, and none should be requested.
5. Write CAVEATS_cz_health_visits.md (§7).
6. Report back (§7).
```

If Step 5 or 9 of the tripwires fires, stop and report rather than adjusting
thresholds.

---

## 7. Reporting and caveats

Write `DeathStar/prism/CAVEATS_cz_health_visits.md` in the same shape as
`CAVEATS_zcta_health_visits.md`. It must carry forward **every** caveat from
that file — bill counts not encounters, `Bill Selection Date` is
administrative, no 2020 professional coverage, institutional facility ZIP is
54% missing, health data extends past 2026-03-17, ZIP ≠ ZCTA — and add these
CZ-specific ones:

1. **Counts are summed; weather is area-weighted mean.** The two column
   families aggregate differently by design.
2. **The ZIP→CZ crosswalk is vintage-union and fixed across 2010–2026**, using
   `zcta520` assignments with `zcta510` fallback. 12 ZCTAs disagreed across
   vintages; state the tie-break and the visit volume affected.
3. **CZ totals exceed ZCTA-panel totals**, by the exactly-quantified
   `union_recovered` amount in `cz_vs_zcta_reconciliation.csv`. Anyone
   comparing the two panels will notice this; they should find the number
   already documented.
4. **`visits_*_home` is the series that matches the project's stated unit of
   analysis** — `.claude/CLAUDE.md` defines worker location as home ZIP → CZ.
   `visits_*_fac` locates the billing facility, which is a different object and
   should not be used as a worker-location measure.
5. **Residual unmatched ZIPs are non-geographic** (PO-Box / unique ZIPs). Give
   the per-series rate and the largest offending ZIPs.
6. **CZ coverage is not Texas-exclusive.** Several of the 49 CZs are named for
   out-of-state anchors (e.g. `219` Lake Charles, LA; `352` Clovis, NM)
   because they contain Texas counties. Their weather is the area-weighted
   mean over their **Texas** counties only, and their visit counts cover only
   their Texas ZIPs — so those CZs are partial-geography units. Flag them; a
   CZ-level analysis may want to drop them.

The final run report to the user must include: the crosswalk summary,
the four CZ unmatched rates side by side with the ZCTA rates, the
reconciliation table, the annual totals, and the §4.6 spot checks.

---

## 8. Rules for the implementing model

- `raw_data/` is strictly read-only.
- Do not re-run Step 15. Do not modify `tx_cz_daily_weather.*`,
  `tx_zcta_daily_weather.*`, or `tx_zcta_daily_panel.*`. Do not change any
  existing `config.yaml` key.
- Reuse `coverage_intervals()`, `in_any_interval()`, `is_tx_zip()`, and the
  `stop()` / `check()` helpers from `16_…py` and `17_…py` rather than writing
  new ones — the two pipelines should stay recognizably the same code.
- snake_case; header block on every script; `date` is class Date, `YYYY-MM-DD`;
  `cz_id` is the commuting-zone identifier per `.claude/CLAUDE.md`.
- Full path to the project virtualenv python (§1.6). No new dependencies.
- When a §5 tripwire fires, **stop and report** — do not paper over it with a
  fallback or a loosened tolerance.
