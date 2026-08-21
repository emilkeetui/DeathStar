# Caveats — ZCTA Health-Visit Panel

**File:** `clean_data/tx_zcta_daily_panel.parquet`
**Built by:** `15_aggregate_health_visits.py` → `16_build_zcta_health_panel.py` → `17_validate_zcta_health_panel.py`
**Full run:** 2026-08-21 (see `PLAN_zcta_health_visits.md` for the design)

11,574,020 rows (identical to `tx_zcta_daily_weather.parquet`), 613 MB, 29
columns (23 weather + `visits_inst_home`, `visits_inst_fac`,
`visits_prof_home`, `visits_prof_fac`, `inst_covered`, `prof_covered`). All
Step 17 validation checks passed: shape, weather-columns-untouched,
accounting identity (per dataset × geo), zero/NA semantics, and the
ZCTA-vintage era tripwire.

Read these caveats before using the panel for analysis.

---

## 1. Bill counts, not clinical encounters

Each count is a row (bill header) after within-dataset Bill ID
deduplication — not a distinct clinical visit. A single encounter can
generate multiple bills, so these series should be described as **bill
counts**, not visit or encounter counts.

## 2. `Bill Selection Date` is administrative, not clinical

The date column used throughout (`Bill Selection Date`) is when the bill
entered TDI's selection process, not the date care was delivered. In the
institutional data, it equals `Service Bill From Date` on most sampled rows,
but this has not been verified across the full data.

## 3. No professional-data coverage for calendar year 2020

`visits_prof_home` and `visits_prof_fac` are `<NA>` (not `0`) for every row
dated 2020-01-01 through 2020-12-31 — all 727,974 such panel rows. The
professional-historical file ends 2019-12-31 and the next pull begins
2021-01-01; TDI's extract has no professional bills for 2020. This is a
genuine source gap, not missing data on our end. Institutional coverage
(`visits_inst_home`/`visits_inst_fac`) has no such gap.

`inst_covered` / `prof_covered` boolean columns mark each row's coverage
status explicitly — use them rather than re-deriving date windows.

## 4. Institutional Facility Postal Code is a weak field

54% missing in a probe of the institutional data (vs. 0% for Employee
Mailing Postal Code). It is frequently a billing/insurer mailing address
rather than the actual facility location. Treat `visits_inst_fac` as the
least reliable of the four series for anything requiring an accurate
facility location.

## 5. Unmatched-ZIP rates exceed the plan's 5% guideline for 3 of 4 series

| Series | Unmatched-to-ZCTA rate | Status |
|---|---|---|
| `visits_inst_home` | 1.95% | OK |
| `visits_inst_fac` | 5.08% | Warning (approved) |
| `visits_prof_home` | 6.25% | Warning (approved) |
| `visits_prof_fac` | 8.23% | Warning (approved) |

Diagnosed on the full run and approved 2026-08-21 as non-fatal — not a
pipeline bug. Two distinct causes, quantified from `unmatched_zips.csv`
joined against `zcta_meta.csv`'s per-vintage ZCTA sets:

- **~80–90% of unmatched visits are ZIPs that are never a Census ZCTA in
  any vintage.** These are non-geographic PO-Box / unique ZIP codes present
  on the claim (e.g. `75284`, `75267`, `77210`, `76508`, `77555` — the last
  is UTMB Galveston's institutional ZIP). No ZIP→ZCTA crosswalk resolves
  these; there is no real ZCTA to map to.
- **~10–20% is an artifact of the panel's fixed-geography design**
  (documented in the root `CLAUDE.md`): ZCTA boundaries changed between the
  2010 (`zcta510`) and 2020 (`zcta520`) census vintages, and the panel uses
  each vintage only for its own era. A ZCTA that exists in only one vintage
  — e.g. `75033` (Frisco-area growth), `78540`/`78599` (Rio Grande Valley) —
  can never match a health-visit row dated from the other era. This is an
  inherent limit of applying fixed ZCTA geography across 2010–2026, not a
  join bug.

`unmatched_zips.csv` (`intermediate_data/health_visits/`) has the full
breakdown by ZIP, dataset, geo, and reason (`tx_zip_no_zcta`, `out_of_state`,
`date_out_of_panel_range`, `date_out_of_coverage`).

## 5a. One exact-duplicate source row, deduplicated

Bill ID `79100106` appeared twice in the professional-historical file,
byte-identical across every field Step 15 reads (date, both ZIP fields).
Confirmed as a duplicate row in the source export (not a real Bill ID
collision) and counted once; the extra occurrence is tallied under
`n_dropped_as_duplicate` in `diagnostics.csv` rather than silently dropped
or double-counted.

## 6. Health data extends past the weather panel's end date

The weather panel (and therefore this joined panel) ends 2026-03-17.
Professional billing data runs through 2026-05-31. Rows with a
`Bill Selection Date` after 2026-03-17 have no panel row to join to and are
excluded, tallied under `n_date_out_of_panel_range` in the Step 15
diagnostics — not silently dropped without a trace.

## 7. ZIP ≠ ZCTA

The panel keys on Census ZCTA (`zcta5`); the health data carries USPS ZIP.
These are joined 5-digit to 5-digit directly, with no crosswalk. See
caveat 5 for what that leaves unmatched.

---

## Where to look for the numbers behind these caveats

| File | Contents |
|---|---|
| `intermediate_data/health_visits/source_profile.csv` | Per-file row counts, date ranges, ZIP missingness, dedup counts |
| `intermediate_data/health_visits/diagnostics.csv` | Per dataset × geo × year: bad dates, out-of-range, ZIP missing/invalid, duplicates, counted |
| `intermediate_data/health_visits/unmatched_zips.csv` | Every unmatched ZIP, by dataset/geo/reason, with total visits |
| `DeathStar/prism/logs/step15_*.log`, `step16_*.log`, `step17_*.log` | Full run logs |
