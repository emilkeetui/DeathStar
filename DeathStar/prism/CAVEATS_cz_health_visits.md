# Caveats — CZ Health-Visit Panel

**File:** `clean_data/tx_cz_daily_panel.parquet`
**Built by:** `15_aggregate_health_visits.py` → `18_build_cz_health_panel.py` → `19_validate_cz_health_panel.py`
**Full run:** 2026-08-22 (see `PLAN_cz_health_visits.md` for the design)

290,080 rows (identical to `tx_cz_daily_weather.parquet`), 18.7 MB parquet /
78.1 MB CSV, 28 columns (22 weather + `visits_inst_home`, `visits_inst_fac`,
`visits_prof_home`, `visits_prof_fac`, `inst_covered`, `prof_covered`). All
Step 19 validation checks passed: shape, weather-columns-untouched, zero/NA
semantics, cross-panel reconciliation, the Step-15 accounting identity, and
the plausibility spot checks.

Every caveat from `CAVEATS_zcta_health_visits.md` carries forward unchanged
(items 1–7 below); items 8–13 are specific to the CZ panel.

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
dated 2020-01-01 through 2020-12-31 — all 17,934 such CZ-panel rows (49 CZs
× 366 days). The professional-historical file ends 2019-12-31 and the next
pull begins 2021-01-01; TDI's extract has no professional bills for 2020.
This is a genuine source gap, not missing data on our end. Institutional
coverage (`visits_inst_home`/`visits_inst_fac`) has no such gap.

`inst_covered` / `prof_covered` boolean columns mark each row's coverage
status explicitly — use them rather than re-deriving date windows.

## 4. Institutional Facility Postal Code is a weak field

54% missing in a probe of the institutional data (vs. 0% for Employee
Mailing Postal Code). It is frequently a billing/insurer mailing address
rather than the actual facility location. Treat `visits_inst_fac` as the
least reliable of the four series for anything requiring an accurate
facility location.

## 5. Residual unmatched-ZIP rates (non-geographic PO-Box / unique ZIPs)

| Series | CZ unmatched-to-TX rate | ZCTA-panel rate (for comparison) |
|---|---|---|
| `visits_inst_home` | 1.736% | 1.95% |
| `visits_inst_fac` | 4.315% | 5.08% |
| `visits_prof_home` | 5.771% | 6.25% |
| `visits_prof_fac` | 7.680% | 8.23% |

The CZ rate is lower than the ZCTA rate for all four series, as expected —
the union crosswalk recovers the vintage-artifact share of the ZCTA panel's
unmatched visits (caveat 9 below). The remaining residual is the same
non-geographic PO-Box / unique-ZIP share documented in the ZCTA caveats: no
crosswalk resolves these because there is no real ZCTA/CZ to map to. Largest
offending ZIPs by unmatched volume (from `cz_unmatched_zips.csv`):
`75284` (163,820 visits), `75267` (102,349), `77210` (66,832), `75320`
(60,813), `79430` (36,308). The 5% hard-stop threshold used in the ZCTA plan
was not applied here — it was already adjudicated as non-fatal and approved
2026-08-21; these rates are reported and warned on, not gated.

## 6. Health data extends past the weather panel's end date

The weather panel (and therefore this joined panel) ends 2026-03-17.
Professional billing data runs through 2026-05-31. Rows with a
`Bill Selection Date` after 2026-03-17 have no panel row to join to and are
excluded, tallied under `n_date_out_of_panel_range` in the Step 15
diagnostics — not silently dropped without a trace.

## 7. ZIP ≠ ZCTA ≠ CZ

The health data carries USPS ZIP; CZ assignment goes ZIP5 → ZCTA (Census
geography) → CZ, via the crosswalk in `zip5_to_cz.csv`. There is no direct
ZIP→CZ source crosswalk in this repo (plan §1.3) — building an external
UDS/HUD-based one is a separate, user-approved task.

---

## 8. Counts are summed; weather is area-weighted mean

The four `visits_*` columns are **extensive** counts, summed across every
ZIP whose crosswalk assignment falls in the CZ. The 16 weather columns are
**intensive** area-weighted means, aggregated from counties in
`04c_build_cz_panel.py`. The two column families aggregate by different
rules — do not average the visit columns across CZs expecting the same
semantics as the weather columns.

## 9. The ZIP→CZ crosswalk is vintage-union and fixed across 2010–2026

Built in `18_build_cz_health_panel.py` from `zcta_meta.csv`: each of the
1,999 ZCTAs gets a single CZ assignment for the whole panel, taken from its
`zcta520` (2020 vintage) assignment where available, falling back to
`zcta510` (2010 vintage) for the small number of ZCTAs absent from
`zcta520`. This one fixed crosswalk is applied uniformly to all dates
2010–2026, matching the CZ weather panel's fixed-geography design (unlike
the ZCTA panel, which switches ZCTA vintage at 2020-01-01).

12 ZCTAs are assigned a different CZ in the two vintages (boundary shifts on
ZCTAs straddling a CZ line): `75054`, `75147`, `75630`, `75784`, `76841`,
`76842`, `76869`, `76882`, `78545`, `78631`, `78884`, `79245`. `zcta520`'s
assignment wins for all 12 (the tie-break specified in the plan). Their
combined visit volume is well under the 0.5% materiality threshold checked
in Step 18: 0.1492% of `inst/home`, 0.0015% of `inst/fac`, 0.1094% of
`prof/home`, 0.0078% of `prof/fac` — the tie-break is incidental, not
material, to any series.

## 10. CZ totals exceed ZCTA-panel totals by an exactly-quantified amount

Because the crosswalk is fixed/vintage-union rather than era-partitioned,
the CZ panel recovers visits from ZIPs that are a ZCTA in only one census
vintage — visits the era-partitioned ZCTA panel drops for dates outside that
ZCTA's owning era. This `union_recovered` amount is quantified exactly, per
dataset × geo × year, in `cz_vs_zcta_reconciliation.csv`, and the identity
`cz_total == zcta_panel_total + union_recovered` was verified to hold
**exactly** (zero residual) for all 68 dataset×geo×year combinations in
Step 19. Anyone comparing the CZ and ZCTA panels will notice the CZ totals
are larger; the reconciliation file is where that number already lives.

## 11. `visits_*_home` is the project's unit-of-analysis series

`DeathStar/.claude/CLAUDE.md` defines worker location as home ZIP → CZ.
`visits_*_home` (from `Employee Mailing Postal Code`) matches that
definition. `visits_*_fac` locates the billing facility — a different
object (and, per caveat 4, an unreliable one for institutional data) — and
should not be substituted as a worker-location measure.

## 12. CZ coverage is not Texas-exclusive

Several of the 49 CZs are named for out-of-state anchors because they
contain Texas counties: `219` Lake Charles, LA; `352` Clovis, NM; `353` El
Paso, TX–NM; `354` Hobbs, NM; `424` Guymon, OK; `36` Texarkana, TX–AR. Their
weather is the area-weighted mean over their **Texas** counties only
(`04c_build_cz_panel.py`), and their visit counts cover only their Texas
ZIPs (the crosswalk in `zip5_to_cz.csv` is built from Texas-county-derived
ZCTAs). These are partial-geography units — a CZ-level analysis that assumes
full-CZ representativeness may want to drop or flag them.

## 13. Structural zeros are common in rural CZs; watch for zeros in Houston

Item (5) of the Step 19 spot checks counts CZ-days with a `0`
`visits_prof_home` count inside coverage, by CZ. Rural CZs (Matador town,
Sanderson, Childress, …) have thousands of such structural zeros, which is
expected for low-population areas. Houston (`481`), the state's largest CZ,
has **zero** covered weekdays with a zero count — confirmed in the Step 19
run. If a future rebuild of this panel shows a Houston weekday zero, treat
it as a signal the aggregation broke, not a plausible data point.

---

## Where to look for the numbers behind these caveats

| File | Contents |
|---|---|
| `intermediate_data/health_visits/source_profile.csv` | Per-file row counts, date ranges, ZIP missingness, dedup counts (shared with the ZCTA pipeline) |
| `intermediate_data/health_visits/diagnostics.csv` | Per dataset × geo × year: bad dates, out-of-range, ZIP missing/invalid, duplicates, counted (shared with the ZCTA pipeline) |
| `intermediate_data/health_visits/zip5_to_cz.csv` | The ZIP5 → CZ crosswalk: `zip5, cz_id, cz_name, source_vintage, vintage_conflict` |
| `intermediate_data/health_visits/cz_unmatched_zips.csv` | Every unmatched ZIP, by dataset/geo/reason, with total visits |
| `intermediate_data/health_visits/cz_vs_zcta_reconciliation.csv` | Per dataset × geo × year: `cz_total`, `zcta_panel_total`, `union_recovered`, `residual` (all zero) |
| `DeathStar/prism/logs/step15_*.log`, `step18_*.log`, `step19_*.log` | Full run logs |
