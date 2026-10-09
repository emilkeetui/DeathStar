# PLAN — Header vs. Detail: which TDI professional file is better for ZIP/CZ matching, and do they contain the same number of visits?

**Author:** EK (plan drafted 2026-08-23; to be implemented by a Sonnet model)
**Status:** ready to implement
**Scope:** professional medical billing (SV1) only, **Bill Selection Date 2018-01-01 → 2018-06-30**

---

## 0. TL;DR — the three questions and how we answer them

| # | User question | How it is answered |
|---|---|---|
| Q1 | Do header and detail have the same number of visits (rows) over comparable periods? | T1: header rows in window vs. **distinct Bill IDs** in detail vs. **detail line count**, daily and monthly |
| Q2 | Which is more accurate at matching to **ZIP codes**? | T3: ZIP validity / ZCTA-match rates for the header-direct path vs. the detail-via-join path, bill-weighted and line-weighted |
| Q3 | Which is more accurate at matching to **commuting zones**? | T3 again, one extra hop through `zip5_to_cz.csv` |

**A structural fact settles most of Q2/Q3 before any test runs** (verified §1.3):
the detail file has **53 columns and not one of them is geographic**. No postal
code, no city, no county, no state. The only quasi-geographic field is
`Rendering Line Provider National Provider ID` (NPI), which is not a location
and would need an external NPPES crosswalk we are not authorized to adopt.

So the detail file cannot match to a ZIP *at all* on its own. Its geography is
**inherited from the header via `Bill ID`**, which makes its ceiling:

```
detail ZIP-match rate  =  (detail→header join rate)  x  (header ZIP-match rate)   <=   header ZIP-match rate
```

The tests therefore are not "which file wins" — the header wins by construction.
The tests exist to measure **how much the detail file loses** through the join,
whether **line-weighting changes the geographic distribution** (i.e. whether
bills with unmatchable ZIPs are systematically longer or shorter), and what the
detail file **adds that the header lacks** — real service dates (T5) and
place-of-service codes that can validate the header's facility ZIP (T4).

Do not let the implementation drift into "pick a winner." The deliverable is a
measured comparison report.

---

## 1. Verified facts — do not re-litigate these

Checked directly against the files on 2026-08-23. Do not re-derive; **do**
re-assert with the tripwires in §7.

### 1.1 The two files under comparison

All in `Z:/ek559/DeathStar/raw_data/DeathStar health data/` (**READ ONLY** —
`DeathStar/.claude/CLAUDE.md`; never write into `raw_data/`).

| Role | File | Size | Cols | Records |
|---|---|---|---|---|
| **header** | `Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv` | 5.29 GB | 23 | 26,866,844 (2010-01-01 → 2019-12-31) |
| **detail** | `Professional_Medical_Billing_Services_(SV1)_Detail_Information_-_Historical_jan2018-jun2018.csv` | 678 MB | 53 | 3,295,844 lines (`wc -l` minus header; see §1.6) |

The header file's row count and date range are carried over from
`PLAN_zcta_health_visits.md` §1.1 and were re-asserted by the Step-15 full run
(`intermediate_data/health_visits/source_profile.csv`). It is the **only**
professional header file covering 2018 — the other two prof pulls start
2021-01-01 and 2024-05-31 — so the 2018-H1 header slice needs no cross-file
deduplication. That is a simplification unique to this window; do not
generalize it.

### 1.2 Do not touch the third detail file

`Professional_Medical_Billing_Services_(SV1)_Detail_Information_-_Historical_20260823.csv`
(1.02 GB) sits in the same folder and was written the same day as the
jan2018–jun2018 slice. It is **not** an input to this comparison. Both files
have a 2026-08-23 mtime, so **T0 must confirm the jan2018–jun2018 file is not
still being written** (size stable across two `stat` calls ≥60 s apart, and its
last line parses as a complete 53-field record) before spending an hour on it.

### 1.3 The detail file has no geography — this is the headline finding

The 53 columns are, in order: `Bill Selection Date`, `Bill ID`,
`Bill Detail ID`, `Line Number`, `HCPCS Line Procedure Billed Code`, four HCPCS
modifier-billed codes, `Procedure Description`, `Total Charge Per Line`,
`Days/Units Code`, `Days/Units Billed`, `Place of Service Line Code`, four
diagnosis pointers, `CRNA Supervision Indicator`, `Provider Agreement Line
Code`, `Service Line From Date`, `Service Line To Date`, `Contract Line Type
Code`, `Treatment Line Authorization Number`, `Total Amount Paid Per Line`,
`HCPCS Line Procedure Paid Code`, four HCPCS modifier-paid codes, `Days/Units
Paid`, `Rendering Line Provider National Provider ID`, `Number of Service
Adjustments`, and five repeating `Service Adjustment {Group Code, Reason Code,
Amount, Units} N` blocks.

The header's geography — `Employee Mailing Postal Code`, `Employer Physical
Postal Code`, `Facility Postal Code`, `Employee Mailing City`, `Employer
Physical City`, `Facility City` — has **no counterpart in the detail file**.

### 1.4 Header columns (23)

`Bill Selection Date`, `Bill ID`, `Billing Provider Unique Bill Identification
Number`, `Unique Bill ID Number`, `Bill Type`, `Employee Mailing Postal Code`,
`Employer Physical Postal Code`, `Employee Mailing City`, `Employer Physical
City`, `Employee Date of Birth`, `Employee Gender Code`, `Employee Marital
Status Code`, `Employee Date of Injury`, `Total Charge Per Bill`, `Total Amount
Paid Per Bill`, `First`/`Second`/`Third`/`Fourth`/`Fifth ICD-9CM or ICD-10CM
Diagnosis Code`, `Facility City`, `Facility Postal Code`, `Employer FEIN`.

Note the header has **no service date** — only `Bill Selection Date` (an
administrative date) and `Employee Date of Injury` (month/year only, e.g.
`"12/2018"`). This is why the whole existing pipeline keys on `Bill Selection
Date` (`PLAN_zcta_health_visits.md` §1.6).

### 1.5 What a 500,000-row probe of the detail file showed (2026-08-23)

- `Bill Selection Date` in the probe: `01/01/2018` → `01/30/2018`; the file's
  first data row is `01/01/2018` and its last is `06/30/2018`, so it appears
  **sorted by selection date** and filtered to 2018 H1. Verify across the full
  file (T0).
- 500,000 lines → **197,956 distinct `Bill ID`** = **2.53 lines per bill**.
  Extrapolating, ~1.30M bills in the file.
- `Bill Detail ID` was unique on all 500,000 rows.
- `Bill ID` range 74,497,968 – 99,188,748. Bill IDs are **not** monotonic in
  selection date (the header file's first rows carry 2019 dates with Bill IDs
  around 82.36M, inside the detail file's 2018-H1 range). **Do not use Bill ID
  ordering or file position as a date proxy anywhere.**
- `Place of Service Line Code` top values: `11` office (81.1%), `22` (3.0%),
  `21` (2.6%), `12` home (2.6%), `20` (2.4%), `81` lab (2.4%), `23` ER (2.3%),
  `24` (1.6%).
- `Service Line From Date` parsed 100% clean, but ranged **2018-01-01 →
  2023-03-18** among January-2018 selection rows. A service date five years
  *after* the bill was selected is impossible; quantify it (T5) rather than
  assuming it is rare.
- `Rendering Line Provider National Provider ID` missing on **9.6%** of lines.

### 1.6 Record counts must be CSV-aware, not `wc -l`

`Procedure Description` is a free-text field (empty in every probed row, but
free-text). A quoted embedded newline would make `wc -l` overcount. The 3,295,844
figure in §1.1 is `wc -l` minus one; **T0 must reproduce it with a real CSV
parser** and stop if the two disagree.

### 1.7 Field formats

- Dates — `MM/DD/YYYY`, quoted. Parse with `format="%m/%d/%Y", errors="coerce"`.
- Money — quoted, dollar-signed, e.g. `"$187.35"`, `"$0.00"`. Parse by
  stripping `[$,]` then `pd.to_numeric`. Negative values may appear as
  `-$12.00` or `($12.00)`; handle both and count what you coerced.
- Postal codes — ZIP+4 as `"75204-4193"`, sometimes 9 digits with no dash.
  Read as `str`, never numeric. Reuse `norm_zip5` **verbatim** from
  `15_aggregate_health_visits.py` (import it; do not re-implement).
- `Bill ID` — integer-like string. Normalize with `pd.to_numeric(...).astype("Int64")`,
  same as `norm_bill_id` in Step 15.

### 1.8 Geographic reference files that already exist — reuse, never rebuild

| File | What |
|---|---|
| `clean_data/zcta_meta.csv` | 3,924 rows = `zcta510` (1,934) + `zcta520` (1,989) stacked; cols `zcta5, zcta_vintage, area_km2, centroid_lon, centroid_lat, county_fips, county_name, cz_id, cz_name` |
| `intermediate_data/health_visits/zip5_to_cz.csv` | the vintage-union ZIP5→CZ crosswalk; cols `zip5, cz_id, cz_name, source_vintage, vintage_conflict` |
| `intermediate_data/health_visits/visit_counts_long.parquet` | Step-15 output, `zip5, date, dataset, geo, n_visits` — used for the T3f cross-check |
| `clean_data/tx_zcta_daily_panel.parquet` | the built ZCTA health panel — used for the T3f cross-check |

**2018 dates belong to the `zcta510` era** (`PLAN_zcta_health_visits.md` §1.8:
2010-01-01 → 2019-12-31). Report ZCTA match rates against **both** the
era-strict `zcta510` set and the vintage-union set, exactly as
`PLAN_cz_health_visits.md` §3.2 does, so the numbers are comparable to the
existing panel's diagnostics.

**Do not download or invent a ZIP→ZCTA, ZIP→county, or NPI→address crosswalk.**
Same rule as `PLAN_zcta_health_visits.md` §1.9 and `PLAN_cz_health_visits.md`
§1.3. If a test's conclusion depends on one, say so in the report and stop —
adopting an external crosswalk (UDS/HUD/NPPES) is a separate, user-approved task.

### 1.9 Python environment

No system Python on `Z:`. Always:

```
"Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe" script.py
```

pandas 2.2.3, pyarrow 23.0.1, numpy, pyyaml. **duckdb and polars are NOT
installed** — chunked pandas only, no new dependencies.

### 1.10 Runtime budget — get approval before the full run

Sequential read off `Z:` benchmarks at **~44 MB/s**.

| Pass | Bytes | Estimate |
|---|---|---|
| Pass A — detail, 10 of 53 columns, chunked | 678 MB | 4–8 min |
| Pass B — header, 8 of 23 columns, chunked, full file | 5.29 GB | 30–50 min |
| Passes C–E — joins/aggregations over ≤1.3M-row frames in memory | — | < 2 min |
| **Total** | **~6 GB** | **~40–60 min** |

That exceeds the 10-minute threshold in `DeathStar/.claude/CLAUDE.md`
("What to Ask Before Acting" #2). **Report the estimate and get user approval
before the first full run.** Run `--smoke` first (§6.1) and show its output.

---

## 2. Outputs

One script, run from `DeathStar/prism/`:

```
20_compare_header_detail.py
```

| Path | What |
|---|---|
| `intermediate_data/health_compare/hd_profile.csv` | per-file: records, date range, bad dates, column count, per-field missingness |
| `intermediate_data/health_compare/hd_bills_detail.parquet` | one row per detail Bill ID: `bill_id, n_lines, n_distinct_pos, pos_modal, svc_from_min, svc_from_max, charge_line_sum, paid_line_sum, n_lines_with_npi, n_distinct_npi` |
| `intermediate_data/health_compare/hd_header_2018h1.parquet` | header rows in window, normalized: `bill_id, date, zip_home, zip_fac, zip_employer, charge_bill, paid_bill, unique_bill_id` |
| `intermediate_data/health_compare/hd_daily_counts.csv` | `date, n_header_bills, n_detail_bills, n_detail_lines, n_detail_lines_by_svcdate` |
| `intermediate_data/health_compare/hd_linkage.csv` | T2 linkage and amount-reconciliation counters |
| `intermediate_data/health_compare/hd_geo_matrix.csv` | **the Q2/Q3 answer table** (§4, T3) |
| `intermediate_data/health_compare/hd_pos_geo.csv` | T4: POS × ZIP-agreement table |
| `intermediate_data/health_compare/hd_service_date_lag.csv` | T5: service-date minus selection-date distribution |
| `intermediate_data/health_compare/hd_orphans_sample.csv` | up to 1,000 orphan Bill IDs with their header selection date if found elsewhere |
| `output/health_header_vs_detail_report.md` | **the deliverable** — narrative + every table above |
| `output/figures/hd_daily_series.png` | daily overlay, only with `--figs` |
| `DeathStar/prism/logs/step20_YYYYMMDD_HHMMSS.log` | run log |

`intermediate_data/health_compare/` is new; create it. Nothing here overwrites
an existing file, so the "confirm before overwrite" rule in
`DeathStar/.claude/CLAUDE.md` is satisfied by default — but honor `--force` if
a rerun would clobber outputs from a previous run.

### 2.1 `config.yaml` additions — additive only

```yaml
# ============================================================
# Header-vs-detail comparison (PLAN_header_vs_detail.md) —
# diagnostic only; writes nothing any other step reads.
# ============================================================

health_compare:
  header_file: "Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv"
  detail_file: "Professional_Medical_Billing_Services_(SV1)_Detail_Information_-_Historical_jan2018-jun2018.csv"
  window_start: "2018-01-01"
  window_end:   "2018-06-30"
  chunksize: 500000

output_health_compare:
  compare_dir:    "Z:/ek559/DeathStar/intermediate_data/health_compare"
  profile_csv:    "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_profile.csv"
  bills_parquet:  "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_bills_detail.parquet"
  header_parquet: "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_header_2018h1.parquet"
  daily_csv:      "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_daily_counts.csv"
  linkage_csv:    "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_linkage.csv"
  geo_matrix_csv: "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_geo_matrix.csv"
  pos_geo_csv:    "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_pos_geo.csv"
  svc_lag_csv:    "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_service_date_lag.csv"
  orphans_csv:    "Z:/ek559/DeathStar/intermediate_data/health_compare/hd_orphans_sample.csv"
  report_md:      "Z:/ek559/DeathStar/output/health_header_vs_detail_report.md"
```

Do not touch any existing key. Do not modify `15`–`19` or any file in
`clean_data/`.

---

## 3. The comparison window — get this right or every number is wrong

**Window = `Bill Selection Date` ∈ [2018-01-01, 2018-06-30]**, applied to
*both* files with the *same* predicate on the *same* column.

Three traps:

1. **Do not** filter the header on `Service Line From Date` — the header does
   not have one (§1.4).
2. **Do not** filter the detail on `Service Line From Date` for the headline
   comparison. The detail file's own slice was cut on `Bill Selection Date`
   (§1.5), so a service-date filter would compare a bill-selection cohort
   against a service cohort. Service-date counts are computed **in addition**,
   as T5d, and reported separately.
3. **Do not** assume the detail file needs no window filter because it "is"
   2018 H1. Apply the predicate anyway and count how many rows it removes — if
   it removes any, §1.5's read of the file is wrong and that is itself a finding.

---

## 4. The tests

### T0 — Input integrity and structure (cheap; run first, always)

| # | Check | Stop condition |
|---|---|---|
| T0a | Both files exist; record size and mtime | missing file |
| T0b | Detail file size identical across two `stat` calls ≥60 s apart, and its last line parses as a complete 53-field record | size changed → file still being written; **stop** |
| T0c | Header has exactly the 23 column names of §1.4; detail has exactly the 53 of §1.3 | any name differs → **stop**, the extract changed |
| T0d | **Assert no detail column name matches** `(?i)zip\|postal\|city\|county\|state\|address` | a geographic column exists → §1.3 is wrong, **stop and report** — it would change the whole answer |
| T0e | CSV-aware record count of the detail file == 3,295,844 | mismatch → embedded newlines or a changed file (§1.6); report both counts, **stop** |
| T0f | Detail `Bill Selection Date` min/max == 2018-01-01 / 2018-06-30, zero unparseable | mismatch → **stop** |
| T0g | Detail rows removed by the window filter == 0 | > 0 → report the count, continue, flag prominently |
| T0h | `zcta_meta.csv`, `zip5_to_cz.csv`, `visit_counts_long.parquet`, `tx_zcta_daily_panel.parquet` all exist and have the §1.8 shapes | missing → skip T3f only, continue |

### T1 — Volume: "do they have the same number of visits over comparable periods?" (**Q1**)

The unit differs between files and that is the whole answer. Report all three
numbers side by side and never call a detail line a "visit."

| # | Quantity | Expectation |
|---|---|---|
| T1a | `n_header_bills` = header rows with selection date in window | ≈ 1.27M (2018 full-year prof = 2,549,057 per `PLAN_zcta_health_visits.md` §1.1) |
| T1b | `n_detail_lines` = detail records in window | 3,295,844 (§1.1) |
| T1c | `n_detail_bills` = distinct `Bill ID` in detail | ≈ 1.30M (§1.5 extrapolation) |
| T1d | `lines_per_bill` = T1b / T1c, plus median, p90, p99, max of the per-bill line count | mean ≈ 2.53 |
| T1e | Monthly table, Jan–Jun 2018: all three counts | — |
| T1f | Daily table + Pearson and Spearman correlation of `n_header_bills` vs `n_detail_bills` across the 181 days; also the daily ratio's mean, min, max | ρ > 0.99 if the files are the same cohort |
| T1g | Days present in one file's date index but not the other's | 0 expected |
| T1h | Bill-count parity: `abs(T1a - T1c) / T1a` | **< 1% → "same number of visits"**; 1–5% → "materially the same, with a documented gap"; > 5% → different cohorts, and T2 must explain why |

**Report the framing explicitly:** the header is one row per *bill*; the detail
is one row per *service line*. The detail file has ~2.5× more rows than the
header over the same period **and this is not more visits** — it is the same
bills decomposed into procedures.

### T2 — Linkage: can a detail line be geolocated at all? (**gates Q2/Q3**)

| # | Check | Threshold |
|---|---|---|
| T2a | `Bill ID` unique within the header window; `Bill Detail ID` unique in detail; `(Bill ID, Line Number)` unique in detail; count exact-duplicate detail rows | any duplication > 0 → report counts, do not dedup silently |
| T2b | **Join rate**: share of detail Bill IDs found in the header window, and share of detail *lines* those bills carry | ≥ 99% expected; **< 95% → stop and report**, the two extracts are not the same cohort |
| T2c | **Reverse coverage**: share of header-window bills with ≥ 1 detail line | < 100% is expected if TDI's detail extract is filtered (e.g. paid bills only); quantify |
| T2d | **Orphan diagnosis**: for detail Bill IDs absent from the header *window*, scan the rest of the header file (already read in Pass B) and record where they fall. Write up to 1,000 to `hd_orphans_sample.csv` with the header selection date found. If ≥ 0.5% of detail bills are orphaned everywhere in the historical header, rerun with `--scan-all-prof` to check the 2021+ prof headers before concluding Bill IDs are unresolvable | — |
| T2e | **Amount reconciliation** — the sharpest test of whether the detail is a *complete* decomposition of the bill: per matched bill, compare `sum(Total Charge Per Line)` to header `Total Charge Per Bill`, and `sum(Total Amount Paid Per Line)` to `Total Amount Paid Per Bill`. Report exact-match share (to the cent), share within $0.01, median and p95 absolute difference, and the share where the line sum is *less* than the bill total (= truncated detail) | exact-match share ≥ 95% → detail is complete; < 80% → the detail file is a filtered subset of lines, a first-order caveat for any line-level analysis |
| T2f | Is `Unique Bill ID Number` 1:1 with `Bill ID` in the header window? Count distinct `Unique Bill ID Number` per `Bill ID` and vice versa | if one `Unique Bill ID Number` spans multiple Bill IDs, then **neither** file's row count equals encounters, and T1's answer needs that caveat |

### T3 — Geographic matchability (**Q2 and Q3 — the core deliverable**)

Three candidate geography paths:

- **P1 header-direct** — the header row's own ZIP. Unit = bill.
- **P2 detail-via-join** — detail line inherits the header ZIP through `Bill ID`.
  Unit = line. Bills that fail T2b contribute *nothing*.
- **P3 detail-native** — `Rendering Line Provider NPI`. **Not implemented.**
  Report only: share of lines with a non-missing NPI (9.6% missing in probe),
  distinct NPIs, and the share of bills whose lines all share one NPI. State
  that converting NPI to a ZIP requires an NPPES crosswalk, which §1.8 forbids
  without user approval, and give the NPI-presence rate as the **upper bound**
  on what such a path could ever achieve.

For P1 and P2, and separately for `zip_home` (`Employee Mailing Postal Code`)
and `zip_fac` (`Facility Postal Code`), compute this ladder — each stage
reported as a share of the stage above **and** of the total:

```
1. total units
2. raw ZIP non-missing
3. valid zip5 after norm_zip5()          (5 digits, not 00000)
4. zip5 in the zcta510 set               (era-strict, 2018)
5. zip5 in the zcta510 ∪ zcta520 union set
6. zip5 resolves to a cz_id via zip5_to_cz.csv
```

| # | Check |
|---|---|
| T3a | The ladder for **P1 × zip_home**, unit = header bill |
| T3b | The ladder for **P1 × zip_fac**, unit = header bill |
| T3c | The ladder for **P2 × zip_home** and **P2 × zip_fac**, unit = detail line (lines on unjoined bills counted as stage-1 losses) |
| T3d | **The line-weighting test — the one genuinely informative geographic result.** Compare the stage-4 and stage-6 rates from T3a/T3b (bill-weighted) against T3c (line-weighted). If they differ by more than 0.5 pp, bills with unmatchable ZIPs are systematically longer or shorter than matchable ones. Report the mean lines-per-bill for ZCTA-matched vs. unmatched bills, with the difference and its magnitude — this is what tells the user whether switching to line-level counting would shift the geographic distribution of the panel |
| T3e | Top 25 unmatched zip5 values by volume for each path, with counts, and whether each is a known TDI PO-box/point ZIP (`75284`, `77210`, `77555`, … per `PLAN_cz_health_visits.md`) or out-of-state |
| T3f | **Cross-check against the existing panel.** Sum `visits_prof_home` and `visits_prof_fac` over 2018-01-01 → 2018-06-30 in `clean_data/tx_zcta_daily_panel.parquet`; these must equal the T3a/T3b stage-4 counts (`zcta510` era-strict). Equivalently, filter `visit_counts_long.parquet` to `dataset=='prof'` and the window and compare. **If they do not match, the new code is wrong (or Step 15 is) — stop and report before drawing any conclusion** |
| T3g | Also run the ladder for `Employer Physical Postal Code` (header-only, unit = bill). It is not used by the panel, but if its match rate is materially better than `zip_home`'s it is worth telling the user |

### T4 — What the detail file adds that the header cannot: place of service

The detail file's `Place of Service Line Code` is the only field in either file
that says *where care physically happened*. Use it to audit the header's
`Facility Postal Code`, which `CAVEATS_zcta_health_visits.md` §4 already
suspects is a billing address.

| # | Check |
|---|---|
| T4a | Full POS distribution over lines and over bills (modal POS per bill), with `pudfdictionary2.xlsx` labels where available |
| T4b | Share of bills whose lines carry **more than one distinct POS** — bill-level geography is ambiguous for exactly these bills, and only the detail file reveals them |
| T4c | Agreement rate `zip_home == zip_fac` (5-digit), **by modal POS**. For POS `12` (home) agreement should be high; for POS `21`/`22`/`23` (inpatient/outpatient/ER) it should be low. **If agreement is roughly flat across POS groups, the header's facility ZIP is not tracking the site of care** — report that as a direct, quantified confirmation (or refutation) of the existing caveat |
| T4d | Stage-4 ZCTA-match rate of `zip_fac` broken out by modal POS — does the facility ZIP match better for facility-based care? |
| T4e | NPI availability per P3 above: share of lines with NPI, distinct NPIs, share of bills with a single NPI across all lines |

### T5 — Date semantics: the detail file's real advantage

The analysis links visits to **daily weather**, so the date attached to a visit
matters as much as its ZIP. Only the detail file has a service date (§1.4).

| # | Check |
|---|---|
| T5a | Distribution of `Service Line From Date − Bill Selection Date` in days: min, p1, p25, median, p75, p99, max; share negative (service after billing — impossible); share > 365; share > 1000. §1.5 saw a 2023 service date on a January-2018 bill, so this will be non-trivial |
| T5b | Share of bills where all lines share one `Service Line From Date`; distribution of the within-bill service-date span in days |
| T5c | `Service Line To Date` ≥ `Service Line From Date` violation rate |
| T5d | **Re-count by service date**: daily and monthly detail line counts *and* distinct-bill counts keyed on `Service Line From Date`, restricted to 2018-01-01 → 2018-06-30. Compare against the same series keyed on `Bill Selection Date` (T1f). Report the correlation, the mean absolute daily difference, and the share of the selection-date cohort whose service date falls outside the window |
| T5e | Day-of-week profile of both series. Bill *selection* is an administrative process and should show a weekday spike; *service* dates should show the clinical pattern. A visible difference is direct evidence that `Bill Selection Date` is a noisy proxy for the date of care — the single most consequential thing this comparison can tell the user about the existing panel |

### T6 — Deliverable: `output/health_header_vs_detail_report.md`

Written by the script (not by hand), containing, in order:

1. **Answers to Q1/Q2/Q3, three short paragraphs, up front**, each with its
   decisive number and the test it came from.
2. Run metadata: date, files with size/mtime, window, wall-clock, row counts.
3. T1 volume tables (monthly + daily summary).
4. T2 linkage table, including the amount reconciliation.
5. **The T3 geo matrix** — the ladder for every path × geo, as one table.
6. T3d line-weighting result and T3f cross-check status.
7. T4 POS tables.
8. T5 date tables, with the day-of-week profile.
9. **Limitations**, explicitly including: this is 6 months of professional data
   only; institutional (SV2) has no detail file in the folder and was not
   tested; NPI→location was not attempted; no external crosswalk was adopted.
10. **Recommendation** to the user, following §5.

---

## 5. Decision rules — how the numbers become answers

Write these into the report's opening section with the actual figures
substituted. Do not editorialize beyond them.

**Q1 — same number of visits?**
- If T1h < 1% and T2b ≥ 99%: *"Yes. Both files describe the same ~N bills over
  2018 H1. The detail file's 3.3M rows are service lines, ~2.5 per bill, not
  extra visits."*
- If T1h ≥ 5% or T2b < 95%: *"No — they are different cohorts,"* plus the T2d
  orphan diagnosis. **Do not** report a ZIP comparison as authoritative in this
  branch; a cohort mismatch contaminates every rate in T3.

**Q2 — ZIP matching.**
- The header is the only file with a ZIP (T0d). State that first.
- Then the measured cost of the join: detail's effective ZCTA-match rate =
  T2b × T3a-stage-4, versus the header's T3a-stage-4.
- Then T3d: if line-weighting shifts the match rate by < 0.5 pp, say the two
  are geographically equivalent and the choice of file should be made on other
  grounds; if ≥ 0.5 pp, name the direction and the affected ZIPs (T3e).

**Q3 — commuting zones.**
- Same structure using stage 6. Because ZIP→CZ is a deterministic hop off the
  same zip5, expect the CZ ranking to mirror the ZIP ranking; the CZ match rate
  will be *higher* than the era-strict ZCTA rate because the crosswalk is
  vintage-union (`PLAN_cz_health_visits.md` §3.2 — the union matched set is a
  strict superset of the era-strict one). **If the CZ rate comes out lower than
  the era-strict ZCTA rate, the crosswalk join is broken — stop and report.**

**Overall recommendation, given the structural finding:** keep the **header** as
the geography source for the panel, and treat the **detail** file as the source
for (a) real service dates (T5d/T5e), (b) place-of-service (T4), and (c)
procedure/HCPCS-based visit typing — none of which the header can provide. Only
change this recommendation if the tests contradict it, and say which test did.

---

## 6. Implementation notes

### 6.1 CLI

```
20_compare_header_detail.py [--smoke] [--nrows N] [--scan-all-prof] [--figs] [--force]
```

- `--smoke` — `--nrows 200000` on both files, skip T3f, write everything to
  `hd_*_smoke.*`. **Run this first and show the user the output before asking
  approval for the full run** (§1.10).
- `--nrows N` — cap rows read per file.
- `--scan-all-prof` — extend Pass B to the 2021+ professional headers, for T2d
  only. Adds ~4.9 GB / ~30 min; do not use it by default.
- `--figs` — write `output/figures/hd_daily_series.png`.
- `--force` — allow overwriting existing outputs.

### 6.2 Pass structure — exactly two full-file reads, in this order

**Pass A — detail** (`chunksize=500_000`, `dtype=str`, `usecols=`
`Bill Selection Date, Bill ID, Bill Detail ID, Line Number,
Place of Service Line Code, Service Line From Date, Service Line To Date,
Rendering Line Provider National Provider ID, Total Charge Per Line,
Total Amount Paid Per Line`).

Per chunk: normalize, tally T0/T1/T5 counters, and accumulate a per-`bill_id`
aggregate. Combine chunk aggregates with `.add(..., fill_value=0)` for counters
and `.min()`/`.max()` for dates, so **no raw rows are held across chunks** (same
discipline as `15_aggregate_health_visits.py` §3.1). A bill can straddle a chunk
boundary — the aggregate must be *combined*, never appended and
`drop_duplicates`d. Result: ~1.3M-row `hd_bills_detail.parquet`. Build the set of
detail Bill IDs from it as an `int64` numpy array for `np.isin`.

**Pass B — header** (`chunksize=500_000`, `dtype=str`, `usecols=`
`Bill Selection Date, Bill ID, Employee Mailing Postal Code,
Employer Physical Postal Code, Facility Postal Code, Unique Bill ID Number,
Total Charge Per Bill, Total Amount Paid Per Bill`).

Per chunk, do **both** jobs in the one read:
1. retain rows whose selection date is in the window → `hd_header_2018h1.parquet`;
2. for rows *outside* the window whose `bill_id` is in the Pass-A set, record
   `(bill_id, date)` for T2d.

Passes C–E are in-memory joins over frames of ≤1.3M rows; no further file reads.

### 6.3 Style

Follow the house conventions: `snake_case`, the header docstring block from
`DeathStar/.claude/CLAUDE.md`, `log()`/`stop()` helpers copied from
`15_aggregate_health_visits.py`, config read from `"config.yaml"` by relative
path (so the script **must be run from `DeathStar/prism/`**), and a `tee`d log
into `prism/logs/`. Import `norm_date`, `norm_zip5`, `norm_bill_id` from
`15_aggregate_health_visits.py` via `importlib` (the leading digit blocks a
plain `import`) rather than re-implementing them — identical normalization is
what makes T3f a valid cross-check.

---

## 7. Tripwires — assert at import time

```python
assert norm_zip5(pd.Series(["02116-5066"])).iloc[0] == "02116"
assert norm_zip5(pd.Series(["75216581"])).iloc[0]   == "75216"
assert pd.isna(norm_zip5(pd.Series(["00000-0000"])).iloc[0])
assert parse_money(pd.Series(["$187.35"])).iloc[0]  == 187.35
assert parse_money(pd.Series(["$0.00"])).iloc[0]    == 0.0
assert norm_date(pd.Series(["06/30/2018"])).iloc[0] == pd.Timestamp("2018-06-30")
assert WINDOW_START == pd.Timestamp("2018-01-01") and WINDOW_END == pd.Timestamp("2018-06-30")
```

And at runtime, the T0 stop conditions plus:

- `n_detail_lines_in_window == n_detail_lines_total` (T0g)
- 2018 falls inside the professional-historical coverage interval 2010-01-01 →
  2019-12-31 (§1.1) — the 2020 prof gap must **not** be in play here
- every zip5 written to any output is 5 characters or `<NA>` — never numeric

---

## 8. Stop-and-report conditions (do not work around any of these)

1. The detail file's size changes between the two `stat` calls (T0b).
2. Column names differ from §1.3/§1.4 (T0c).
3. **A geographic column is found in the detail file (T0d)** — the plan's
   central premise is wrong; report immediately.
4. CSV-aware detail record count ≠ 3,295,844 (T0e).
5. Detail→header join rate < 95% (T2b).
6. T3f cross-check against `tx_zcta_daily_panel.parquet` disagrees.
7. CZ match rate < era-strict ZCTA match rate (§5, Q3).
8. Any test would require downloading or inventing a crosswalk (§1.8).
9. Any operation about to exceed the §1.10 estimate by more than 2×.

---

## 9. What this comparison does **not** cover

- Institutional (SV2) — there is no SV2 detail file in the folder, so nothing to
  compare. Do not assume the SV1 result generalizes to SV2.
- Any period outside 2018 H1. The detail extract is 6 months; seasonality and
  the 2020 professional gap (`CAVEATS_zcta_health_visits.md` §3) are out of scope.
- Whether the panel should be rebuilt on service dates. T5 measures the size of
  that question; deciding it is a separate, user-approved task.
- NPI→location geocoding (§1.8, P3).
