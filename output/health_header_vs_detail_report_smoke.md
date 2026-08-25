# Header vs. Detail Comparison — Professional (SV1) Billing, 2018 H1

*Generated 2026-08-23 17:25:02 by `20_compare_header_detail.py`*

## Answers

**Q1 — Same number of visits?** **No — these look like different cohorts** (bill-count parity nan%, join rate 0.00%). See the T2d orphan diagnosis (78,403 bills absent everywhere in the historical header). Do not treat the T3 ZIP comparison below as authoritative.

**Q2 — Which is more accurate at matching ZIP codes?** The header is the only file with a ZIP at all (T0d — the detail file has zero geographic columns). Header (P1) matches nan% of bills to an era-strict ZCTA on `zip_home`; the detail file's effective rate through the join (join rate x header rate) is ~nan%, vs. its measured line-weighted rate of 0.00%. Line-weighting changes the match rate by nan pp — geographically equivalent; choose the file on other grounds.

**Q3 — Which is more accurate at matching commuting zones?** Same structure at stage 6 (CZ resolution): header `zip_home` resolves nan% of bills to a CZ, LOWER than (crosswalk problem) the era-strict ZCTA rate of nan%, consistent with the vintage-union crosswalk being a strict superset of the era-strict match.

## Run metadata

- Window: 2018-01-01 .. 2018-06-30
- Header file: `Professional_Medical_Billing_Services_(SV1)_Header_Information_-_Historical_20260317.csv` (5.29 GB, mtime Tue Mar 17 09:55:16 2026)
- Detail file: `Professional_Medical_Billing_Services_(SV1)_Detail_Information_-_Historical_jan2018-jun2018.csv` (678.7 MB, mtime Sun Aug 23 13:24:32 2026)
- Header rows read: 200,000; detail rows read: 200,000
- Mode: SMOKE/CAPPED (nrows=200000)

## T1 — Volume

- n_header_bills = 0
- n_detail_lines = 200,000
- n_detail_bills = 78,403
- lines_per_bill: mean=2.551, median=2.0, p90=5.0, p99=11.0, max=132
- Daily correlation (header bills vs. detail bills): pearson=nan, spearman=nan
- Daily ratio (detail/header bills): mean=nan, min=nan, max=nan
- Days with header>0 but detail=0: 0; days with detail>0 but header=0: 12
- T1h bill-count parity: nan%

The header is one row per **bill**; the detail is one row per **service line**. The detail file has ~2.6x more rows than the header over the same period, and this is **not** more visits — it is the same bills decomposed into procedures.

### Monthly volume

```
         n_header_bills  n_detail_bills  n_detail_lines  n_detail_lines_by_svcdate
month                                                                             
2018-01               0           78403          200000                     197612
2018-02               0               0               0                       1503
2018-03               0               0               0                        458
2018-04               0               0               0                        122
2018-05               0               0               0                         71
2018-06               0               0               0                         29
```

## T2 — Linkage

- Join rate: 0.000% of bills, 0.000% of lines
- Reverse coverage: nan% of header-window bills have >=1 detail line
- Duplicates: 0 dup Bill Detail ID, 4 dup (Bill ID, Line Number), 0 exact-duplicate detail rows, 0 dup header Bill ID in window
- Orphans: 78,403 detail bills not in header window; 0 found elsewhere in the historical header; 78,403 (100.000%) absent everywhere (see `--scan-all-prof`)
- Amount reconciliation (charge): exact=nan%, within $0.01=nan%, median|diff|=$nan, p95|diff|=$nan, truncated=nan%
- Amount reconciliation (paid): exact=nan%, within $0.01=nan%, median|diff|=$nan, p95|diff|=$nan, truncated=nan%
- Unique Bill ID Number <-> Bill ID: 1:1

## T3 — Geographic matchability (the core deliverable)

### The ladder, every path x geo

```
test               path          geo        unit  stage1_total  stage2_raw_nonmissing  stage3_valid_zip5  stage4_zcta510  stage5_zcta_union  stage6_cz_resolved
 T3a   P1_header_direct     zip_home header_bill             0                      0                  0               0                  0                   0
 T3b   P1_header_direct      zip_fac header_bill             0                      0                  0               0                  0                   0
 T3g   P1_header_direct zip_employer header_bill             0                      0                  0               0                  0                   0
 T3c P2_detail_via_join     zip_home detail_line        200000                      0                  0               0                  0                   0
 T3c P2_detail_via_join      zip_fac detail_line        200000                      0                  0               0                  0                   0
```

### T3d — line-weighting result

```
     geo              stage  bill_weighted_pct  line_weighted_pct  diff_pp  material_gte_0.5pp
zip_home     stage4_zcta510                NaN                0.0      NaN               False
zip_home stage6_cz_resolved                NaN                0.0      NaN               False
 zip_fac     stage4_zcta510                NaN                0.0      NaN               False
 zip_fac stage6_cz_resolved                NaN                0.0      NaN               False
```

Mean lines/bill — ZCTA-matched(home)=nan, unmatched=2.551

### T3e — top 25 unmatched ZIPs by path

**P1 header zip_home**

```
Empty DataFrame
Columns: [zip5, n, known_tdi_pobox, out_of_state]
Index: []
```

**P1 header zip_fac**

```
Empty DataFrame
Columns: [zip5, n, known_tdi_pobox, out_of_state]
Index: []
```

**P2 detail-via-join zip_home**

```
Empty DataFrame
Columns: [zip5, n, known_tdi_pobox, out_of_state]
Index: []
```

**P2 detail-via-join zip_fac**

```
Empty DataFrame
Columns: [zip5, n, known_tdi_pobox, out_of_state]
Index: []
```

### T3f — cross-check against tx_zcta_daily_panel.parquet

Skipped (geo reference files missing, or run in smoke/capped-rows mode).

## T4 — Place of service

- 0.14% of bills have lines spanning more than one distinct POS code
- 89.91% of detail lines carry an NPI, 11,070 distinct NPIs, 99.93% of bills use a single NPI across all lines (NPI->location requires an NPPES crosswalk, not adopted — plan §1.8)

### POS distribution (lines)
```
pos
11    162158
22      6030
12      5427
81      5114
21      5067
20      4664
23      4137
24      3154
41      1068
49      1064
72       416
62       380
19       356
99       200
42       191
26       162
61       124
31       124
13        64
01        29
15        27
32        12
65        10
02         9
18         4
53         3
71         2
50         2
14         1
16         1
```

### POS distribution (modal per bill)
```
pos_modal
11    62125
22     3576
23     2699
12     2008
20     1953
21     1846
81     1336
24     1229
49      345
41      316
72      281
19      219
62      138
26       90
31       51
99       44
42       37
61       31
13       24
01       16
65        9
32        8
02        7
15        6
18        3
50        2
53        2
14        1
71        1
```

### T4c/T4d — agreement and facility-ZIP match rate by modal POS

```
Empty DataFrame
Columns: [pos_modal, label, n_bills, pct_of_bills, agreement_rate_zip_home_eq_fac_pct, zip_fac_stage4_match_rate_pct]
Index: []
```

## T5 — Date semantics

- Service-date lag (days, svc_from - selection date): min=0, p1=0, p25=0, median=0, p75=0, p99=29, max=912; negative=0.000%, >365d=0.029%, >1000d=0.000%
- 96.08% of bills have all lines on one service date; span median=0d, p90=0d, p99=15d, max=912d
- Service-line date-order violation rate (To < From): 0.0006%
- Re-counted by service date vs. selection date: corr=0.9987, mean|daily diff|=112.9, 0.10% of the selection-date cohort has a service date outside the window

### Day-of-week profile
```
day  n_by_selection_date  n_by_service_date
Mon                25703              26126
Tue                45923              43563
Wed                49819              49224
Thu                49998              49977
Fri                25273              27184
Sat                 2239               2392
Sun                 1045               1329
```

## Limitations

- This comparison covers 6 months of professional (SV1) data only.
- Institutional (SV2) has no detail file in the raw-data folder and was not tested; do not assume this result generalizes to SV2.
- NPI->location (P3) was not attempted — it requires an NPPES crosswalk, which plan §1.8 does not authorize adopting without user approval.
- No external ZIP->ZCTA, ZIP->county, or NPI->address crosswalk was downloaded or invented.

## Recommendation

Keep the **header** as the geography source for the panel, and treat the **detail** file as the source for (a) real service dates (T5d/T5e), (b) place-of-service (T4), and (c) procedure/HCPCS-based visit typing — none of which the header can provide. This recommendation stands unless a test above contradicts it.
